;;; whisper-transcribe.el --- Transcribe recordings to files  -*- lexical-binding: t; -*-

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or (at
;; your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; `whisper-transcribe-file' makes a transcript or subtitles of an audio or
;; video file, with who said what, and saves it next to that file.  It runs
;; scripts/whisper_meeting.py in the background.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'whisper)

(defcustom whisper-transcribe-command '("uv" "run" "--script")
  "Program to run `whisper-transcribe-script' with, and its first arguments.
If the Python packages that it needs are installed, this can be \"python3\"."
  :type '(repeat string)
  :group 'whisper)

(defcustom whisper-transcribe-script
  (expand-file-name "scripts/whisper_meeting.py"
                    (file-name-directory (or load-file-name buffer-file-name
                                             default-directory)))
  "Location of whisper_meeting.py."
  :type 'file
  :group 'whisper)

(defcustom whisper-transcribe-models '(("en" . "cohere-transcribe2-nano-FLM")
                                       ("auto" . "Whisper-Large-v3-Turbo")
                                       (t . "whisper-v3-turbo-FLM"))
  "Model to use for each value of `whisper-language', or t for all others.
These can be other models than for dictation, as they have to give exact times
for words or sentences."
  :type '(alist :key-type (choice (const :tag "Other languages" t) string)
                :value-type (string :tag "Model"))
  :group 'whisper)

(defcustom whisper-transcribe-arguments nil
  "More arguments for the script, such as \"--threshold\" and \"0.5\"."
  :type '(repeat string)
  :group 'whisper)

(defconst whisper-transcribe--formats '(("text" . "txt") ("srt" . "srt") ("vtt" . "vtt"))
  "Output formats of the script and their file name extensions.")

(defvar whisper-transcribe--processes nil
  "Processes of the transcriptions that are running.")

(defvar whisper-transcribe--mode-line '(:eval (whisper-transcribe--progress))
  "What is in `global-mode-string' while there are transcriptions running.")
(put 'whisper-transcribe--mode-line 'risky-local-variable t)

(defun whisper-transcribe--progress ()
  "Return the progress of all transcriptions for the mode line."
  (mapconcat (lambda (process)
               (format " [%s %s]"
                       (file-name-nondirectory (process-get process 'input))
                       (process-get process 'progress)))
             whisper-transcribe--processes ""))

(defun whisper-transcribe--seconds (time)
  "Return the number of seconds in TIME, as in \"1:02:03\"."
  (save-match-data
    (cl-reduce (lambda (sum part) (+ (* 60 sum) (string-to-number part)))
               (split-string time ":") :initial-value 0)))

(defun whisper-transcribe--messages (process output)
  "Keep OUTPUT, which are messages from the script, and show progress.
PROCESS is the pipe that they come through."
  (when (buffer-live-p (process-buffer process))
    (with-current-buffer (process-buffer process)
      (goto-char (point-max))
      (insert output)
      (when (re-search-backward
             "^Transcribing \\([0-9:]+\\) of \\([0-9:]+\\)\n\\|^Finding speakers" nil t)
        (process-put (process-get process 'main) 'progress
                     (if (match-beginning 1)
                         (format "%d%%%%"
                                 (/ (* 100 (whisper-transcribe--seconds (match-string 1)))
                                    (max 1 (whisper-transcribe--seconds (match-string 2)))))
                       "speakers"))
        (force-mode-line-update t)))))

(defun whisper-transcribe--unused-name (file)
  "Return FILE, or a similar name if it exists."
  (cl-loop for n from 0
           for name = file then (format "%s-%d.%s" (file-name-sans-extension file) n
                                        (file-name-extension file))
           unless (file-exists-p name) return name))

(defun whisper-transcribe--finish (process)
  "Save the output of PROCESS, which has ended, and show it."
  (let* ((output (process-get process 'output))
         (stdout (process-buffer process))
         (stderr (process-get process 'stderr))
         (input (file-name-nondirectory (process-get process 'input)))
         (ok (and (eq (process-status process) 'exit)
                  (zerop (process-exit-status process)))))
    (setq whisper-transcribe--processes (delq process whisper-transcribe--processes))
    (unless whisper-transcribe--processes
      (setq global-mode-string (delete 'whisper-transcribe--mode-line global-mode-string)))
    (force-mode-line-update t)
    ;; Its last messages may still be on their way
    (let ((pipe (get-buffer-process stderr)))
      (while (and pipe (accept-process-output pipe 0.1))))
    (unwind-protect
        (cond
         ((process-get process 'canceled)
          (message "Canceled transcribing %s" input))
         ((zerop (buffer-size stdout))
          (if ok
              (message "There is no speech in %s" input)
            (message "Could not transcribe %s: %s" input (whisper-transcribe--error stderr))))
         (t
          ;; Not what was confirmed, if someone else has written it since, or
          ;; is about to
          (when (or (not (equal (process-get process 'old-time)
                                (file-attribute-modification-time (file-attributes output))))
                    (when-let* ((buffer (find-buffer-visiting output)))
                      (buffer-modified-p buffer)))
            (setq output (whisper-transcribe--unused-name output)))
          (condition-case err
              (with-current-buffer stdout
                (let ((coding-system-for-write 'utf-8-unix))
                  (write-region nil nil output nil 'silent)))
            (error
             (with-current-buffer stdout
               (rename-buffer (generate-new-buffer-name "*whisper-transcript*"))
               (setq stdout nil)
               (display-buffer (current-buffer))
               (error "%s.  The transcript is in %s" (error-message-string err) (buffer-name)))))
          ;; Without asking whether to read it again, if it is already open
          (when-let* ((buffer (find-buffer-visiting output)))
            (with-current-buffer buffer
              (revert-buffer t t t)))
          (display-buffer (find-file-noselect output))
          (if ok
              (message "Saved %s" (abbreviate-file-name output))
            (message "Saved %s, but it is not complete: %s"
                     (abbreviate-file-name output) (whisper-transcribe--error stderr)))))
      (when stdout
        (kill-buffer stdout))
      (kill-buffer stderr))))

(defun whisper-transcribe--error (buffer)
  "Return the last messages in BUFFER, without those about progress."
  (with-current-buffer buffer
    (let ((lines (cl-remove-if
                  (lambda (line)
                    (string-match-p "\\`\\(?:Transcribing\\|Finding\\|Found\\) \\|\r\\|\\`[[:space:]]*\\'"
                                    line))
                  (split-string (buffer-string) "\n"))))
      (if lines (string-join (last lines 2) "\n") "no message"))))

(defun whisper-transcribe--arguments (file format speakers)
  "Return the command to transcribe FILE to FORMAT, with SPEAKERS if non-nil."
  `(,@whisper-transcribe-command
    ,(expand-file-name whisper-transcribe-script)
    "--language" ,whisper-language
    "--model" ,(or (cdr (assoc whisper-language whisper-transcribe-models))
                   (cdr (assq t whisper-transcribe-models))
                   (user-error "No model for \"%s\" in `whisper-transcribe-models'"
                               whisper-language))
    "--format" ,format
    ;; Otherwise the default of the script, as these are other kinds of servers
    ,@(when (eq whisper-server-mode 'openai)
        (list "--url" whisper-openai-api-baseurl))
    ,@(unless speakers '("--no-speakers"))
    ,@whisper-transcribe-arguments
    "--" ,(expand-file-name file)))

;;;###autoload
(defun whisper-transcribe-file (file format &optional no-speakers)
  "Transcribe the audio or video FILE to a file next to it, in the background.
FORMAT is \"text\", or \"srt\" or \"vtt\" for subtitles.  The text says who is
speaking, unless NO-SPEAKERS is non-nil, interactively with a prefix argument.

The language is `whisper-language', and `whisper-transcribe-models' says which
model to use.  Use `whisper-transcribe-cancel' to cancel."
  (interactive
   (let ((file (read-file-name "Transcribe file: " nil nil t)))
     (list file
           (completing-read "Format: " whisper-transcribe--formats nil t nil nil "text")
           current-prefix-arg)))
  (unless (and (file-regular-p file) (file-readable-p file))
    (user-error "Cannot read %s" file))
  (when (file-remote-p file)
    (user-error "Remote files are not supported"))
  (unless (executable-find (car whisper-transcribe-command))
    (user-error "Cannot find %s, see `whisper-transcribe-command'"
                (car whisper-transcribe-command)))
  (unless (file-exists-p whisper-transcribe-script)
    (user-error "Cannot find %s, see `whisper-transcribe-script'" whisper-transcribe-script))
  (let* ((file (expand-file-name file))
         (extension (or (cdr (assoc format whisper-transcribe--formats))
                        (user-error "Unknown format %s" format)))
         (output (concat (file-name-sans-extension file) "." extension))
         (command (whisper-transcribe--arguments file format (not no-speakers)))
         (process-environment
          (if (and (eq whisper-server-mode 'openai) whisper-openai-api-key)
              (cons (concat "WHISPER_API_KEY=" whisper-openai-api-key) process-environment)
            process-environment)))
    (when (equal output file)
      (user-error "This is not a recording"))
    (unless (file-writable-p output)
      (user-error "Cannot write %s, copy the recording somewhere else first"
                  (abbreviate-file-name output)))
    (when (and (file-exists-p output)
               (not (y-or-n-p (format "%s exists.  Overwrite it? "
                                      (abbreviate-file-name output)))))
      (user-error "Not transcribed"))
    (let* ((stderr (generate-new-buffer " *whisper-transcribe-messages*"))
           (pipe (make-pipe-process :name "whisper-transcribe-messages" :buffer stderr
                                    :noquery t :coding 'utf-8 :sentinel #'ignore
                                    :filter #'whisper-transcribe--messages))
           (process (make-process
                     :name "whisper-transcribe"
                     :command command
                     :buffer (generate-new-buffer " *whisper-transcribe*")
                     :stderr pipe
                     :connection-type 'pipe
                     :coding 'utf-8
                     :sentinel (lambda (process _event)
                                 (unless (process-live-p process)
                                   (whisper-transcribe--finish process))))))
      (process-put pipe 'main process)
      (cl-loop for (property value) on
               (list 'input file
                     'output output
                     'old-time (file-attribute-modification-time (file-attributes output))
                     'stderr stderr
                     'progress "...")
               by #'cddr do (process-put process property value))
      (push process whisper-transcribe--processes)
      (unless global-mode-string
        (setq global-mode-string '("")))
      (add-to-list 'global-mode-string 'whisper-transcribe--mode-line t)
      (force-mode-line-update t)
      (message "Transcribing %s in the background" (file-name-nondirectory file))
      process)))

;;;###autoload
(defun whisper-transcribe-cancel ()
  "Cancel a transcription started by `whisper-transcribe-file'."
  (interactive)
  (let* ((choices (mapcar (lambda (process) (cons (process-get process 'input) process))
                          whisper-transcribe--processes))
         (process (cond ((not choices) (user-error "Nothing is being transcribed"))
                        ((cdr choices)
                         (cdr (assoc (completing-read "Cancel: " choices nil t) choices)))
                        (t (cdar choices)))))
    (when process
      (process-put process 'canceled t)
      ;; All of its process group, as uv runs Python in another process
      (kill-process process))))

(provide 'whisper-transcribe)
;;; whisper-transcribe.el ends here
