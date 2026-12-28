;;; whisper-voice.el --- Voice commands using whisper.el  -*- lexical-binding: t; -*-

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

;; Say one of the phrases in `whisper-voice-commands' to run a command or
;; insert some text.  There are two ways:
;;
;; - `whisper-voice-run' records only a phrase.
;;
;; - While dictating, say a trigger word before the phrase, as in "computer,
;;   new paragraph".  Enable this with:
;;
;;     (setq whisper-text-function #'whisper-voice-dictated)

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'whisper)

(defcustom whisper-voice-commands
  '(("en"
     ("new line" . "\n")
     ("new paragraph" . "\n\n")
     ("save buffer" . save-buffer)
     ("other window" . other-window)
     ("undo" . undo))
    ("sv"
     ("ny rad" . "\n")
     ("nytt stycke" . "\n\n")
     ("spara filen" . save-buffer)
     ("andra fönstret" . other-window)
     ("ångra" . undo)))
  "Phrases to say, for each language, and what they do.
The languages are values of `whisper-language', or t for phrases to use with
any language.  If that is \"auto\", the phrases of all languages are used.

A phrase either runs a command or inserts a string.  Upper case and punctuation
in phrases do not matter."
  :type '(alist :key-type (choice (const :tag "Any language" t) string)
                :value-type (alist :key-type (string :tag "Phrase")
                                   :value-type (choice (string :tag "Insert")
                                                       (function :tag "Command"))))
  :group 'whisper)

(defcustom whisper-voice-triggers '(("en" . "computer") ("sv" . "dator"))
  "Word to say before a phrase while dictating, for each language.
The languages are as in `whisper-voice-commands'."
  :type '(alist :key-type (choice (const :tag "Any language" t) string)
                :value-type (string :tag "Word"))
  :group 'whisper)

(defcustom whisper-voice-confirm-commands nil
  "Commands to always ask about before running them."
  :type '(repeat function)
  :group 'whisper)

(defun whisper-voice--for-language (alist)
  "Return the values in ALIST that are for the current language."
  (cl-loop for (language . value) in alist
           when (or (eq language t)
                    (equal whisper-language "auto")
                    (equal language whisper-language))
           collect value))

(defun whisper-voice--normalize (phrase)
  "Return PHRASE in lower case and with only single spaces between words."
  (string-trim (replace-regexp-in-string "[^[:alnum:]]+" " " (downcase phrase))))

(defun whisper-voice--phrases ()
  "Return an alist of normalized phrases and what they do."
  (cl-loop for (phrase . action) in (apply #'append (whisper-voice--for-language
                                                     whisper-voice-commands))
           for normalized = (whisper-voice--normalize phrase)
           unless (string-empty-p normalized)
           collect (cons normalized action)))

;;;; Running

(defun whisper-voice--name (command)
  "Return the name of COMMAND for messages."
  (if (symbolp command) (symbol-name command) "unnamed command"))

(defun whisper-voice--describe (action)
  "Return a description of ACTION for messages."
  (if (stringp action)
      (format "insert %S" action)
    (format "run %s" (whisper-voice--name action))))

(defun whisper-voice--act (action)
  "Run ACTION, or insert it if it is a string, in the selected window.
Return nil if the user declines."
  (set-buffer (window-buffer (selected-window)))
  (undo-boundary)
  (cond
   ((stringp action) (whisper--insert-text action) t)
   ((and (memq action whisper-voice-confirm-commands)
         (not (y-or-n-p (format "Run %s? " (whisper-voice--name action)))))
    nil)
   (t
    ;; First, for messages from the command itself to stay visible
    (message "Voice command: %s" (whisper-voice--name action))
    (setq this-command action)
    (command-execute action 'record)
    (undo-boundary)
    t)))

(defun whisper-voice--selected-p (buffer)
  "Non-nil if BUFFER is the one in the selected window."
  (eq buffer (window-buffer (selected-window))))

;;;; Only a phrase

(defun whisper-voice--closest (heard phrases)
  "Return the element of PHRASES that is almost what was HEARD, if any."
  (let (best best-distance)
    (dolist (phrase phrases best)
      (let ((distance (string-distance heard (car phrase))))
        (when (and (<= distance (max 1 (/ (length (car phrase)) 4)))
                   (or (not best) (< distance best-distance)))
          (setq best phrase
                best-distance distance))))))

(defun whisper-voice--run-phrase (text phrases buffer)
  "Do what the phrase TEXT in PHRASES says, if BUFFER is still selected."
  (let* ((heard (whisper-voice--normalize text))
         (exact (assoc heard phrases))
         (match (or exact (whisper-voice--closest heard phrases))))
    (cond
     ((not match)
      (message "No voice command for \"%s\"" (string-trim text)))
     ((not (whisper-voice--selected-p buffer))
      (message "Did not %s, as you have switched buffer" (whisper-voice--describe (cdr match))))
     ((or exact
          (y-or-n-p (format "Heard \"%s\".  Did you mean \"%s\" (%s)? "
                            (string-trim text) (car match)
                            (whisper-voice--describe (cdr match)))))
      (save-current-buffer (whisper-voice--act (cdr match)))))))

(defun whisper-voice--command-spoken (text)
  "Do what the phrase TEXT says, once transcribing has been cleaned up after."
  ;; Not from the process sentinel, where commands could not be quit
  (run-at-time 0 nil #'whisper-voice--run-phrase text (whisper-voice--phrases)
               (current-buffer)))

;;;###autoload
(defun whisper-voice-run (&optional arg)
  "Record a phrase and do what `whisper-voice-commands' says it does.
As with `whisper-run', which ARG is passed to, call this again to stop
recording."
  (interactive "P")
  (let ((whisper-text-function #'whisper-voice--command-spoken)
        ;; Commands are useful in read-only buffers too
        (whisper-insert-text-at-point nil)
        (whisper-save-recordings nil))
    (whisper-run arg)))

;;;; While dictating

(defun whisper-voice--regexp (phrases)
  "Return a regexp for a trigger word followed by one of PHRASES as group 1."
  (let ((separator "[^[:alnum:]]+"))
    (cl-flet ((words (string)
                (mapconcat #'regexp-quote (split-string (whisper-voice--normalize string))
                           separator)))
      (concat "\\b\\(?:"
              (mapconcat #'words (whisper-voice--for-language whisper-voice-triggers) "\\|")
              "\\)" separator "\\("
              ;; Longest first, in case one is the start of another
              (mapconcat #'words
                         (sort (mapcar #'car phrases)
                               (lambda (a b) (> (length a) (length b))))
                         "\\|")
              "\\)\\b[.,;:!?]*"))))

(defun whisper-voice--split (text)
  "Split TEXT into a list of strings to insert and commands to run.
Phrases that insert something are already replaced."
  (let ((phrases (whisper-voice--phrases))
        (case-fold-search t)
        (start 0)
        (pieces (list "")))
    (cl-flet ((add (string)
                (if (stringp (car pieces))
                    (setcar pieces (concat (car pieces) string))
                  (push string pieces))))
      (when (and phrases (whisper-voice--for-language whisper-voice-triggers))
        (with-syntax-table (standard-syntax-table)
          (let ((regexp (whisper-voice--regexp phrases)))
            (while (string-match regexp text start)
              (let* ((end (match-end 0))
                     (before (substring text start (match-beginning 0)))
                     (action (cdr (assoc (whisper-voice--normalize (match-string 1 text))
                                         phrases)))
                     (string-p (stringp action)))
                (add (if (and string-p (string-prefix-p "\n" action))
                         (string-trim-right before)
                       before))
                (if string-p (add action) (push action pieces))
                ;; No space first on a line, or doubled by leaving out a command
                (when (or (not string-p) (string-suffix-p "\n" action))
                  (setq end (string-match "[^ \t\n]\\|\\'" text end)))
                (setq start end))))))
      (add (substring text start)))
    (delete "" (nreverse pieces))))

(defun whisper-voice--performed (buffer)
  "Finish inserting text in BUFFER.
If recording goes on, what is said next goes where point is now."
  (if (not (whisper-recording-p))
      (run-hooks 'whisper-after-insert-hook)
    (let ((end (whisper--session-end-marker whisper--session)))
      (when (and (buffer-live-p buffer) (eq buffer (marker-buffer end)))
        (with-current-buffer buffer
          (set-marker end (point))
          (when whisper--live
            (move-overlay (whisper--live-overlay whisper--live) (point) (point))))))))

(defun whisper-voice--strings (pieces)
  "Return the strings in PIECES as one."
  (apply #'concat (cl-remove-if-not #'stringp pieces)))

(defun whisper-voice--go-to (marker)
  "Go to MARKER, also if the buffer is narrowed to somewhere else."
  (unless (<= (point-min) marker (point-max))
    (widen))
  (goto-char marker))

(defun whisper-voice--perform (pieces marker)
  "Insert the strings and run the commands in PIECES, starting at MARKER."
  (let ((buffer (marker-buffer marker)))
    (cond
     ((not (buffer-live-p buffer))
      (whisper--rescue (whisper-voice--strings pieces))
      (message "The buffer to insert text in is gone.  The text is in %s"
               whisper--rescue-buffer-name))
     ((whisper-voice--selected-p buffer)
      (save-current-buffer
        (set-buffer buffer)
        (whisper-voice--go-to marker)
        (dolist (piece pieces)
          ;; Do not lose the rest of the text
          (condition-case err
              (whisper-voice--act piece)
            ((error quit)
             (if (stringp piece)
                 (progn
                   (whisper--rescue piece)
                   (message "%s.  The text is in %s" (error-message-string err)
                            whisper--rescue-buffer-name))
               (message "Voice command %s failed: %s" (whisper-voice--name piece)
                        (error-message-string err))))))
        (whisper-voice--performed buffer)))
     (t
      (with-current-buffer buffer
        (save-excursion
          (save-restriction
            (whisper-voice--go-to marker)
            (condition-case err
                (whisper--insert-text (whisper-voice--strings pieces))
              (error
               (whisper--rescue (whisper-voice--strings pieces))
               (message "%s.  The text is in %s" (error-message-string err)
                        whisper--rescue-buffer-name)))
            (whisper-voice--performed buffer))))
      (message "Did not run %s, as you have switched buffer"
               (mapconcat #'whisper-voice--name (cl-remove-if #'stringp pieces) ", "))))
    (set-marker marker nil)))

;;;###autoload
(defun whisper-voice-dictated (text)
  "Insert TEXT, doing what phrases after a trigger word in it say.
See `whisper-voice-commands' and `whisper-voice-triggers'.  This is for use as
`whisper-text-function'.  If any commands are run, the cursor stays where they
and the text leave it, whatever `whisper-return-cursor' is."
  (let ((pieces (whisper-voice--split text)))
    (when (stringp (car pieces))
      (setq pieces (cons (whisper--separate (car pieces)) (cdr pieces))))
    (if (cl-every #'stringp pieces)
        (whisper--insert-at-marker (apply #'concat pieces))
      (setf (whisper--session-inserted whisper--session)
            (or (car (last (cl-remove-if-not #'stringp pieces)))
                (whisper--session-inserted whisper--session)
                ""))
      (run-at-time 0 nil #'whisper-voice--perform pieces
                   (copy-marker (whisper--session-end-marker whisper--session))))))

(defun whisper-voice--splittable-p (text)
  "Return nil if TEXT ends with a trigger word, with the phrase still to come."
  (let ((words (split-string (whisper-voice--normalize text))))
    (not (member (car (last words))
                 (mapcar #'whisper-voice--normalize
                         (whisper-voice--for-language whisper-voice-triggers))))))

;; Insert text during recording with `whisper-live-preview'
(put 'whisper-voice-dictated 'whisper-incremental #'whisper-voice--splittable-p)

(provide 'whisper-voice)
;;; whisper-voice.el ends here
