;;; whisper-test-helpers.el --- Helpers for the tests of whisper.el  -*- lexical-binding: t; -*-

;;; Commentary:

;; Used by the other test files.
;;
;; Requests go through the real curl to a stub HTTP server in this Emacs.  No
;; audio is recorded.

;;; Code:

(require 'auth-source)
(require 'cl-lib)
(require 'ert)
(require 'whisper)
(require 'whisper-voice)
(require 'whisper-voice-mark)

(defmacro whisper-test--with-env (&rest body)
  "Run BODY with default settings, an audio file of its own and clean state.
The audio file is `whisper--temp-file', so whisper uses it without FFmpeg."
  (declare (indent 0) (debug t))
  `(let* ((whisper--temp-file (make-temp-file "whisper-test-" nil ".wav" "not really audio"))
          (whisper--session nil)
          (whisper-text-function nil)
          (whisper--ffmpeg-input-file nil)
          (whisper--recording-process nil)
          (whisper--transcribing-process nil)
          (whisper--using-whispercpp nil)
          (whisper-server-mode 'openai)
          (whisper-server-baseurl nil)
          (whisper-openai-api-key "secret")
          (auth-sources nil)
          (whisper-openai-model "some-model")
          (whisper-language "en")
          (whisper-translate nil)
          (whisper-segment-timestamps nil)
          (whisper-paragraph-pause nil)
          (whisper-live-preview nil)
          (whisper-save-recordings nil)
          (whisper-save-recordings-format "T%Y")
          (whisper--live nil)
          (whisper-insert-text-at-point t)
          (whisper-return-cursor 'start)
          (whisper-before-transcription-hook '(whisper--check-buffer-read-only-p))
          (whisper-after-transcription-hook nil)
          (whisper-after-insert-hook nil)
          (global-mode-string nil)
          ;; For messages to have the same quotes in any locale
          (text-quoting-style 'grave))
     (unwind-protect (progn ,@body)
       (delete-file whisper--temp-file))))

(defun whisper-test--wait ()
  "Wait until all processes have ended, signaling any error from their sentinels."
  ;; Emacs otherwise catches and only prints errors in sentinels
  (let ((debug-on-error t)
        (deadline (+ (float-time) 60)))
    ;; Its sentinel kills the buffer
    (while (and whisper--recording-process
                (buffer-live-p (process-buffer whisper--recording-process)))
      (when (> (float-time) deadline)
        (error "Timed out"))
      (accept-process-output nil 0.05))
    (while (whisper-transcribing-p)
      (when (> (float-time) deadline)
        (error "Timed out"))
      (accept-process-output nil 0.05))
    ;; The sentinel may run a little after the process has ended
    (while (and (get-buffer whisper--stdout-buffer-name)
                (< (float-time) deadline))
      (accept-process-output nil 0.05))))

(defun whisper-test--error (thunk)
  "Return the message of the error that calling THUNK signals."
  (error-message-string (should-error (funcall thunk))))

(defun whisper-test--serve (status body function)
  "Call FUNCTION with the URL of a server answering with STATUS and BODY.
If STATUS is nil it never answers.  BODY can also be a function that is called
with the request and returns the body.  Return the requests it got, last first."
  (let* ((requests nil)
         (server
          (make-network-process
           :name "whisper-test-server" :server t :host 'local :family 'ipv4
           :service t :noquery t :coding 'binary
           :filter
           (lambda (connection data)
             (let ((request (concat (process-get connection 'request) data)))
               (process-put connection 'request request)
               (when (and (string-match "\r\n\r\n" request)
                          (let ((start (match-end 0))
                                (case-fold-search t))
                            (string-match "^content-length: \\([0-9]+\\)" request)
                            (>= (- (length request) start)
                                (string-to-number (match-string 1 request)))))
                 (push request requests)
                 (when status
                   (let ((body (if (functionp body) (funcall body request) body)))
                     (process-send-string
                      connection
                      (format
                       "HTTP/1.1 %s\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                       status (string-bytes body) (encode-coding-string body 'utf-8))))
                   (delete-process connection))))))))
    (unwind-protect
        (funcall function
                 (format "http://127.0.0.1:%d/" (process-contact server :service)))
      (delete-process server))
    requests))

(defun whisper-test--field-p (name value request)
  "Non-nil if REQUEST has the form field NAME with VALUE."
  (string-match-p (format "name=\"%s\"\r\n\r\n%s\r\n" (regexp-quote name) (regexp-quote value))
                  request))

(defun whisper-test--audio (&rest parts)
  "Return audio of PARTS, each a list of seconds and a sample value below 128."
  (mapconcat (pcase-lambda (`(,seconds ,value))
               (apply #'concat (make-list (round (* seconds 16000)) (unibyte-string value 0))))
             parts ""))

(defun whisper-test--segments (&rest segments)
  "Return parsed SEGMENTS, each a list of (WORD START END) lists."
  (cl-flet ((table (&rest plist)
              (let ((table (make-hash-table :test #'equal)))
                (cl-loop for (key value) on plist by #'cddr do (puthash key value table))
                table)))
    (vconcat (mapcar (lambda (words)
                       (table "text" (mapconcat #'car words "")
                              "start" (nth 1 (car words))
                              "end" (nth 2 (car (last words)))
                              "words" (vconcat (mapcar (pcase-lambda (`(,word ,start ,end))
                                                         (table "word" word "start" start "end" end))
                                                       words))))
                     segments))))

(defun whisper-test--live (audio responses function)
  "Pretend to record AUDIO with a live preview.
RESPONSES are bodies to answer requests with, the last of which is repeated.
Call FUNCTION while recording, in the buffer, then stop recording and wait.
Return a list of the resulting text and the requests, first first."
  (let* ((source (make-temp-file "whisper-test-source"))
         (whisper-live-preview t)
         (whisper-live-preview-interval 0)
         text requests)
    (unwind-protect
        (cl-letf (((symbol-function 'whisper--record-command)
                   (lambda (file)
                     (list "sh" "-c" (concat "trap 'exit 255' INT; "
                                             ;; All of it at once
                                             "cp \"$0\" \"$1.new\"; mv \"$1.new\" \"$1\"; "
                                             "while :; do sleep 0.02; done")
                           source file))))
          (whisper--write-audio audio source)
          (setq requests
                (whisper-test--serve
                 "200 OK"
                 (lambda (_) (if (cdr responses) (pop responses) (car responses)))
                 (lambda (url)
                   (let ((whisper-openai-api-baseurl url))
                     (with-temp-buffer
                       (insert "[]")
                       (goto-char 2)
                       (whisper-run)
                       (funcall function)
                       (whisper-run)
                       (whisper-test--wait)
                       (setq text (buffer-string))
                       (should-not (overlays-in (point-min) (point-max)))))))))
      (delete-file source))
    (should-not whisper--live)
    (should-not (file-expand-wildcards
                 (concat (file-name-sans-extension whisper--temp-file) "-live*")))
    (list text (nreverse requests))))

(defun whisper-test--preview ()
  "Return the preview shown in the current buffer."
  (cl-loop for overlay in (overlays-in (point-min) (point-max))
           thereis (overlay-get overlay 'after-string)))

(defun whisper-test--wait-preview (text)
  "Wait until TEXT is shown as preview."
  (let ((deadline (+ (float-time) 10)))
    (while (not (equal (whisper-test--preview) text))
      (when (> (float-time) deadline)
        (error "Preview is %S, not %S" (whisper-test--preview) text))
      (accept-process-output nil 0.02))))

(defun whisper-test--split-response (first second)
  "Return a response with the text FIRST and SECOND, with a pause between them."
  (json-serialize
   `(:text ,(concat first " " second)
     :segments [(:text ,first :start 1 :end 3) (:text ,second :start 3.2 :end 6)])))

(defvar whisper-test--ran nil
  "What `whisper-test--command' was run with, last first.")

(defun whisper-test--command ()
  "Record the text before point."
  (interactive)
  (push (buffer-substring (point-min) (point)) whisper-test--ran))

(defmacro whisper-test--with-voice (said &rest body)
  "Run BODY in a selected buffer, with SAID as what is transcribed."
  (declare (indent 1) (debug t))
  `(whisper-test--with-env
     (let ((whisper-server-mode nil)
           (whisper-install-whispercpp nil)
           (whisper-test--ran nil)
           (whisper-voice-confirm-commands nil)
           (whisper-voice-mode-commands nil)
           (whisper-voice-triggers '(("en" . "computer") ("sv" . "dator")))
           (whisper-voice-commands
            '(("en" ("Do it" . whisper-test--command) ("do it now" . "NOW") ("new line" . "\n"))
              ("sv" ("ångra det" . whisper-test--command)))))
       (cl-letf (((symbol-function 'whisper-command)
                  (lambda (_file) (list "printf" "%s" ,said))))
         (save-window-excursion
           (with-temp-buffer
             (set-window-buffer nil (current-buffer))
             ,@body))))))

(defvar whisper-test--texts nil "What `whisper-test--take' has been called with.")

(defun whisper-test--take (text)
  "Remember TEXT, and insert a sign of it."
  (push text whisper-test--texts)
  (insert "<>"))

(defmacro whisper-test--with-texts (&rest body)
  "Run BODY with a phrase that takes text."
  (declare (indent 0) (debug t))
  `(whisper-test--with-voice ""
     (let ((whisper-voice-commands
            '(("en" ("note" :text whisper-test--take) ("do it" . whisper-test--command)
               ("new line" . "\n"))))
           (whisper-voice--text-mark nil)
           (whisper-test--texts nil))
       (setq whisper--session (make-whisper--session :buffer (current-buffer)))
       (set-marker (whisper--session-marker whisper--session) (point))
       (set-marker (whisper--session-end-marker whisper--session) (point))
       ,@body)))

(defun whisper-test--rescued ()
  "Return the rescued text, if any, and forget it."
  (when-let* ((buffer (get-buffer whisper--rescue-buffer-name)))
    (prog1 (with-current-buffer buffer (buffer-string))
      (kill-buffer buffer))))

(defun whisper-test--contents (file)
  "Return the contents of FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(provide 'whisper-test-helpers)
;;; whisper-test-helpers.el ends here
