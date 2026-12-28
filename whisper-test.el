;;; whisper-test.el --- Tests for whisper.el  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with "make test".
;;
;; Requests go through the real curl to a stub HTTP server in this Emacs.  No
;; audio is recorded, and whisper.cpp is not needed.
;;
;; Tests tagged `:integration' talk to a live lemonade server on
;; localhost:13305, and are skipped when it, the model or espeak-ng is missing.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'whisper)
(require 'whisper-voice)

;;;; Helpers

(defmacro whisper-test--with-env (&rest body)
  "Run BODY with default settings, an audio file of its own and clean state.
The audio file is `whisper--temp-file', so whisper uses it without FFmpeg."
  (declare (indent 0) (debug t))
  `(let* ((whisper--temp-file (make-temp-file "whisper-test-" nil ".wav" "not really audio"))
          (whisper--marker (make-marker))
          (whisper--point-buffer nil)
          (whisper--text-function nil)
          (whisper-text-function nil)
          (whisper--ffmpeg-input-file nil)
          (whisper--recording-process nil)
          (whisper--transcribing-process nil)
          (whisper--using-whispercpp nil)
          (whisper-server-mode 'openai)
          (whisper-server-baseurl nil)
          (whisper-openai-api-key "secret")
          (whisper-openai-model "some-model")
          (whisper-language "en")
          (whisper-translate nil)
          (whisper-segment-timestamps nil)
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

(defun whisper-test--transcribe ()
  "Transcribe into a buffer containing \"[]\", between the brackets.
Return a list of the resulting text and the position of point."
  (with-temp-buffer
    (insert "[]")
    (goto-char 2)
    (whisper-run whisper--temp-file)
    (whisper-test--wait)
    (list (buffer-string) (point))))

(defun whisper-test--error (thunk)
  "Return the message of the error that calling THUNK signals."
  (error-message-string (should-error (funcall thunk))))

(defun whisper-test--serve (status body function)
  "Call FUNCTION with the URL of a server answering with STATUS and BODY.
If STATUS is nil it never answers.  Return the requests it got, last first."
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
                   (process-send-string
                    connection
                    (format "HTTP/1.1 %s\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                            status (string-bytes body) (encode-coding-string body 'utf-8)))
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

;;;; Transcribing with a server

(ert-deftest whisper-test-openai ()
  (whisper-test--with-env
    (let* (result
           (requests
            (whisper-test--serve
             "200 OK" "{\"text\":\"blåbär\"}"
             (lambda (url)
               (let ((whisper-openai-api-baseurl url))
                 (setq result (whisper-test--transcribe))))))
           (request (car requests)))
      (should (equal result '("[blåbär]" 2)))
      (should (= (length requests) 1))
      (should (string-prefix-p "POST /v1/audio/transcriptions " request))
      (should (string-match-p "^Authorization: Bearer secret\r$" request))
      (should (string-search "not really audio" request))
      (should (whisper-test--field-p "model" "some-model" request))
      (should (whisper-test--field-p "language" "en" request))
      ;; Cleaned up
      (should-not (get-buffer whisper--stdout-buffer-name))
      (should-not (get-buffer whisper--stderr-buffer-name))
      (should-not global-mode-string))))

(ert-deftest whisper-test-openai-translate ()
  (whisper-test--with-env
    (let* ((whisper-translate t)
           (request
            (car (whisper-test--serve
                  "200 OK" "{\"text\":\"x\"}"
                  (lambda (url)
                    (let ((whisper-openai-api-baseurl url))
                      (whisper-test--transcribe)))))))
      (should (string-prefix-p "POST /v1/audio/translations " request))
      (should-not (string-search "name=\"language\"" request)))
    (let ((whisper-translate t)
          (whisper-openai-model "gpt-4o-transcribe"))
      (should (string-search "can't translate" (whisper-test--error #'whisper-test--transcribe))))))

(ert-deftest whisper-test-openai-needs-key ()
  (whisper-test--with-env
    (let ((whisper-openai-api-key nil))
      (should (string-search "API key not set" (whisper-test--error #'whisper-test--transcribe))))))

(ert-deftest whisper-test-remote ()
  (whisper-test--with-env
    (let* ((whisper-server-mode 'remote)
           result
           (request
            (car (whisper-test--serve
                  "200 OK" "{\"text\":\"hello\"}"
                  (lambda (url)
                    (let ((whisper-server-baseurl url))
                      (setq result (whisper-test--transcribe))))))))
      (should (equal (car result) "[hello]"))
      (should (string-prefix-p "POST /inference " request))
      (should (whisper-test--field-p "response_format" "json" request)))))

(ert-deftest whisper-test-server-error ()
  (whisper-test--with-env
    (whisper-test--serve
     "400 Bad Request" "{\"error\":{\"message\":\"no such model\"}}"
     (lambda (url)
       (let ((whisper-openai-api-baseurl url))
         (should (equal (whisper-test--error #'whisper-test--transcribe)
                        "Whisper server error: no such model")))))
    (should-not (get-buffer whisper--stdout-buffer-name))))

(ert-deftest whisper-test-connection-refused ()
  (whisper-test--with-env
    (let (closed)
      (whisper-test--serve nil nil (lambda (url) (setq closed url)))
      (let ((whisper-openai-api-baseurl closed))
        (should (string-prefix-p "Whisper request failed: curl: (7)"
                                 (whisper-test--error #'whisper-test--transcribe)))))
    (should-not (get-buffer whisper--stdout-buffer-name))))

(ert-deftest whisper-test-cancel ()
  "Canceling is not reported as an error, and inserts nothing."
  (whisper-test--with-env
    (whisper-test--serve
     nil nil
     (lambda (url)
       (let ((whisper-openai-api-baseurl url))
         (with-temp-buffer
           (whisper-run whisper--temp-file)
           (should (whisper-transcribing-p))
           (cl-letf (((symbol-function 'yes-or-no-p) #'always))
             (whisper-run))
           (whisper-test--wait)
           (should (equal (buffer-string) ""))))))))

;;;; Transcribing with a command

(ert-deftest whisper-test-subprocess ()
  (whisper-test--with-env
    (let ((whisper-server-mode nil)
          (whisper-install-whispercpp nil))
      (cl-letf (((symbol-function 'whisper-command)
                 (lambda (_file) '("printf" "\\n  some text \\n"))))
        (should (equal (whisper-test--transcribe) '("[some text]" 2))))
      (cl-letf (((symbol-function 'whisper-command) (lambda (_file) '("no-such-program"))))
        (should (string-search "Couldn't find no-such-program"
                               (whisper-test--error #'whisper-test--transcribe)))))))

(ert-deftest whisper-test-command ()
  (let ((whisper--install-path "/w/")
        (whisper-install-directory "/")
        (whisper-model "base")
        (whisper-quantize nil)
        (whisper-use-threads 3)
        (whisper-translate t)
        (whisper-language "sv")
        (whisper-show-progress-in-mode-line nil))
    (let ((args (cdr (whisper-command "in.wav"))))
      (should (equal args '("--threads" "3" "--translate" "--language" "sv"
                            "--model" "/whisper.cpp/models/ggml-base.bin"
                            "--no-timestamps" "--file" "in.wav"))))
    (let ((whisper-quantize "q5_0"))
      (should (equal (whisper--model-file t) "/whisper.cpp/models/ggml-base-q5_0.bin")))))

(ert-deftest whisper-test-record-command ()
  (cl-letf (((symbol-function 'executable-find) #'always))
    (let ((whisper--ffmpeg-input-format "pulse")
          (whisper--ffmpeg-input-device "default")
          (whisper--ffmpeg-input-file nil)
          (whisper-recording-timeout 300))
      (should (equal (whisper--record-command "out.wav")
                     '("ffmpeg" "-loglevel" "error" "-f" "pulse" "-i" "default" "-t" "300"
                       "-ac" "1" "-ar" "16000" "-y" "out.wav")))
      ;; Files are not cut off
      (let ((whisper--ffmpeg-input-file "in.mp3"))
        (should (equal (whisper--record-command "out.wav")
                       '("ffmpeg" "-loglevel" "error" "-i" "in.mp3" "-ac" "1" "-ar" "16000" "-y" "out.wav"))))
      (let ((whisper--ffmpeg-input-device nil))
        (should-error (whisper--record-command "out.wav"))))))

(ert-deftest whisper-test-temp-file-expanded ()
  "FFmpeg and curl do not expand \"~\" in file names."
  (with-temp-buffer
    (should (zerop (call-process
                    (expand-file-name invocation-name invocation-directory) nil t nil
                    "-Q" "--batch"
                    "--eval" "(setq temporary-file-directory \"~/some-dir/\")"
                    "-L" (file-name-directory (locate-library "whisper"))
                    "-l" "whisper"
                    "--eval" "(princ whisper--temp-file)")))
    (should (equal (buffer-string) (expand-file-name "~/some-dir/emacs-whisper.wav")))))

(ert-deftest whisper-test-record-error ()
  (whisper-test--with-env
    (dolist (case '(("echo oops >&2; exit 1" . "FFmpeg failed to record audio: oops")
                    ;; FFmpeg uses colors
                    ("printf '\\033[1;35m[out] \\033[0mred\\n' >&2; exit 1"
                     . "FFmpeg failed to record audio: [out] red")
                    ("exit 1" . "FFmpeg failed to record audio: no output")))
      (cl-letf (((symbol-function 'whisper--record-command)
                 (lambda (_file) (list "sh" "-c" (car case)))))
        (with-temp-buffer
          (should (equal (whisper-test--error (lambda () (whisper-run) (whisper-test--wait)))
                         (cdr case))))))
    (should-not global-mode-string)))

(ert-deftest whisper-test-convert-error ()
  (skip-unless (executable-find "ffmpeg"))
  (whisper-test--with-env
    (let ((file (make-temp-file "whisper-test-" nil ".mp3" "not really audio")))
      (unwind-protect
          (with-temp-buffer
            (should (string-match-p
                     "\\`FFmpeg failed to convert given file: \\(.\\|\n\\)*Invalid data"
                     (whisper-test--error (lambda () (whisper-run file) (whisper-test--wait))))))
        (delete-file file)))))

(ert-deftest whisper-test-replay ()
  (whisper-test--with-env
    (let (command)
      (cl-letf (((symbol-function 'executable-find) #'always)
                ((symbol-function 'start-process)
                 (lambda (_name _buffer &rest args) (setq command args))))
        (whisper-replay)
        (should (equal (car command) "ffplay"))
        (should (equal (car (last command)) whisper--temp-file))
        (let ((whisper--temp-file "/nonexistent.wav"))
          (should-error (whisper-replay)))))))

(ert-deftest whisper-test-no-output ()
  "Getting no text is not an error, and the message about it stays visible."
  (whisper-test--with-env
    (let* ((whisper-server-mode nil)
           (whisper-install-whispercpp nil)
           (whisper-after-transcription-hook (list (lambda () (error "Not to be run"))))
           (output "")
           (echo-area nil))
      ;; There is no echo area in batch mode
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (setq echo-area (and format (apply #'format format args)))))
                ((symbol-function 'current-message) (lambda () echo-area))
                ((symbol-function 'whisper-command) (lambda (_file) (list "printf" output))))
        (should (equal (whisper-test--transcribe) '("[]" 2)))
        (should (equal echo-area "Whisper command produced no output"))
        ;; While the progress message does not
        (setq output "text"
              whisper-after-transcription-hook nil)
        (should (equal (whisper-test--transcribe) '("[text]" 2)))
        (should-not echo-area)))))

;;;; Output

(defun whisper-test--parse (json)
  "Return the text in the server response JSON."
  (with-temp-buffer
    (insert json)
    (whisper--pre-process-json-output)
    (buffer-string)))

(ert-deftest whisper-test-parse-response ()
  (should (equal (whisper-test--parse "{\"text\":\" hi\"}") " hi"))
  (should (equal (whisper-test--parse "{\"text\":\"\"}") ""))
  (pcase-dolist (`(,json ,message)
                 '(("{\"error\":{\"message\":\"100% bad\"}}" "100% bad")
                   ("{\"error\":\"plain\"}" "plain")
                   ("{\"error\":{\"message\":\"a\",\"details\":{\"response\":{\"error\":{\"message\":\"b\"}}}}}"
                    "a: b")
                   ("{\"error\":null}" "{\"error\":null}")
                   ("[1]" "[1]")
                   ("<html>502</html>\n" "<html>502</html>")
                   ("" "empty response")))
    (should (equal (whisper-test--error (lambda () (whisper-test--parse json)))
                   (concat "Whisper server error: " message)))))

(ert-deftest whisper-test-segment-timestamps ()
  (whisper-test--with-env
    (dolist (mode '(openai remote))
      (dolist (whisper-segment-timestamps '(t nil))
        (let* ((whisper-server-mode mode)
               text
               (request
                (car (whisper-test--serve
                      "200 OK"
                      ;; The last segment is not in the text
                      "{\"text\":\" One. Two.\",\"segments\":[\
{\"text\":\" One.\",\"start\":0,\"end\":1.5},\
{\"text\":\" Two.\",\"start\":1.5,\"end\":3.0},\
{\"text\":\"Three\",\"start\":3.0,\"end\":4.0}]}"
                      (lambda (url)
                        (let ((whisper-openai-api-baseurl url)
                              (whisper-server-baseurl url))
                          (setq text (car (whisper-test--transcribe)))))))))
          (should (eq whisper-segment-timestamps
                      (and (whisper-test--field-p "response_format" "verbose_json" request) t)))
          (should (equal text "[ One. Two.]"))
          (should-not (get-text-property 0 'whisper-start text))
          (should (equal (get-text-property 2 'whisper-start text) 0))
          (should (equal (get-text-property 2 'whisper-end text) 1.5))
          (should (equal (get-text-property 7 'whisper-start text) 1.5))
          (should (equal (get-text-property 7 'whisper-end text) 3.0)))))))

(ert-deftest whisper-test-cursor-and-hooks ()
  (whisper-test--with-env
    (let* ((whisper-server-mode nil)
           (whisper-install-whispercpp nil)
           (inserted 0)
           (whisper-after-transcription-hook (list (lambda () (upcase-region (point-min) (point-max)))))
           (whisper-after-insert-hook (list (lambda () (cl-incf inserted)))))
      (cl-letf (((symbol-function 'whisper-command) (lambda (_file) '("printf" "abc"))))
        (let ((whisper-return-cursor 'end))
          (should (equal (whisper-test--transcribe) '("[ABC]" 5))))
        (should (= inserted 1))
        ;; Into a buffer of its own
        (let ((whisper-insert-text-at-point nil)
              (whisper-display-transcription-buffer nil)
              (whisper-transcription-buffer-name-function (lambda () "*whisper-test*")))
          (should (equal (whisper-test--transcribe) '("[]" 2)))
          (with-current-buffer "*whisper-test*"
            (should (equal (buffer-string) "ABC"))
            (kill-buffer)))))))

(ert-deftest whisper-test-text-function ()
  (whisper-test--with-env
    (let ((whisper-server-mode nil)
          (whisper-install-whispercpp nil)
          (calls nil))
      (cl-letf (((symbol-function 'whisper-command) (lambda (_file) '("printf" "abc"))))
        (with-temp-buffer
          (insert "[]")
          (goto-char 2)
          (let ((buffer (current-buffer)))
            ;; Only bound while starting
            (let ((whisper-text-function
                   (lambda (text) (push (list text (current-buffer) (point)) calls))))
              (whisper-run whisper--temp-file))
            (goto-char 1)
            (whisper-test--wait)
            (should (equal calls `(("abc" ,buffer 2))))
            (should (equal (buffer-string) "[]"))))
        ;; The next one is inserted as usual
        (should (equal (whisper-test--transcribe) '("[abc]" 2)))
        (should (= (length calls) 1))))))

(ert-deftest whisper-test-read-only-buffer ()
  (whisper-test--with-env
    (with-temp-buffer
      (setq buffer-read-only t)
      (should-error (whisper-run whisper--temp-file))
      (should-not (whisper-transcribing-p)))))

;;;; Settings

(ert-deftest whisper-test-server-address ()
  (let ((whisper-server-baseurl "http://example.org:1234"))
    (should (equal (whisper--server-base-url) "http://example.org:1234"))
    (should (equal (whisper--server-host) "example.org"))
    (should (equal (whisper--server-port) 1234)))
  (let ((whisper-server-baseurl nil))
    (should (equal (whisper--server-base-url) "http://127.0.0.1:8642"))))

(ert-deftest whisper-test-model-consistency ()
  (cl-flet ((ok-p (model language &optional quantize)
              (let ((whisper-model model)
                    (whisper-language language)
                    (whisper-quantize quantize))
                (condition-case nil
                    (progn (whisper--check-model-consistency) t)
                  (error nil)))))
    (should (ok-p "base" "auto"))
    (should (ok-p "base.en" "en"))
    (should (ok-p "large-v3-turbo" "sv" "q5_0"))
    (should-not (ok-p "base.en" "sv"))
    (should-not (ok-p "base" "swedish"))
    (should-not (ok-p "huge" "en"))
    (should-not (ok-p "base" "en" "q9"))))

(ert-deftest whisper-test-select-language ()
  (let ((whisper-language "en"))
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Swedish")))
      (whisper-select-language))
    (should (equal whisper-language "sv"))))

;;;; Voice commands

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

(defun whisper-test--wait-voice ()
  "Wait for transcribing and what is done directly after it."
  (whisper-test--wait)
  (sit-for 0.02)
  (accept-process-output nil 0.02))

(ert-deftest whisper-test-voice-run ()
  (dolist (case '(("en" " Do it.\n" t) ("en" "do, IT!" t) ("sv" "Ångra det." t) ("auto" "ångra det" t)
                  ("sv" "do it" nil) ("en" "please do it" nil) ("en" "..." nil)))
    (pcase-let ((`(,language ,said ,runs) case))
      (whisper-test--with-voice said
        (let ((whisper-language language))
          (setq buffer-read-only t)
          (whisper-voice-run whisper--temp-file)
          (whisper-test--wait-voice)
          (should (equal (list case whisper-test--ran) (list case (and runs '("")))))
          (should (equal (buffer-string) "")))))))

(ert-deftest whisper-test-voice-asks ()
  (dolist (answer '(t nil))
    ;; When only close to a phrase
    (whisper-test--with-voice "Do at."
      (let (question)
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (prompt) (setq question prompt) answer)))
          (whisper-voice-run whisper--temp-file)
          (whisper-test--wait-voice)
          (should (string-search "\"Do at.\"" question))
          (should (eq answer (and whisper-test--ran t))))))
    ;; When told to
    (whisper-test--with-voice "do it"
      (let ((whisper-voice-confirm-commands '(whisper-test--command)))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) answer)))
          (whisper-voice-run whisper--temp-file)
          (whisper-test--wait-voice)
          (should (eq answer (and whisper-test--ran t))))))))

(ert-deftest whisper-test-voice-switched-buffer ()
  (whisper-test--with-voice "do it"
    (whisper-voice-run whisper--temp-file)
    (set-window-buffer nil (get-buffer-create "*scratch*"))
    (whisper-test--wait-voice)
    (should-not whisper-test--ran))
  ;; Text is still inserted where it belongs
  (whisper-test--with-voice "One. Computer, do it. Two."
    (let ((whisper-text-function #'whisper-voice-dictated))
      (whisper-run whisper--temp-file))
    (set-window-buffer nil (get-buffer-create "*scratch*"))
    (whisper-test--wait-voice)
    (should-not whisper-test--ran)
    (should (equal (buffer-string) "One. Two."))))

(ert-deftest whisper-test-voice-dictated ()
  (whisper-test--with-voice "One. Computer, do it. Two. Computer: new line. Three."
    (insert "[]")
    (goto-char 2)
    (let ((whisper-text-function #'whisper-voice-dictated))
      (whisper-run whisper--temp-file))
    (goto-char 1)
    (whisper-test--wait-voice)
    (should (equal whisper-test--ran '("[One. ")))
    (should (equal (buffer-string) "[One. Two.\nThree.]"))
    (should (looking-at-p "]")))
  ;; A failing command does not lose the rest
  (whisper-test--with-voice "One. Computer, do it. Two."
    (cl-letf (((symbol-function 'whisper-test--command)
               (lambda () (interactive) (user-error "Oops")))
              (whisper-text-function #'whisper-voice-dictated))
      (whisper-run whisper--temp-file)
      (whisper-test--wait-voice))
    (should (equal (buffer-string) "One. Two.")))
  ;; With no commands, the cursor is placed as usual
  (whisper-test--with-voice "One. Computer, new line. Two."
    (let ((whisper-text-function #'whisper-voice-dictated))
      (whisper-run whisper--temp-file))
    (whisper-test--wait-voice)
    (should (equal (buffer-string) "One.\nTwo."))
    (should (= (point) 1))))

(ert-deftest whisper-test-voice-split ()
  (whisper-test--with-voice ""
    (pcase-dolist (`(,text . ,pieces)
                   '(("Just text, do it." "Just text, do it.")
                     ("My computer is slow." "My computer is slow.")
                     ("Microcomputer do it" "Microcomputer do it")
                     ("Computer, do items" "Computer, do items")
                     ("COMPUTER. Do it!" whisper-test--command)
                     ("A computer do it now, b" "A NOW b")
                     ("Computer do it computer do it" whisper-test--command whisper-test--command)
                     ("Dator, ångra det" "Dator, ångra det")
                     ("" )))
      (should (equal (cons text (whisper-voice--split text)) (cons text pieces))))
    (let ((whisper-voice-triggers nil))
      (should (equal (whisper-voice--split "computer do it") '("computer do it"))))
    (let ((whisper-language "sv"))
      (should (equal (whisper-voice--split "Dator, Ångra det. Hej") '(whisper-test--command "Hej"))))))

(ert-deftest whisper-test-voice-default-commands ()
  (pcase-dolist (`(,_ . ,phrases) (default-value 'whisper-voice-commands))
    (pcase-dolist (`(,_ . ,action) phrases)
      (should (or (stringp action) (commandp action))))))

;;;; Live server

(ert-deftest whisper-test-lemonade ()
  :tags '(:integration)
  (let ((url "http://localhost:13305/")
        (model "cohere-transcribe2-nano-FLM"))
    (skip-unless (executable-find "espeak-ng"))
    (skip-unless (zerop (call-process "curl" nil nil nil "-s" "-f" "-m" "2" "-o" "/dev/null"
                                      (concat url "v1/models/" model))))
    (whisper-test--with-env
      (let ((whisper-openai-api-baseurl url)
            (whisper-openai-model model))
        (should (zerop (call-process "espeak-ng" nil nil nil "-w" whisper--temp-file
                                     "The quick brown fox jumps over the lazy dog.")))
        (should (string-match-p "brown fox" (car (whisper-test--transcribe))))
        ;; The real thing nests the message
        (let ((whisper-language "auto"))
          (should (string-search "no language 'auto'"
                                 (whisper-test--error #'whisper-test--transcribe))))))))

(provide 'whisper-test)
;;; whisper-test.el ends here
