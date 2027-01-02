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
(require 'whisper-voice-mark)
(require 'whisper-transcribe)

;;;; Helpers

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

;;;; Transcribing with a server

(ert-deftest whisper-test-openai ()
  (whisper-test--with-env
    (let* (result
           mode-line
           (requests
            (whisper-test--serve
             "200 OK" (lambda (_) (setq mode-line global-mode-string) "{\"text\":\"blåbär\"}")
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
      (should mode-line)
      ;; Cleaned up
      (should-not whisper--session)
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

(ert-deftest whisper-test-remote-translate ()
  (whisper-test--with-env
    (pcase-dolist (`(,whisper-translate . ,value) '((t . "true") (nil . "false")))
      (let ((request
             (car (whisper-test--serve
                   "200 OK" "{\"text\":\"x\"}"
                   (lambda (url)
                     (let ((whisper-server-mode 'remote)
                           (whisper-server-baseurl url))
                       (whisper-test--transcribe)))))))
        (should (whisper-test--field-p "translate" value request))))))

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

(ert-deftest whisper-test-local-server ()
  :tags '(:slow)
  (whisper-test--with-env
    (let* ((directory (file-name-as-directory (make-temp-file "whisper-test-" t)))
           (program (concat directory "build/bin/whisper-server"))
           (whisper--install-path directory)
           (whisper-install-directory directory)
           (whisper-install-whispercpp nil)
           (whisper-server-mode 'local)
           (whisper--server-process nil)
           (whisper-model "base")
           (whisper-quantize nil)
           (whisper-translate t)
           (whisper-use-threads 3)
           (wait (symbol-function 'sleep-for)))
      (unwind-protect
          ;; It gives the server a second to start
          (cl-letf (((symbol-function 'sleep-for)
                     (lambda (seconds &rest _) (funcall wait (min seconds 0.3)))))
            (should (string-search "Couldn't find whisper-server"
                                   (whisper-test--error #'whisper-test--transcribe)))
            (make-directory (file-name-directory program) t)
            (write-region "#!/bin/sh\necho 'Bad model' >&2; exit 1\n" nil program nil 'silent)
            (set-file-modes program #o700)
            (should (string-search "Failed to start whisper server: Bad model"
                                   (whisper-test--error #'whisper-test--transcribe)))
            (should-not global-mode-string)
            (write-region "#!/bin/sh\necho \"$@\" >>\"$0.log\"; exec sleep 30\n"
                          nil program nil 'silent)
            (whisper-test--serve
             "200 OK" "{\"text\":\"hello\"}"
             (lambda (url)
               (let ((whisper-server-baseurl url))
                 (should (equal (car (whisper-test--transcribe)) "[hello]"))
                 ;; It is only started once
                 (should (equal (car (whisper-test--transcribe)) "[hello]"))
                 (should (equal (whisper-test--contents (concat program ".log"))
                                (format "--host 127.0.0.1 --port %s --model %s --language en \
--no-timestamps --translate --threads 3\n"
                                        (whisper--server-port) (whisper--model-file nil))))))))
        (when whisper--server-process
          (delete-process whisper--server-process))
        (dolist (name '("*whisper-server*" "*whisper-server-error*"))
          (when-let* ((buffer (get-buffer name)))
            (let ((kill-buffer-query-functions nil))
              (kill-buffer buffer))))
        (delete-directory directory t)))))

(ert-deftest whisper-test-remote-needs-no-server ()
  (whisper-test--with-env
    (cl-letf (((symbol-function 'whisper--ensure-server) (lambda () (error "Started")))
              (whisper-server-mode 'remote))
      (whisper-test--serve
       "200 OK" "{\"text\":\"hello\"}"
       (lambda (url)
         (let ((whisper-server-baseurl url))
           (should (equal (car (whisper-test--transcribe)) "[hello]"))))))))

(ert-deftest whisper-test-using-whispercpp ()
  (pcase-dolist (`(,command ,expected)
                 '(("/w/build/bin/whisper-cli" t) ("main.exe" t) ("whisper-cpp" t)
                   ("/usr/bin/python" nil) ("/bin/domain" nil) ("/w/main/other" nil)))
    (cl-letf (((symbol-function 'whisper-command) (lambda (_file) (list command "x"))))
      (should (equal (list command (and (whisper--using-whispercpp-p) t))
                     (list command expected))))))

(ert-deftest whisper-test-find-whispercpp ()
  (let ((whisper--install-path "/w"))
    (cl-letf (((symbol-function 'file-exists-p) #'ignore))
      (should (equal (whisper--find-whispercpp-main) "/w/build/bin/whisper-cli"))
      (let ((system-type 'windows-nt))
        (should (string-suffix-p "/build/bin/whisper-cli.exe" (whisper--find-whispercpp-main)))
        (should (string-suffix-p "/build/bin/whisper-server.exe"
                                 (whisper--find-whispercpp-server)))))
    ;; Where older versions have it
    (cl-letf (((symbol-function 'file-exists-p) (lambda (file) (equal file "/w/main"))))
      (should (equal (whisper--find-whispercpp-main) "/w/main")))))

(ert-deftest whisper-test-run-checks-model ()
  (whisper-test--with-env
    (let ((whisper-server-mode nil)
          (whisper-install-whispercpp t)
          (whisper-model "base.en")
          (whisper-language "sv")
          installed)
      (cl-letf (((symbol-function 'whisper--check-install-and-run)
                 (lambda (&rest _) (setq installed t))))
        (with-temp-buffer
          (should (string-search "generic model" (whisper-test--error #'whisper-run)))
          (should-not installed)
          (setq whisper-language "en")
          (whisper-run)
          (should installed))))))

(ert-deftest whisper-test-run-interrupts-installation ()
  (whisper-test--with-env
    (let ((whisper--compilation-buffer (generate-new-buffer "whisper-test")))
      (unwind-protect
          (let ((process (start-process "whisper-test" whisper--compilation-buffer "sleep" "30"))
                (deadline (+ (float-time) 5)))
            (whisper-run)
            (while (and (process-live-p process) (< (float-time) deadline))
              (accept-process-output nil 0.02))
            (should-not (process-live-p process))
            (should-not (whisper-recording-p)))
        (kill-buffer whisper--compilation-buffer)))))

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

(ert-deftest whisper-test-subprocess-error ()
  (dolist (whispercpp '(nil t))
    (whisper-test--with-env
      (let ((whisper-server-mode nil)
            (whisper-install-whispercpp nil))
        (cl-letf (((symbol-function 'whisper--using-whispercpp-p) (lambda () whispercpp))
                  ((symbol-function 'whisper-command)
                   (lambda (_file)
                     (list "sh" "-c" "echo 'No model' >&2; echo 'whisper_print_progress_callback: progress = 5%' >&2; exit 3"))))
          (should (equal (whisper-test--error #'whisper-test--transcribe)
                         "Transcribing failed: No model")))
        (cl-letf (((symbol-function 'whisper-command) (lambda (_file) '("false"))))
          (should (equal (whisper-test--error #'whisper-test--transcribe)
                         "Transcribing failed: exited with code 1")))
        (should-not (get-buffer whisper--stderr-buffer-name))
        (should-not global-mode-string)))))

(ert-deftest whisper-test-progress ()
  (whisper-test--with-env
    (let ((whisper-server-mode nil)
          (whisper-install-whispercpp nil)
          (whisper--progress-level "0")
          (deadline (+ (float-time) 10)))
      (cl-letf (((symbol-function 'whisper--using-whispercpp-p) #'always)
                ((symbol-function 'whisper-command)
                 (lambda (_file)
                   (list "sh" "-c" "echo 'whisper_print_progress_callback: progress =  45%' >&2; \
sleep 0.2; echo hello"))))
        (with-temp-buffer
          (whisper-run whisper--temp-file)
          (while (and (equal whisper--progress-level "0") (< (float-time) deadline))
            (accept-process-output nil 0.02))
          (should (equal whisper--progress-level "45"))
          (whisper-test--wait)
          (should (equal (buffer-string) "hello"))
          ;; For the next time
          (should (equal whisper--progress-level "0")))))))

(ert-deftest whisper-test-stderr-still-open ()
  "There is no question about killing the buffer for messages."
  (whisper-test--with-env
    (let ((whisper-server-mode nil)
          (whisper-install-whispercpp nil)
          asked)
      (cl-letf (((symbol-function 'whisper-command)
                 ;; Not to be ended together with the shell
                 (lambda (_file) '("sh" "-c" "trap '' HUP; sleep 1 >/dev/null & echo hello")))
                ((symbol-function 'yes-or-no-p) (lambda (_prompt) (setq asked t))))
        (should (equal (car (whisper-test--transcribe)) "[hello]")))
      (should-not asked)
      (should-not (get-buffer whisper--stderr-buffer-name)))))

(ert-deftest whisper-test-api-key-hidden ()
  "Other users can see the arguments of processes."
  (whisper-test--with-env
    (whisper-test--serve
     nil nil
     (lambda (url)
       (let ((whisper-openai-api-baseurl url))
         (with-temp-buffer
           (whisper-run whisper--temp-file)
           (let ((command (process-command whisper--transcribing-process)))
             (should (member "curl" command))
             (should-not (cl-some (lambda (argument) (string-search "secret" argument)) command)))
           (kill-process whisper--transcribing-process)
           (whisper-test--wait)))))))

(ert-deftest whisper-test-install-failed ()
  "Only what is unfinished is deleted."
  (pcase-dolist (`(,step . ,left)
                 '((download "ggml-base-q5_0.bin" "ggml-small.bin" "whisper-cli")
                   (quantize "ggml-base.bin" "ggml-small.bin" "whisper-cli")
                   (build)))
    (dolist (status '("interrupt\n" "exited abnormally with code 1\n"))
      (let* ((whisper-install-directory (file-name-as-directory (make-temp-file "whisper-test-" t)))
             (whisper-install-whispercpp t)
             (whisper-model "base")
             (whisper-quantize "q5_0")
             (whisper--install-path nil)
             (whisper--install-step step)
             (whisper--compilation-buffer (generate-new-buffer "whisper-test"))
             (base (concat whisper-install-directory "whisper.cpp/")))
        (unwind-protect
            (save-window-excursion
              (dolist (file '("build/bin/whisper-cli" "models/ggml-small.bin"
                              "models/ggml-base.bin" "models/ggml-base-q5_0.bin"))
                (make-directory (file-name-directory (concat base file)) t)
                (write-region "" nil (concat base file) nil 'silent))
              (whisper--check-install-and-run whisper--compilation-buffer status)
              (should (equal (sort (mapcar #'file-name-nondirectory
                                           (directory-files-recursively
                                            whisper-install-directory ""))
                                   #'string<)
                             left)))
          (kill-buffer whisper--compilation-buffer)
          (delete-directory whisper-install-directory t))))))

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
                       "-ac" "1" "-ar" "16000" "-flush_packets" "1" "-y" "out.wav")))
      ;; Files are not cut off
      (let ((whisper--ffmpeg-input-file "in.mp3"))
        (should (equal (whisper--record-command "out.wav")
                       '("ffmpeg" "-loglevel" "error" "-i" "in.mp3" "-ac" "1" "-ar" "16000"
                         "-flush_packets" "1" "-y" "out.wav"))))
      (let ((whisper--ffmpeg-input-device nil))
        (should (string-search "ffmpeg-input-device"
                               (whisper-test--error
                                (lambda () (whisper--record-command "out.wav")))))))))

(ert-deftest whisper-test-needs-ffmpeg ()
  (whisper-test--with-env
    (cl-letf (((symbol-function 'executable-find) #'ignore))
      (should (string-search "Needs FFmpeg" (whisper-test--error
                                             (lambda () (whisper--record-command "out.wav")))))
      (should (string-search "Needs ffplay" (whisper-test--error #'whisper-replay))))))

(ert-deftest whisper-test-media-file ()
  (whisper-test--with-env
    (let ((whisper-server-mode nil)
          (whisper-install-whispercpp nil)
          (file whisper--temp-file))
      (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) file))
                ((symbol-function 'whisper-command) (lambda (_file) '("echo" "hello"))))
        (with-temp-buffer
          (whisper-file)
          (whisper-test--wait)
          (should (equal (buffer-string) "hello"))
          (setq file "/nonexistent.mp3")
          (should (string-search "isn't readable" (whisper-test--error #'whisper-file))))))))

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
    (dolist (case `(("echo oops >&2; exit 1" . "FFmpeg failed to record audio: oops")
                    ;; FFmpeg uses colors
                    ("printf '\\033[1;35m[out] \\033[0mred\\n' >&2; exit 1"
                     . "FFmpeg failed to record audio: [out] red")
                    ("exit 1" . "FFmpeg failed to record audio: no output")
                    ;; Only the end
                    ("printf 'a%.0s' $(seq 600) >&2; printf z >&2; exit 1"
                     . ,(concat "FFmpeg failed to record audio: ..." (make-string 499 ?a) "z"))))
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
          (should (string-search "no recording" (whisper-test--error #'whisper-replay))))))))

(ert-deftest whisper-test-no-output ()
  "Getting no text is not an error, and the message about it stays visible."
  :tags '(:slow)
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

(ert-deftest whisper-test-locate-units ()
  (cl-flet ((locate (text &rest parts)
              (mapcar #'cdr
                      (whisper--locate-units
                       text (mapcar (lambda (part)
                                      (let ((unit (make-hash-table :test 'equal)))
                                        (puthash "text" part unit)
                                        unit))
                                    parts)))))
    (should (equal (locate " One. Two." " One." " " " Two.") '((1 5) (nil nil) (6 10))))
    (should (equal (locate "one One" "One") '((4 7))))
    ;; The same word much later is another one
    (should (equal (locate "A. This is a long sentence. Yes. B." "A." "Yes." "This is" "B.")
                   '((0 2) (nil nil) (3 10) (nil nil))))
    ;; But what comes after a long segment that is not found still is
    (should (equal (locate "A. This is a long sentence. Yes. B." "A." "This was a long sentence."
                           "Yes." "B.")
                   '((0 2) (nil nil) (28 32) (33 35))))))

(ert-deftest whisper-test-sentence-ends-incomplete ()
  ;; There is more text than the server gave times for
  (should (equal (whisper--sentence-ends
                  "One. Two. Three." (whisper-test--segments '((" One." 0 1) (" Two." 2 3))))
                 '((4 1 2)))))

(defun whisper-test--paragraphs (text &rest times)
  "Return TEXT with paragraphs, for segments of one word each with TIMES."
  (let ((text (copy-sequence text)))
    (whisper--find-paragraphs
     text (apply #'whisper-test--segments
                 (cl-mapcar (pcase-lambda (word `(,start ,end)) (list (list word start end)))
                            (split-string text) times))
     10)
    (whisper--break-paragraphs text)))

(ert-deftest whisper-test-paragraphs ()
  (whisper-test--with-env
    (let ((whisper-paragraph-pause 2.5))
      (pcase-dolist (`(,text ,second . ,expected)
                     '(("One. Two." 3.5 . "One.\n\nTwo.") ("One. Two." 3.4 . "One. Two.")
                       ("One?\n Two." 9 . "One?\n\nTwo.")
                       ;; Not the end of a sentence
                       ("One Two." 9 . "One Two.") ("One, Two." 9 . "One, Two.")
                       ("One. two." 9 . "One. two.") ("And. Two." 9 . "And. Two.")
                       ("Och. Två." 9 . "Och. Två.") ("Sand. Two." 9 . "Sand.\n\nTwo.")))
        (should (equal (cons text (whisper-test--paragraphs text '(0 1) (list second 10)))
                       (cons text expected))))
      (should (equal (whisper-test--paragraphs "A. B. C. D." '(0 1) '(4 5) '(5 6) '(9 10))
                     "A.\n\nB. C.\n\nD."))
      ;; Around a marked phrase
      (dolist (case '((((12)) . "A. B.") (((5 . 12)) . "A. B.") (((10.5)) . "A.\n\nB.")))
        (setq whisper--session (make-whisper--session :marks (car case)))
        (should (equal (whisper-test--paragraphs "A. B." '(0 1) '(4 5)) (cdr case))))
      ;; A new line could run a command
      (with-temp-buffer
        (setq whisper--session (make-whisper--session :buffer (current-buffer)))
        (should (equal (whisper-test--paragraphs "A. B." '(0 1) '(4 5)) "A.\n\nB."))
        (dolist (mode '(vterm-mode ghostel-mode eat-mode exwm-mode))
          (setq major-mode mode)
          (should (equal (whisper-test--paragraphs "A. B." '(0 1) '(4 5)) "A. B.")))))
    (should (equal (whisper-test--paragraphs "A. B." '(0 1) '(9 10)) "A. B."))))

(ert-deftest whisper-test-paragraphs-request ()
  (whisper-test--with-env
    (let* ((whisper-paragraph-pause 2.5)
           text
           (request (car (whisper-test--serve
                          "200 OK"
                          "{\"text\":\" One. Two.\",\"segments\":[\
{\"text\":\" One.\",\"start\":0,\"end\":1},{\"text\":\" Two.\",\"start\":4,\"end\":5}]}"
                          (lambda (url)
                            (let ((whisper-openai-api-baseurl url))
                              (setq text (car (whisper-test--transcribe)))))))))
      ;; Also when only set for this recording
      (should (equal (assq 'whisper-paragraph-pause (whisper--special-settings))
                     '(whisper-paragraph-pause . 2.5)))
      (should (whisper-test--field-p "response_format" "verbose_json" request))
      (should (equal text "[ One.\n\nTwo.]"))
      (should-not (text-property-any 0 (length text) 'whisper-paragraph t text)))))

(ert-deftest whisper-test-paragraphs-live ()
  :tags '(:slow)
  ;; The pause can be where the recording is split.  Without a split, or if the
  ;; text cannot be inserted yet, it is kept until the end.
  (pcase-dolist (`(,split ,at-point ,during ,preview)
                 '((5 t "[One.\n\n]" "Two.") (nil t "[]" "One.\n\nTwo.")
                   (5 nil "[]" "One.\n\nTwo.")))
    (whisper-test--with-env
      (let* ((whisper-paragraph-pause 2.5)
             (whisper-live-preview-split split)
             (whisper-insert-text-at-point at-point)
             (whisper-display-transcription-buffer nil)
             (whisper-transcription-buffer-name-function (lambda () " *whisper-test-text*"))
             (both (json-serialize '(:text "One. Two."
                                     :segments [(:text "One." :start 0 :end 1)
                                                (:text "Two." :start 4 :end 5)])))
             (result (car (whisper-test--live
                           (whisper-test--audio '(2 100) '(2 0) '(4 101))
                           (if split (list both "{\"text\":\" Two.\"}") (list both))
                           (lambda ()
                             (let ((deadline (+ (float-time) 10)))
                               (while (not (equal (string-trim-left
                                                   (or (whisper-test--preview) ""))
                                                  preview))
                                 (when (> (float-time) deadline)
                                   (error "Preview is %S" (whisper-test--preview)))
                                 (accept-process-output nil 0.02)))
                             (should (equal (buffer-string) during)))))))
        (unless at-point
          (should (equal result "[]"))
          (with-current-buffer " *whisper-test-text*"
            (setq result (format "[%s]" (buffer-string)))
            (kill-buffer)))
        (should (equal result "[One.\n\nTwo.]"))))))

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
          (should-not (get-buffer-window "*whisper-test*"))
          ;; What was there is replaced
          (save-window-excursion
            (let ((whisper-display-transcription-buffer t))
              (whisper-test--transcribe))
            (should (get-buffer-window "*whisper-test*")))
          (with-current-buffer "*whisper-test*"
            (should (equal (buffer-string) "ABC"))
            (kill-buffer)))))))

(ert-deftest whisper-test-windows ()
  "The cursor also moves in other windows where it is at the text."
  (whisper-test--with-env
    (let ((whisper-server-mode nil)
          (whisper-install-whispercpp nil)
          (whisper-return-cursor 'end))
      (cl-letf (((symbol-function 'whisper-command) (lambda (_file) '("printf" "abc"))))
        (save-window-excursion
          (delete-other-windows)
          (let ((other (split-window)))
            (dolist (case '((2 5) (1 1)))
              (with-temp-buffer
                (insert "[]")
                (set-window-buffer other (current-buffer))
                (set-window-point other (car case))
                (goto-char 2)
                (whisper-run whisper--temp-file)
                (whisper-test--wait)
                (should (equal (list (car case) (window-point other)) case))))))))))

(defvar eat-terminal)

(ert-deftest whisper-test-terminals ()
  "Text is sent to the program in a terminal, and not inserted."
  (let ((eat-terminal 'terminal)
        sent)
    (cl-letf (((symbol-function 'ghostel-send-string) (lambda (text) (push text sent)))
              ((symbol-function 'vterm-send-string) (lambda (text) (push text sent)))
              ((symbol-function 'eat-term-send-string) (lambda (&rest args) (push args sent))))
      (pcase-dolist (`(,mode ,expected) '((ghostel-mode "a") (vterm-mode "a")
                                          (eat-mode (terminal "a"))))
        (with-temp-buffer
          (setq major-mode mode
                sent nil)
          (whisper--insert-text "a")
          (should (equal (list mode sent) (list mode (list expected))))
          (should (equal (buffer-string) ""))
          (unless (eq mode 'eat-mode)
            (setq buffer-read-only t)
            (let ((whisper-insert-text-at-point t))
              (whisper--check-buffer-read-only-p))))))))

(ert-deftest whisper-test-exwm ()
  "Text is pasted in X windows, and not left in the kill ring."
  (let ((kill-ring '("old"))
        (kill-ring-yank-pointer nil)
        (interprogram-cut-function nil)
        sent)
    (cl-letf (((symbol-function 'exwm-input--fake-key)
               (lambda (key) (push (list key (car kill-ring)) sent))))
      (with-temp-buffer
        (setq major-mode 'exwm-mode)
        (whisper--insert-text "a")
        (should (equal sent '((?\C-v "a"))))
        (should (equal kill-ring '("old")))
        (should (equal (buffer-string) ""))))))

(ert-deftest whisper-test-add-prefix ()
  (cl-flet ((add (prefix text)
              (let ((whisper--session (make-whisper--session :prefix prefix)))
                (whisper--add-prefix text))))
    (should (equal (add "T: " " a ") "T: a "))
    (should (equal (add "T: " " \n") " \n"))
    (should (equal (add nil " a") " a"))))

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
      (should (string-search "read-only" (whisper-test--error
                                          (lambda () (whisper-run whisper--temp-file)))))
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
    (should (ok-p "base" "haw"))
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
    (should (equal whisper-language "sv"))
    ;; Only RET, which gives the default
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest args) (nth 6 args))))
      (whisper-select-language))
    (should (equal whisper-language "auto")))
  (let ((table (whisper--complete-languages)))
    (should (equal (all-completions "Swe" table) '("Swedish")))
    ;; In the order of the list, with "auto" first
    (should (eq (completion-metadata-get (completion-metadata "" table nil) 'display-sort-function)
                #'identity))))

;;;; Live preview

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

(ert-deftest whisper-test-live-audio-files ()
  (whisper-test--with-env
    (let ((audio (whisper-test--audio '(0.1 1) '(0.1 2))))
      (whisper--write-audio audio whisper--temp-file)
      ;; 6400 bytes, or 6436 with the header; PCM, 1 channel, 16000 Hz, 32000
      ;; bytes per second, 2 per sample, 16 bits
      (should (equal (with-temp-buffer
                       (set-buffer-multibyte nil)
                       (insert-file-contents-literally whisper--temp-file nil 0 44)
                       (buffer-string))
                     (concat "RIFF\x24\x19\0\0WAVEfmt \x10\0\0\0\1\0\1\0"
                             "\x80\x3e\0\0\0\x7d\0\0\2\0\x10\0data\0\x19\0\0")))
      (should (equal (whisper--read-audio whisper--temp-file 0) audio))
      ;; Only whole samples, if it is still being written
      (write-region "x" nil whisper--temp-file t 'silent)
      (should (equal (whisper--read-audio whisper--temp-file 0) audio))
      (should (equal (whisper--read-audio whisper--temp-file 3200) (substring audio 3200)))
      (should (equal (whisper--read-audio whisper--temp-file 100000) ""))
      (should (= (file-modes whisper--temp-file) #o600))
      (write-region "something else" nil whisper--temp-file nil 'silent)
      (should-not (whisper--read-audio whisper--temp-file 0)))
    (should-not (whisper--read-audio "/nonexistent.wav" 0))
    ;; As FFmpeg writes it
    (when (executable-find "ffmpeg")
      (let* ((whisper-live-preview t)
             (command (cl-letf ((whisper--ffmpeg-input-format "lavfi")
                                (whisper--ffmpeg-input-device "sine")
                                (whisper-recording-timeout 1))
                        (whisper--record-command whisper--temp-file))))
        (should (zerop (apply #'call-process (car command) nil nil nil (cdr command))))
        (should (= (length (whisper--read-audio whisper--temp-file 0)) 32000))))))

(ert-deftest whisper-test-live-quietest ()
  (let ((audio (whisper-test--audio '(1 100) '(0.1 1) '(1 100))))
    (should (< 32000 (whisper--quietest audio 1.2) 35200))
    (should (cl-evenp (whisper--quietest audio 1.2)))
    ;; Not far away
    (should (> (whisper--quietest audio 1.8) 40000)))
  ;; In the middle of what is equal
  (should (= (whisper--quietest (whisper-test--audio '(2 5)) 1) 32320))
  (should (= (whisper--quietest "" 1) 320))
  ;; Samples can be negative, and larger than a byte
  (cl-flet ((audio (loud quiet)
              (cl-flet ((part (seconds sample)
                          (apply #'concat (make-list (round (* seconds 16000)) sample))))
                (concat (part 1 loud) (part 0.1 quiet) (part 1 loud)))))
    (pcase-dolist (`(,loud ,quiet) '(("\0\xf0" "\xff\xff") ("\0\x10" "\xff\0")
                                     ("\xff\xff" "\0\0") ("\0\x80" "\0\x7f")))
      (should (< 32000 (whisper--quietest (audio (string-to-unibyte loud)
                                                 (string-to-unibyte quiet))
                                          1.2)
                 35200)))))

(ert-deftest whisper-test-live-stop ()
  "What is said after the last preview is in the audio that remains."
  (whisper-test--with-env
    (should (equal (whisper--live-stop) whisper--temp-file))
    (let* ((audio (whisper-test--audio '(1 1) '(1 2)))
           (file (concat whisper--temp-file "-live"))
           (process (start-process "whisper-test" nil "sleep" "30"))
           (timer (run-at-time 100 nil #'ignore))
           (whisper--live (make-whisper--live :file file :process process :timer timer)))
      (whisper--write-audio audio whisper--temp-file)
      (unwind-protect
          (progn
            (should (equal (whisper--live-stop) whisper--temp-file))
            (should-not (process-live-p process))
            (should-not (memq timer timer-list))
            (setf (whisper--live-offset whisper--live) 32000)
            (should (equal (whisper--live-stop) file))
            (should (equal (whisper--read-audio file 0) (substring audio 32000))))
        (cancel-timer timer)
        (delete-file file)))))

(ert-deftest whisper-test-live-start ()
  (whisper-test--with-env
    (with-temp-buffer
      (let ((whisper--session (make-whisper--session :buffer (current-buffer)))
            (started 0))
        (cl-letf (((symbol-function 'whisper--ensure-server) (lambda () (cl-incf started)))
                  ((symbol-function 'whisper--live-schedule) #'ignore))
          (pcase-dolist (`(,whisper-live-preview ,whisper-server-mode ,whisper--ffmpeg-input-file
                                                 ,live ,servers)
                         '((t openai nil t 0) (t local nil t 1) (nil openai nil nil 0)
                           (t nil nil nil 0) (t openai "in.mp3" nil 0)))
            (setq started 0)
            (whisper--live-start nil)
            (should (equal (list whisper-server-mode (and whisper--live t) started)
                           (list whisper-server-mode live servers)))
            (whisper--live-end)))))))

(ert-deftest whisper-test-live-find-split ()
  (let ((text " One two. Three t.ex. four. Five six")
        (segments (whisper-test--segments
                   '((" One" 0 1) (" two" 1 2) ("." 2 2.2) (" Three" 3 4) (" t" 4 4.1) ("." 4.1 4.2)
                     ("ex" 4.2 4.3) ("." 4.3 4.4) (" four" 5 6) ("." 6 6.2))
                   '((" Five" 7 8) (" six" 8 9)))))
    (cl-flet ((split (seconds)
                (pcase (whisper--find-split text segments seconds)
                  (`(,position . ,time) (list (substring text 0 position) time)))))
      (should (equal (split 10) '(" One two. Three t.ex. four." 6.6)))
      ;; What was said last can still change
      (should (equal (split 8) '(" One two." 2.6)))
      (should-not (split 4))))
  ;; No sentence has ended
  (should-not (whisper--find-split "One two" (whisper-test--segments '(("One" 1 2) (" two" 2 3))) 10))
  ;; Without spaces, and with segments only
  (let ((segments (whisper-test--segments '(("一二。" 0 3)) '(("三四" 4 6)))))
    (mapc (lambda (segment) (remhash "words" segment)) segments)
    (should (equal (whisper--find-split "一二。三四" segments 10) '(3 . 3.5)))))

(ert-deftest whisper-test-live-join ()
  (pcase-dolist (`(,a ,b ,joined) '(("" "a" "a") ("a." "B" "a. B") ("a." " B" "a. B")
                                    ("一。" "二" "一。二") ("a." "" "a.")))
    (should (equal (whisper--join a b) joined))))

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

(ert-deftest whisper-test-live-preview ()
  :tags '(:slow)
  (whisper-test--with-env
    (pcase-let* ((shown nil)
                 (show (symbol-function 'whisper--live-show))
                 (`(,text ,requests)
                  (cl-letf (((symbol-function 'whisper--live-show)
                             (lambda (live text)
                               (funcall show live text)
                               (push (substring-no-properties
                                      (overlay-get (whisper--live-overlay live) 'after-string))
                                     shown))))
                    (whisper-test--live
                     (whisper-test--audio '(2 1))
                     '("{\"text\":\" One\"}" "{\"error\":\"busy\"}" "{\"text\":\" One\\n two\"}")
                     (lambda ()
                       ;; Errors do not matter
                       (whisper-test--wait-preview "One two")
                       (should (equal (buffer-string) "[]")))))))
      (should (equal (seq-uniq (nreverse shown)) '("One" "One two")))
      (should (equal text "[ One\n two]"))
      (should (>= (length requests) 4))
      (should-not (cl-some (lambda (request) (string-search "verbose_json" request)) requests)))))

(ert-deftest whisper-test-live-show ()
  (with-temp-buffer
    (let ((whisper--session (make-whisper--session))
          (live (make-whisper--live :overlay (make-overlay 1 1))))
      (whisper--live-show live " One\n  two ")
      (let ((shown (overlay-get (whisper--live-overlay live) 'after-string)))
        (should (equal (substring-no-properties shown) "One two"))
        (should (eq (get-text-property 3 'face shown) 'whisper-live-preview))
        ;; The cursor is before it
        (should (get-text-property 0 'cursor shown)))
      ;; Only the end, if it is long
      (whisper--live-show live (concat (make-string 700 ?a) (make-string 599 ?b)))
      (should (equal (substring-no-properties (overlay-get (whisper--live-overlay live) 'after-string))
                     (concat "…a" (make-string 599 ?b)))))))

(ert-deftest whisper-test-live-silence ()
  (let ((live (make-whisper--live)))
    (cl-flet ((silent (&rest parts)
                (and (whisper--silent-p live (apply #'whisper-test--audio parts)) t)))
      ;; Only when asked to
      (should-not (silent '(2 0)))
      (setf (whisper--live-loudness live)
            ;; Speech is the loud parts, of what was last said
            (whisper--speech-loudness
             (whisper-test--audio '(2 120) '(4 5) '(1 100) '(3 120)) 7))
      (should (= (whisper--live-loudness live) 100))
      (should (silent))
      (should (silent '(2 9)))
      ;; A key
      (should (silent '(1 0) '(0.06 100) '(1 0)))
      (should-not (silent '(1 0) '(0.2 30) '(1 0)))
      (should-not (silent '(2 20))))))

(ert-deftest whisper-test-live-scroll ()
  (save-window-excursion
    (with-temp-buffer
      (insert "text")
      (set-window-buffer nil (current-buffer))
      (let* ((height (window-body-height))
             (width (window-body-width))
             (live (make-whisper--live :overlay (make-overlay 1 1)))
             row scrolled)
        ;; Batch mode does not know where text is shown
        (cl-letf (((symbol-function 'posn-at-point)
                   (lambda (&rest _) `(nil nil (0 . 0) 0 nil nil (0 . ,row))))
                  ((symbol-function 'posn-col-row) (lambda (position &rest _) (nth 6 position)))
                  ((symbol-function 'recenter) (lambda (line &rest _) (setq scrolled line))))
          (pcase-dolist (`(,point ,length ,at ,expected)
                         `((1 10 ,(- height 2) nil) (1 10 ,(1- height) ,(- height 3))
                           (1 ,(* 2 width) ,(- height 4) nil)
                           (1 ,(* 2 width) ,(- height 3) ,(- height 5))
                           ;; The cursor is elsewhere
                           (3 10 ,(1- height) nil)))
            (setq row at
                  scrolled nil)
            (set-window-point nil point)
            (whisper--live-scroll live (make-string length ?a))
            (should (equal (list point length at scrolled) (list point length at expected))))
          (setq row (- height 3))
          (set-window-point nil 1)
          (whisper--live-scroll live "a\n\nb")
          (should (equal scrolled (- height 5))))))))

(ert-deftest whisper-test-live-preview-split ()
  :tags '(:slow)
  (whisper-test--with-env
   (let* ((whisper-live-preview-split 5)
          (whisper-segment-timestamps t)
          (audio (whisper-test--audio '(3 100) '(0.2 0) '(3 101)))
          (show (symbol-function 'whisper--live-show))
          (shown nil)
          (result
           (cl-letf (((symbol-function 'whisper--live-show)
                      (lambda (live text) (push text shown) (funcall show live text))))
             (whisper-test--live
              audio
              '("{\"text\":\"One. Two\",\"segments\":[{\"text\":\"One. Two\",\"start\":0,\"end\":6,\"words\":[\
{\"word\":\"One.\",\"start\":1,\"end\":3},{\"word\":\"Two\",\"start\":3.2,\"end\":6}]}]}"
                "{\"text\":\"Two three\",\"segments\":[{\"text\":\"Two three\",\"start\":1,\"end\":2}]}")
              (lambda ()
                (whisper-test--wait-preview " Two three")
                ;; The cursor follows
                (should (equal (buffer-string) "[One.]"))
                (should (= (overlay-start (whisper--live-overlay whisper--live)) 6))
                (should (= (point) 6))))))
          (text (car result)))
     ;; What has been inserted is not in the preview as well
     (should-not (cl-some (lambda (preview) (string-search "One" preview)) shown))
     ;; The first sentence is from before the split, and not sent again
     (should (equal text "[One. Two three]"))
     (should (string-search (substring audio 0 96000) (car (cadr result))))
     (dolist (request (cdr (cadr result)))
       (should (< (length request) 120000))
       (should (string-search (substring audio -96000) request)))
     ;; Times are from the start of the recording
     (should (= (get-text-property 1 'whisper-start text) 0))
     (should (< 3 (get-text-property 1 'whisper-end text) 3.2))
     (should (< 4 (get-text-property 6 'whisper-start text) 4.2)))))

(defun whisper-test--split-response (first second)
  "Return a response with the text FIRST and SECOND, with a pause between them."
  (json-serialize
   `(:text ,(concat first " " second)
     :segments [(:text ,first :start 1 :end 3) (:text ,second :start 3.2 :end 6)])))

(ert-deftest whisper-test-live-preview-split-cursor ()
  :tags '(:slow)
  (whisper-test--with-env
    (let ((whisper-live-preview-split 5)
          (audio (whisper-test--audio '(3 100) '(0.2 0) '(3 101))))
      (pcase-dolist (`(,whisper-return-cursor ,move ,expected)
                     '((start nil 2) (end nil 11) (nil nil 2) (nil t 1)))
        (let* ((hook-runs 0)
               (after nil)
               (whisper-after-transcription-hook
                (list (lambda () (upcase-region (point-min) (point-max)))))
               (whisper-after-insert-hook
                (list (lambda () (cl-incf hook-runs) (setq after (point))))))
          (should (equal (car (whisper-test--live
                               audio
                               (list (whisper-test--split-response "One." "Two")
                                     "{\"text\":\"Two.\"}")
                               (lambda ()
                                 (when move (goto-char 1))
                                 (whisper-test--wait-preview " Two.")
                                 (should (equal (buffer-string) "[ONE.]"))
                                 (should (= (point) (if move 1 6))))))
                         "[ONE. TWO.]"))
          (should (= hook-runs 1))
          (should (equal (list whisper-return-cursor move after)
                         (list whisper-return-cursor move expected))))))))

(ert-deftest whisper-test-live-preview-split-function ()
  "Functions that are not made for it get all of the text at once."
  (whisper-test--with-env
    (let* ((whisper-live-preview-split 5)
           (calls nil)
           (whisper-text-function (lambda (text) (push text calls))))
      (should (equal (car (whisper-test--live
                           (whisper-test--audio '(3 100) '(0.2 0) '(3 101))
                           (list (whisper-test--split-response "One." "Two") "{\"text\":\"Two.\"}")
                           (lambda ()
                             (whisper-test--wait-preview "One. Two.")
                             (should-not calls))))
                     "[]"))
      (should (equal calls '("One. Two."))))))

(ert-deftest whisper-test-live-preview-split-hook-error ()
  "Text is not lost if it cannot be inserted during recording."
  (whisper-test--with-env
    (let* ((whisper-live-preview-split 5)
           (fail t)
           (whisper-after-transcription-hook
            (list (lambda () (when fail (setq fail nil) (error "Oops"))))))
      (should (equal (car (whisper-test--live
                           (whisper-test--audio '(3 100) '(0.2 0) '(3 101))
                           (list (whisper-test--split-response "One." "Two") "{\"text\":\"Two.\"}")
                           (lambda () (whisper-test--wait-preview "One. Two."))))
                     "[One. Two.]")))))

(ert-deftest whisper-test-live-preview-no-times ()
  "Previews go on if the server cannot say when words were said."
  (whisper-test--with-env
    (pcase-let* ((whisper-live-preview-split 1)
                 (`(,text ,requests)
                  (whisper-test--live
                   (whisper-test--audio '(2 1))
                   '("{\"error\":\"no verbose_json\"}" "{\"text\":\"One. Two\"}")
                   (lambda () (whisper-test--wait-preview "One. Two")))))
      (should (equal text "[One. Two]"))
      ;; And do not ask for them again
      (should (whisper-test--field-p "response_format" "verbose_json" (car requests)))
      (dolist (request (cdr requests))
        (should-not (string-search "verbose_json" request))))))

(ert-deftest whisper-test-live-request ()
  ;; Each is whether to translate, seconds of audio and if there are marks, and
  ;; then whether the response can be split, and if that is after any sentence
  (pcase-dolist (`(,translate ,seconds ,marks ,audio-p ,long)
                 '((nil 2 nil nil nil) (nil 4 nil t t) (nil 2 t t nil) (t 4 t nil nil)))
    (whisper-test--with-env
      (let* ((whisper-translate translate)
             (whisper-live-preview-split 3)
             (audio (make-string (* seconds whisper--bytes-per-second) 0))
             (live (make-whisper--live :file whisper--temp-file))
             (whisper--session (make-whisper--session :marks (and marks '((1)))))
             (process (make-pipe-process :name "whisper-test" :noquery t))
             sentinel ended)
        (delete-process process)
        (cl-letf (((symbol-function 'whisper--start-curl)
                   (lambda (&rest args)
                     (setq sentinel (plist-get (cddr args) :sentinel))
                     (kill-buffer (plist-get (cddr args) :buffer))
                     process))
                  ((symbol-function 'whisper--live-request-ended)
                   (lambda (&rest args) (setq ended args))))
          (whisper--live-request live audio 7)
          (funcall sentinel process "finished\n"))
        (should (equal ended (list process live 7 (and audio-p audio) long)))))))

(ert-deftest whisper-test-live-request-ended ()
  (pcase-dolist (`(,current ,recording ,received ,scheduled)
                 '((t t t t) (nil t nil nil) (t nil nil nil)))
    (whisper-test--with-env
      (let* ((live (make-whisper--live))
             (whisper--live (if current live (make-whisper--live)))
             (process (make-pipe-process :name "whisper-test" :noquery t
                                         :buffer (generate-new-buffer " *whisper-test*")))
             (buffer (process-buffer process))
             was-received was-scheduled)
        (cl-letf (((symbol-function 'whisper-recording-p) (lambda () recording))
                  ((symbol-function 'whisper--call-with-session-settings) #'funcall)
                  ((symbol-function 'whisper--live-received)
                   (lambda (&rest _) (setq was-received t) (error "Oops")))
                  ((symbol-function 'whisper--live-schedule)
                   (lambda (&rest _) (setq was-scheduled t))))
          ;; It goes on after errors
          (ignore-errors (whisper--live-request-ended process live (float-time) nil nil)))
        (should-not (buffer-live-p buffer))
        (should (equal (list was-received was-scheduled) (list received scheduled)))))))

(ert-deftest whisper-test-live-received-no-segments ()
  (whisper-test--with-env
    (let (calls shown)
      (setq whisper--session
            (make-whisper--session
             :marks-function (lambda (_text segments _offset split)
                               (push (list segments split) calls)
                               nil)))
      (cl-letf (((symbol-function 'whisper--live-show) (lambda (_live text) (setq shown text))))
        (dolist (response '("{\"text\":\"One.\"}" "{\"text\":\"One.\",\"segments\":null}"))
          (setq calls nil shown nil)
          (let ((whisper-paragraph-pause 2))
            (whisper--live-received (make-whisper--live) (json-parse-string response) nil nil))
          (should (equal calls '(([] preview))))
          (should (equal shown "One.")))))))

(ert-deftest whisper-test-live-preview-old-recording ()
  "The previous recording, in the same file, is not shown."
  :tags '(:slow)
  (whisper-test--with-env
    (let ((old (whisper-test--audio '(2 7)))
          (new (whisper-test--audio '(2 9)))
          (source (make-temp-file "whisper-test-source"))
          (whisper-live-preview t)
          (whisper-live-preview-interval 0))
      (unwind-protect
          (cl-letf (((symbol-function 'whisper--record-command)
                     (lambda (file)
                       (list "sh" "-c" (concat "trap 'exit 255' INT; sleep 0.3; "
                                               "cp \"$0\" \"$1.new\"; mv \"$1.new\" \"$1\"; "
                                               "while :; do sleep 0.02; done")
                             source file))))
            (whisper--write-audio old whisper--temp-file)
            (whisper--write-audio new source)
            (let ((requests
                   (whisper-test--serve
                    "200 OK" "{\"text\":\"New\"}"
                    (lambda (url)
                      (let ((whisper-openai-api-baseurl url))
                        (with-temp-buffer
                          (whisper-run)
                          (whisper-test--wait-preview "New")
                          (whisper-run)
                          (whisper-test--wait)))))))
              (should (>= (length requests) 2))
              (dolist (request requests)
                (should (string-search new request)))))
        (delete-file source)))))

(ert-deftest whisper-test-live-preview-record-error ()
  (whisper-test--with-env
    (let ((whisper-live-preview t))
      (cl-letf (((symbol-function 'whisper--record-command)
                 (lambda (_file) '("sh" "-c" "sleep 0.1; exit 1"))))
        (with-temp-buffer
          (whisper-test--error (lambda () (whisper-run) (whisper-test--wait)))
          (should-not whisper--live)
          (should-not (overlays-in (point-min) (point-max))))))))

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

(defun whisper-test--wait-voice ()
  "Wait for transcribing and what is done directly after it."
  (whisper-test--wait)
  (sit-for 0.02)
  (accept-process-output nil 0.02))

(ert-deftest whisper-test-voice-run ()
  :tags '(:slow)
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
  :tags '(:slow)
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
    (insert "[]")
    (goto-char 1)
    (whisper-test--wait-voice)
    (should-not whisper-test--ran)
    (should (equal (buffer-string) "One. Two.[]"))))

(ert-deftest whisper-test-voice-messages ()
  (whisper-test--with-voice ""
    (let ((phrases '(("do it" . whisper-test--command) ("at sign" . "@")))
          (other (generate-new-buffer "whisper-test"))
          messages)
      (unwind-protect
          (cl-letf (((symbol-function 'message)
                     (lambda (format &rest args)
                       (when format (push (apply #'format format args) messages)))))
            (cl-flet ((said (text buffer)
                        (setq messages nil)
                        (whisper-voice--run-phrase text phrases buffer)
                        messages))
              (should (equal (said " something else\n" (current-buffer))
                             '("No voice command for \"something else\"")))
              (should (equal (said "do it" other)
                             '("Did not run whisper-test--command, as you have switched buffer")))
              (should (equal (said "at sign" other)
                             '("Did not insert \"@\", as you have switched buffer")))
              (should (equal (said "do it" (current-buffer))
                             '("Voice command: whisper-test--command")))
              (said "at sign" (current-buffer))
              (should (equal (buffer-string) "@"))
              (setq messages nil)
              (whisper-voice--perform '("a " whisper-test--command "b")
                                      (with-current-buffer other (point-marker)))
              (should (equal messages
                             '("Did not run whisper-test--command, as you have switched buffer")))))
        (kill-buffer other)))))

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

(ert-deftest whisper-test-voice-live-preview ()
  :tags '(:slow)
  (whisper-test--with-voice ""
    (pcase-dolist (`(,first ,preview ,during ,runs)
                   ;; What is there during recording, and what has been run
                   '(("One. Computer, do it." " Two." "[One. ]" ("[One. "))
                     ("One. Computer, new line." " Two." "[One.\n]" nil)
                     ;; Not split between the trigger and the phrase
                     ("One. Computer." "One. [whisper-test--command] Two." "[]" nil)))
      (let* ((whisper-server-mode 'openai)
             (whisper-live-preview-split 5)
             (whisper-return-cursor 'end)
             (whisper-text-function #'whisper-voice-dictated)
             (whisper-test--ran nil)
             (held (equal during "[]")))
        (should
         (equal
          (car (whisper-test--live
                (whisper-test--audio '(3 100) '(0.2 0) '(3 101))
                (list (whisper-test--split-response first (if held "Do it. Two." "Two."))
                      (if held
                          "{\"text\":\"One. Computer. Do it. Two.\"}"
                        "{\"text\":\" Two.\"}"))
                (lambda ()
                  (set-window-buffer nil (current-buffer))
                  (let ((deadline (+ (float-time) 10)))
                    (while (and (not (and (equal (string-trim (or (whisper-test--preview) ""))
                                                 (string-trim preview))
                                          (equal (list (buffer-string) whisper-test--ran)
                                                 (list during runs))))
                                (or (< (float-time) deadline) (error "Timed out")))
                      (accept-process-output nil 0.02)))
                  (sit-for 0.05)
                  (should (equal (list (buffer-string) whisper-test--ran) (list during runs))))))
          (if held "[One. Two.]" (concat (substring during 0 -1) "Two.]"))))
        (should (equal whisper-test--ran (if held '("[One. ") runs)))))))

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

(defvar org-blank-before-new-entry)
(defvar org-footnote-section)
(declare-function org-element-context "org-element" (&optional element))

(define-derived-mode whisper-test-parent-mode text-mode "Parent")
(define-derived-mode whisper-test-child-mode whisper-test-parent-mode "Child")

(ert-deftest whisper-test-voice-mode-commands ()
  (whisper-test--with-voice ""
    (let ((whisper-voice-mode-commands
           '((whisper-test-parent-mode ("en" ("new line" . "P") ("only parent" . "Q"))
                                       ("sv" ("ny rad" . "S")))
             (whisper-test-child-mode ("en" ("new line" . "C"))))))
      (pcase-dolist (`(,mode ,line ,parent)
                     '((whisper-test-parent-mode "P" "Q") (whisper-test-child-mode "C" "Q")
                       (text-mode "\n" nil)))
        (funcall mode)
        (setq whisper--session (make-whisper--session :buffer (current-buffer)))
        (dolist (from-elsewhere '(t nil))
          (with-temp-buffer
            ;; Without a recording, it is the current buffer that counts
            (unless from-elsewhere
              (funcall mode)
              (setq whisper--session nil))
            (let ((phrases (whisper-voice--phrases)))
              (should (equal (list mode (cdr (assoc "new line" phrases))
                                   (cdr (assoc "only parent" phrases)))
                             (list mode line parent)))
              ;; The others still work, and not those for another language
              (should (eq (cdr (assoc "do it" phrases)) #'whisper-test--command))
              (should-not (assoc "ny rad" phrases)))))))))

(ert-deftest whisper-test-voice-new-section ()
  (require 'org)
  (dolist (marked '(t nil))
    (pcase-dolist (`(,mode ,language ,expected)
                   '((org-mode "en" "* A\nOne.\n* Two.") (org-mode "sv" "* A\nOne.\n* Two.")
                     (markdown-mode "en" "* A\nOne.\n\n## Two.")
                     (text-mode "en" "* A\nOne. New section. Two.")))
      (whisper-test--with-voice ""
        (let* ((whisper-voice-mode-commands
                (default-toplevel-value 'whisper-voice-mode-commands))
               (whisper-language language)
               (phrase (if (equal language "sv") "Nytt avsnitt." "New section."))
               (text (concat "One. " phrase " Two."))
               (org-blank-before-new-entry '((heading . nil))))
          (insert "* A\n")
          (if (eq mode 'org-mode) (org-mode) (setq major-mode mode))
          (setq whisper--session (make-whisper--session :buffer (current-buffer)))
          (set-marker (whisper--session-marker whisper--session) (point))
          (set-marker (whisper--session-end-marker whisper--session) (point))
          (if marked
              (let ((segments (whisper-test--segments '(("One." 0 1)) (list (list phrase 2 3))
                                                      '(("Two." 4 5)))))
                (setf (whisper--session-marks whisper--session) '((1.5)))
                ;; As when it comes from the server
                (with-temp-buffer (whisper-voice--find-marked text segments 0))
                (whisper-voice--dictated-marks text))
            (whisper-voice-dictated
             (if (eq mode 'text-mode) text
               (string-replace phrase (concat (if (equal language "sv") "Dator, " "Computer, ")
                                              phrase)
                               text))))
          (sit-for 0.02)
          (should (equal (list mode language marked
                               (replace-regexp-in-string " +$" "" (buffer-string)))
                         (list mode language marked expected))))))))

(ert-deftest whisper-test-voice-sections-and-items ()
  (require 'org)
  (pcase-dolist
      (`(,mode ,language ,expected)
       '((org-mode "en" "* A\n** B\nOne\n- two\n- three\n** Four\n*** Five\n*** Six\n** Seven")
         (org-mode "sv" "* A\n** B\nOne\n- two\n- three\n** Four\n*** Five\n*** Six\n** Seven")
         (markdown-mode "en" "* A\n** B\nOne\n- two\n- three\n\n## Four\n\n### Five\n\n### Six\n\n## Seven")
         (markdown-ts-mode "sv" "* A\n** B\nOne\n- two\n- three\n\n## Four\n\n### Five\n\n### Six\n\n## Seven")))
    (whisper-test--with-voice ""
      (let* ((whisper-voice-mode-commands (default-toplevel-value 'whisper-voice-mode-commands))
             (whisper-language language)
             (org-blank-before-new-entry '((heading . nil)))
             (text "One computer, new item. two computer, new item, three Computer. New section. \
Four computer new subsection Five computer new subsection Six computer new section Seven"))
        (when (equal language "sv")
          (pcase-dolist (`(,from . ,to) '(("computer" . "dator") ("new item" . "ny punkt")
                                          ("new section" . "nytt avsnitt")
                                          ("new subsection" . "nytt underavsnitt")))
            (setq text (replace-regexp-in-string from to text))))
        (insert "* A\n** B\n")
        (if (eq mode 'org-mode) (org-mode) (setq major-mode mode))
        (setq whisper--session (make-whisper--session :buffer (current-buffer)))
        (set-marker (whisper--session-marker whisper--session) (point))
        (set-marker (whisper--session-end-marker whisper--session) (point))
        (whisper-voice-dictated text)
        ;; As when transcribing is done, which is before commands run
        (whisper--cleanup-transcription)
        (sit-for 0.02)
        (should (equal (list mode (replace-regexp-in-string " +$" "" (buffer-string)))
                       (list mode expected)))
        ;; Some are similar, but none is taken for another
        (let ((phrases (whisper-voice--phrases)))
          (dolist (phrase phrases)
            (should (equal (whisper-voice--closest (car phrase) phrases) phrase))))))))

;; On their own, without anything dictated
(ert-deftest whisper-test-voice-org-sections ()
  (require 'org)
  (let ((org-blank-before-new-entry '((heading . nil))))
    (pcase-dolist (`(,before ,command ,expected)
                   '(("" whisper-voice-org-section "* ") ("" whisper-voice-org-subsection "** ")
                     ("* A\n*** B" whisper-voice-org-section "* A\n*** B\n*** ")
                     ("* A\n*** B" whisper-voice-org-subsection "* A\n*** B\n**** ")))
      (with-temp-buffer
        (org-mode)
        (insert before)
        (call-interactively command)
        (should (equal (list before (buffer-string)) (list before expected)))
        (should (eobp))))))

(ert-deftest whisper-test-voice-default-commands ()
  (require 'org)
  (pcase-dolist (`(,_ . ,phrases)
                 (append (default-value 'whisper-voice-commands)
                         (apply #'append
                                (mapcar #'cdr (default-value 'whisper-voice-mode-commands)))))
    (pcase-dolist (`(,_ . ,action) phrases)
      (pcase action
        (`(:text ,function) (should (functionp function)))
        (_ (should (or (stringp action) (commandp action))))))))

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

(ert-deftest whisper-test-voice-text ()
  (pcase-dolist (`(,said ,inserted . ,texts)
                 '(("One. Computer, note: a nice thing. Two." "One. <>Two." "a nice thing.")
                   ("One. Computer note. A 3.5 nice\n thing" "One. <>" "A 3.5 nice thing")
                   ("Computer, note a e.g. b! Two." "<>Two." "a e.g. b!")
                   ("Computer, note: \"A b.\" Two." "<>Two." "\"A b.\"")
                   ;; Up to the next phrase
                   ("Computer note a computer new line computer note b. C" "<>\n<>C" "a" "b.")
                   ;; Nothing said
                   ("One. Computer, note." "One. ")
                   ("Computer, notes. A" "Computer, notes. A")))
    (whisper-test--with-texts
      (whisper-voice-dictated said)
      (sit-for 0.02)
      (should (equal (list said (buffer-string) (reverse whisper-test--texts))
                     (list said inserted texts)))))
  (whisper-test--with-texts
    ;; The text can still come, so not to be split there
    (should-not (whisper-voice--splittable-p "One. Computer, note."))
    (should (whisper-voice--splittable-p "One. Computer, note. A b."))
    (should (equal (whisper-voice--preview "One. Computer, note: a b. C")
                   "One. [note: a b.] C"))))

(ert-deftest whisper-test-voice-text-kept ()
  ;; What was said is not lost, whatever goes wrong
  (let ((said "One. Computer, note: a b. Two."))
    (whisper-test--with-texts
      (let ((whisper-voice-confirm-commands '(whisper-test--take)))
        (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
          (whisper-voice-dictated said)
          (sit-for 0.02)))
      (should (equal (buffer-string) "One. Computer, note: a b. Two.")))
    (whisper-test--with-texts
      (whisper-voice-dictated said)
      (set-window-buffer nil (get-buffer-create "*scratch*"))
      (sit-for 0.02)
      (should (equal (buffer-string) "One. Computer, note: a b. Two."))
      (should-not whisper-test--texts))
    (whisper-test--with-texts
      (let ((whisper--rescue-buffer-name " *whisper-test-rescued*"))
        (cl-letf (((symbol-function 'whisper-test--take) (lambda (_) (error "Oops"))))
          (whisper-voice-dictated said)
          (sit-for 0.02))
        (should (equal (buffer-string) "One. Two."))
        (with-current-buffer whisper--rescue-buffer-name
          (should (equal (string-trim (buffer-string)) "Computer, note: a b."))
          (kill-buffer))))))

(ert-deftest whisper-test-voice-text-alone ()
  (whisper-test--with-texts
    (cl-flet ((run (text &optional buffer)
                (setq whisper-test--texts nil)
                (whisper-voice--run-phrase text (whisper-voice--phrases)
                                           (or buffer (current-buffer)))
                whisper-test--texts))
      (should (equal (run " Note: a b. C d.\n") '("a b. C d.")))
      (should-not (run "Note."))
      (let ((other (generate-new-buffer "whisper-test"))
            (whisper--rescue-buffer-name " *whisper-test-rescued*"))
        (should-not (run "Note: a b." other))
        (kill-buffer other)
        (with-current-buffer whisper--rescue-buffer-name
          (should (equal (string-trim (buffer-string)) "Note: a b."))
          (kill-buffer)))
      (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
        (should-not (run "Notes: a b."))))))

(ert-deftest whisper-test-voice-text-marked ()
  (whisper-test--with-texts
    (let ((text "One. Note, a b. C d e. F g.")
          (segments (whisper-test--segments
                     '(("One." 0 1)) '((" Note," 2 3) (" a" 3 4) (" b." 4 5))
                     '((" C" 6 7) (" d" 7 8) (" e." 8 9)) '((" F" 10 11) (" g." 11 12)))))
      (cl-flet ((try (mark &optional split)
                  (setq whisper--session (make-whisper--session :marks (list mark)))
                  (let* ((text (copy-sequence text))
                         (found (whisper-voice--find-marked text segments 0 split)))
                    (and found
                         (mapcar (lambda (piece)
                                   (if (whisper-voice--spoken-p piece)
                                       (list (whisper-voice--spoken-text piece)
                                             (whisper-voice--spoken-heard piece))
                                     piece))
                                 (let ((whisper-voice-triggers nil))
                                   (whisper-voice--split text)))))))
        ;; The rest of the sentence, or all that is marked
        (should (equal (try '(1.5)) '("One. " ("a b." "Note, a b.") "C d e. F g.")))
        (should (equal (try '(1.5 . 9.5)) '("One. " ("a b. C d e." "Note, a b. C d e.") "F g.")))
        ;; Times that are a little wrong
        (dolist (end '(9.5 10.7))
          (should (equal (car (nth 1 (try (cons 1.5 end)))) "a b. C d e.")))
        (should (equal (try '(1.5 . 3.9)) '("One. " ("a" "Note, a") "b. C d e. F g.")))
        (should (equal (try '(1.5 . 2.9)) '("One. " ("" "Note,") "a b. C d e. F g.")))
        ;; Not split in the text
        (should-not (try '(1.5 . 9.5) '(15 . 5.5)))
        (should (try '(1.5 . 9.5) '(22 . 9.5)))
        ;; Something else was said first
        (should (equal (try '(-1 . 9.5)) '("One. " ("a b. C d e." "Note, a b. C d e.") "F g.")))
        (setq text "One. Two a b. Note d e. F g.")
        (setq segments (whisper-test--segments
                        '(("One." 0 1)) '((" Two" 2 3) (" a" 3 4) (" b." 4 5))
                        '((" Note" 6 7) (" d" 7 8) (" e." 8 9)) '((" F" 10 11) (" g." 11 12))))
        (should (equal (try '(1.5 . 9.5)) (list text))))
      ;; Close to the phrase
      (let* ((text (copy-sequence "One. Nota a b."))
             (piece (progn
                      (setq whisper--session (make-whisper--session :marks (list (cons 1.5 6))))
                      (whisper-voice--find-marked
                       text (whisper-test--segments '(("One." 0 1))
                                                    '((" Nota" 2 3) (" a" 3 4) (" b." 4 5)))
                       0)
                      (cadr (whisper-voice--split text)))))
        (should (equal (whisper-voice--spoken-heard piece) "Nota a b."))
        (dolist (answer '(t nil))
          (erase-buffer)
          (setq whisper-test--texts nil)
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) answer)))
            (whisper-voice--perform (list "One. " piece "C") (point-marker)))
          (should (equal (list (buffer-string) whisper-test--texts)
                         (if answer '("One. <>C" ("a b.")) '("One. Nota a b. C" nil)))))))))

(ert-deftest whisper-test-voice-text-time ()
  ;; There is more time to mark the end when the phrase has been recognized
  (whisper-test--with-texts
    (let* ((seconds 20)
           (mark (list 1.5))
           (segments (whisper-test--segments '(("Note" 2 3) (" a." 3 4)))))
      (setf (whisper--session-marks whisper--session) (list mark))
      (cl-letf (((symbol-function 'whisper--recorded-seconds) (lambda () seconds))
                ((symbol-function 'whisper-recording-p) #'always))
        (should-not (whisper-voice--open-mark))
        (whisper-voice--find-marked (copy-sequence "Do it.") (whisper-test--segments '(("Do" 2 3) (" it." 3 4)))
                                    0 'preview)
        (should-not (whisper-voice--open-mark))
        (whisper-voice--find-marked (copy-sequence "Note a.") segments 0 'preview)
        (should (eq (whisper-voice--open-mark) mark))
        (setq seconds 32)
        (should-not (whisper-voice--open-mark))))))

(ert-deftest whisper-test-voice-live-text ()
  ;; Run at once, if it is one of the commands for that
  (whisper-test--with-texts
    (dolist (whisper-voice-live-commands '((whisper-test--take) nil))
      (setf (whisper--session-marks whisper--session) (list (cons 1.5 6)))
      (should (equal (whisper-voice--find-marked
                      (copy-sequence "Note a b. C")
                      (whisper-test--segments '(("Note" 2 3) (" a" 3 4) (" b." 4 5)) '((" C" 7 8)))
                      0 'preview)
                     (and whisper-voice-live-commands '(9 . 6)))))
    ;; But not if it is only close to one
    (let ((whisper-voice-live-commands '(whisper-test--take whisper-test--command)))
      (setf (whisper--session-marks whisper--session) (list (cons 1.5 6)))
      (dolist (word '("Nota" "Do in"))
        (should-not (whisper-voice--find-marked
                     (concat word " b. C")
                     (whisper-test--segments `((,word 2 3) (" b." 4 5)) '((" C" 7 8)))
                     0 'preview))))))

(ert-deftest whisper-test-voice-next-part ()
  ;; No extra space first on a line, or after one, in what is said next
  (pcase-dolist (`(,end . ,expected) '(("\n" . "One.\nTwo") (" " . "One. Two") ("!" . "One.! Two")))
    (whisper-test--with-texts
      (insert "One.")
      (set-marker (whisper--session-end-marker whisper--session) (point))
      (setf (whisper--session-inserted whisper--session) "One.")
      (cl-letf (((symbol-function 'whisper-recording-p) #'always)
                ((symbol-function 'whisper-test--take) (lambda (_) (insert end))))
        (whisper-voice-dictated "Computer, note a.")
        (sit-for 0.02)
        (should (equal (buffer-string) (concat "One." end)))
        (should (equal (concat (buffer-string) (whisper--separate "Two")) expected))))))

(defun whisper-test--after-call (mode before function &rest texts)
  "Return the buffer after calling FUNCTION with each of TEXTS in MODE.
BEFORE is there first.  \"|\" in it, and in the value, is where point is."
  (with-temp-buffer
    (when (eq mode 'org-mode) (org-mode))
    (insert before)
    (when (search-backward "|" nil t) (delete-char 1))
    (dolist (text texts) (funcall function text))
    (insert "|")
    (buffer-string)))

(ert-deftest whisper-test-voice-org-text ()
  (require 'org)
  (should (equal (whisper-test--after-call
                  'org-mode "* A\nOne. |" #'whisper-voice-org-footnote "a b." "c")
                 "* A\nOne.[fn:1][fn:2] |\n\n* Footnotes\n[fn:2] c\n\n[fn:1] a b.\n"))
  (let ((org-footnote-section nil))
    (should (equal (whisper-test--after-call
                    'org-mode "* A\nOne.| Two.\n* B\n" #'whisper-voice-org-footnote "a")
                   "* A\nOne.[fn:1] | Two.\n\n[fn:1] a\n* B\n")))
  ;; Nothing is changed then
  (with-temp-buffer
    (org-mode)
    (insert "* A\n")
    (should-error (whisper-voice-org-footnote "a") :type 'user-error)
    (should (equal (buffer-string) "* A\n")))
  (should (equal (whisper-test--after-call 'org-mode "One. |" #'whisper-voice-org-quote "a b." "c")
                 "One.\n#+begin_quote\na b.\n#+end_quote\n#+begin_quote\nc\n#+end_quote\n|"))
  (should (equal (whisper-test--after-call 'org-mode "|" #'whisper-voice-org-comment "* a")
                 "#+begin_comment\n,* a\n#+end_comment\n|")))

(ert-deftest whisper-test-voice-org-emphasis ()
  (require 'org)
  (pcase-dolist (`(,phrase ,swedish ,marker ,type)
                 '(("bold" "fetstil" "*" bold) ("italic" "kursiv" "/" italic)
                   ("underline" "understruken" "_" underline)
                   ("underlined" "understruken" "_" underline)
                   ("verbatim" "ordagrant" "=" verbatim) ("inline code" "kod" "~" code)))
    (dolist (whisper-language '("en" "sv"))
      (whisper-test--with-voice ""
        (let ((whisper-voice-mode-commands (default-toplevel-value 'whisper-voice-mode-commands)))
          (org-mode)
          (setq whisper--session (make-whisper--session :buffer (current-buffer)))
          (set-marker (whisper--session-end-marker whisper--session) (point))
          (whisper-voice-dictated
           (if (equal whisper-language "sv") (format "A b. Dator, %s: c d. E f." swedish)
             (format "A b. Computer, %s: c d. E f." phrase)))
          (sit-for 0.02)
          (should (equal (buffer-string) (format "A b. %sc d%s. E f." marker marker)))
          ;; Org sees it the same way
          (goto-char 7)
          (should (eq (car (org-element-context)) type))))))
  (dolist (case '(("a" . "*a* ") ("a b?!" . "*a b*?! ") ("..." . "... ") ("3.5" . "*3.5* ")))
    (with-temp-buffer
      (whisper-voice-org-bold (car case))
      (should (equal (buffer-string) (cdr case)))))
  ;; This is not a command
  (whisper-test--with-voice ""
    (let ((whisper-voice-mode-commands (default-toplevel-value 'whisper-voice-mode-commands)))
      (org-mode)
      (should (equal (whisper-voice--split "The computer code is good.")
                     '("The computer code is good."))))))

(ert-deftest whisper-test-voice-markdown-emphasis ()
  (pcase-dolist (`(,phrase ,swedish ,marker)
                 '(("bold" "fetstil" "**") ("italic" "kursiv" "*") ("inline code" "kod" "`")))
    (dolist (mode '(markdown-mode markdown-ts-mode))
      (dolist (whisper-language '("en" "sv"))
        (whisper-test--with-voice ""
          (let ((whisper-voice-mode-commands (default-toplevel-value 'whisper-voice-mode-commands)))
            (setq major-mode mode)
            (setq whisper--session (make-whisper--session :buffer (current-buffer)))
            (set-marker (whisper--session-end-marker whisper--session) (point))
            (whisper-voice-dictated
             (if (equal whisper-language "sv") (format "A b. Dator, %s: c d. E f." swedish)
               (format "A b. Computer, %s: c d. E f." phrase)))
            (sit-for 0.02)
            (should (equal (buffer-string) (format "A b. %sc d%s. E f." marker marker)))))))))

(ert-deftest whisper-test-voice-markdown-separate ()
  ;; As docs/voice-commands.org says to add phrases
  (dolist (mode '(markdown-mode markdown-ts-mode))
    (let ((whisper-voice-mode-commands
           (eval (car (get 'whisper-voice-mode-commands 'standard-value)) t)))
      (push '("x" . "y")
            (alist-get "en" (alist-get mode whisper-voice-mode-commands) nil nil #'equal))
      (should-not (assoc "x" (cdr (assoc "en" whisper-voice--markdown-commands))))
      (dolist (other '(markdown-mode markdown-ts-mode))
        (should (eq (and (assoc "x" (cdr (assoc "en" (alist-get other whisper-voice-mode-commands))))
                         t)
                    (eq other mode)))))))

(ert-deftest whisper-test-voice-markdown-footnote ()
  (should (equal (whisper-test--after-call
                  nil "One. |" #'whisper-voice-markdown-footnote "a b." "c")
                 "One.[^1][^2] |\n\n[^1]: a b.\n[^2]: c\n"))
  (should (equal (whisper-test--after-call
                  nil "A[^7][^2]. |\nB\n\n[^7]: x\n" #'whisper-voice-markdown-footnote "a")
                 "A[^7][^2].[^8] |\nB\n\n[^7]: x\n[^8]: a\n"))
  (should (equal (whisper-test--after-call nil "A |\n\n" #'whisper-voice-markdown-footnote "a")
                 "A[^1] |\n\n[^1]: a\n"))
  (should-error (whisper-test--after-call nil "|" #'whisper-voice-markdown-footnote "a")
                :type 'user-error))

(defun whisper-test--marked (text segments marks &optional split)
  "Return the pieces of TEXT with MARKS in it, or nil if it must not be split.
SEGMENTS are as for `whisper-test--segments', and SPLIT is where to split."
  (setq whisper--session (make-whisper--session :marks (reverse marks)))
  (let ((text (copy-sequence text)))
    (when (whisper-voice--find-marked text (apply #'whisper-test--segments segments) 10 split)
      (mapcar (lambda (piece)
                (if (whisper-voice--spoken-p piece)
                    (list (whisper-voice--spoken-heard piece)
                          (whisper-voice--spoken-phrase piece))
                  piece))
              (whisper-voice--split text)))))

(ert-deftest whisper-test-voice-find-marked ()
  (whisper-test--with-voice ""
    (let ((text "I do it. Do it. Do that now.")
          (segments '((("I" 0 0.2) (" do" 0.2 0.4) (" it." 0.4 0.8))
                      ((" Do" 1.5 1.7) (" it." 1.7 2.0))
                      ((" Do" 3.0 3.2) (" that" 3.2 3.5) (" now." 3.5 4.0)))))
      (pcase-dolist
          (`(,marks . ,pieces)
           '((((11.2)) "I do it. " whisper-test--command "Do that now.")
             (((11.2 . 12.5)) "I do it. " whisper-test--command "Do that now.")
             ;; Too early times, which still overlap
             (((11.6 . 12.5)) "I do it. " whisper-test--command "Do that now.")
             ;; Not the first thing after the mark
             (((12.5)) "I do it. Do it. Do that now.")
             (((9.9)) "I do it. Do it. Do that now.")
             (((20)) "I do it. Do it. Do that now.")
             ;; Said after the end
             (((11.0 . 11.3)) "I do it. Do it. Do that now.")
             ;; Each mark is for a phrase of its own
             (((11.2) (11.3)) "I do it. " whisper-test--command "Do that now.")
             (((10.15) (11.2)) "I " whisper-test--command whisper-test--command "Do that now.")))
        (should (equal (cons marks (whisper-test--marked text segments marks))
                       (cons marks pieces)))
        (should-not (whisper--session-marks whisper--session))))
    (should (equal (whisper-test--marked
                    "Do it do it" '((("Do" 1 1.2) (" it" 1.2 1.5) (" do" 1.6 1.8) (" it" 1.8 2)))
                    '((10.9) (11.25)))
                   '(whisper-test--command whisper-test--command)))
    ;; Only asks when the end is marked
    (let ((segments '((("One." 0 1)) ((" Do" 2 2.2) (" at." 2.2 2.5)) ((" Two." 4 5)))))
      (should (equal (whisper-test--marked "One. Do at. Two." segments '((11.5 . 13)))
                     '("One. " ("Do at." "do it") "Two.")))
      (should (equal (whisper-test--marked "One. Do at. Two." segments '((11.5)))
                     '("One. Do at. Two."))))
    ;; Not when it is only a part of what was said
    (should (equal (whisper-test--marked
                    "a b c do it" '((("a" 0 1) (" b" 1 2) (" c" 2 3) (" do" 3 4) (" it" 4 5)))
                    '((9.9 . 15.1)))
                   '("a b c do it")))
    ;; The longest phrase, and parts of words
    (should (equal (whisper-test--marked
                    "One do it now" '((("One" 0 1) (" d" 2 2.1) ("o" 2.1 2.2) (" it" 2.2 2.4)
                                       (" now" 2.4 3)))
                    '((11.5)))
                   '("One NOW")))
    ;; Text that replaces space, and times only for segments
    (let* ((segment (aref (whisper-test--segments '(("One. New line. Two." 0 6))) 0))
           (text (copy-sequence "One. New line. Two.")))
      (remhash "words" segment)
      (setq whisper--session (make-whisper--session :marks (list (cons 1.3 nil))))
      (should (whisper-voice--find-marked text (vector segment) 0))
      (should (equal (whisper-voice--split text) '("One.\nTwo.")))
      ;; As when a hook cleans up space
      (should (equal (whisper-voice--split
                      (concat (substring text 0 8) " " (substring text 9)))
                     '("One.\nTwo."))))
    ;; Together with a trigger word
    (should (equal (whisper-test--marked
                    "Computer, do it. Do it. A"
                    '((("Computer," 0 1) (" do" 1 1.5) (" it." 1.5 2) (" Do" 3 3.5) (" it." 3.5 4)
                       (" A" 5 6)))
                    '((10.9) (12.5)))
                   '(whisper-test--command whisper-test--command "A")))
    (let (message)
      (cl-letf (((symbol-function 'message)
                 (lambda (&rest args) (setq message (apply #'format args)))))
        (should (equal (whisper-test--marked "Do it." nil '((10))) '("Do it.")))
        (should (string-search "did not say when" message))))))

(ert-deftest whisper-test-voice-marked-split ()
  (whisper-test--with-voice ""
    (let ((text "One. Do it. Two. Three.")
          (segments '((("One." 0 1)) ((" Do" 2 2.5) (" it." 2.5 3)) ((" Two." 4 5))
                      ((" Three." 6 7)))))
      (cl-flet ((try (marks split)
                  (list (and (whisper-test--marked text segments marks split) t)
                        (whisper--session-marks whisper--session))))
        ;; After the phrase, before it, and in it
        (should (equal (try '((11.5 . 13.2)) '(11 . 3.5)) '(t nil)))
        (should (equal (try '((11.2)) '(4 . 1.5)) '(t ((11.2)))))
        (should (equal (try '((11.5)) '(7 . 2.5)) '(nil ((11.5)))))
        ;; Shown in the preview, although it is for later
        (let ((text (copy-sequence text)))
          (setq whisper--session (make-whisper--session :marks (list (list 11.2))))
          (whisper-voice--find-marked text (apply #'whisper-test--segments segments) 10 '(4 . 1.5))
          (should (equal (whisper-voice--preview-marks (substring text 4))
                         " [whisper-test--command] Two. Three.")))
        ;; No phrase, but there could still be one
        (should (equal (try '((13.5)) '(11 . 3.7)) '(t ((13.5)))))
        (should (equal (try '((15.5)) '(16 . 5.5)) '(t ((15.5)))))
        (should (equal (try '((13.5)) '(16 . 5.5)) '(t nil)))
        ;; The end may still be marked
        (cl-letf (((symbol-function 'whisper-voice--open-mark) #'always))
          (should (equal (try '((11.5)) '(11 . 3.5)) '(nil ((11.5))))))))))

(ert-deftest whisper-test-voice-unsure ()
  (dolist (answer '(t nil quit))
    (whisper-test--with-voice ""
      (let ((unsure (make-whisper-voice--spoken :heard "Nu line." :phrase "new line" :action "\n" :unsure t))
            question)
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (prompt)
                     (setq question prompt)
                     (if (eq answer 'quit) (signal 'quit nil) answer))))
          (whisper-voice--perform (list "One. " unsure "Two.") (point-marker)))
        (should (equal question "Heard \"Nu line.\".  Did you mean \"new line\" (insert \"\\n\")? "))
        (should (equal (buffer-string) (if (eq answer t) "One.\nTwo." "One. Nu line. Two.")))
        ;; In another buffer
        (erase-buffer)
        (let ((marker (point-marker)))
          (set-window-buffer nil (get-buffer-create "*scratch*"))
          (whisper-voice--perform (list "One. " unsure "Two.") marker))
        (should (equal (buffer-string) "One. Nu line. Two."))))))

(ert-deftest whisper-test-voice-mark ()
  :tags '(:slow)
  (pcase-dolist (`(,function ,live ,expected)
                 ;; Trigger words only matter with the function for them
                 '((nil nil "[One. Computer, do it. NOW Two.]")
                   (nil t "[One. Computer, do it. NOW Two.]")
                   (whisper-voice-dictated nil "[One. NOW Two.]")))
    (whisper-test--with-voice ""
      (let* ((whisper-server-mode 'openai)
             (whisper-text-function function)
             (seconds 0)
             (response (concat "{\"text\":\"One. Computer, do it. Do it now. Two.\",\"segments\":["
                               "{\"text\":\"One. Computer, do it.\",\"start\":0,\"end\":1},"
                               "{\"text\":\" Do it now.\",\"start\":2,\"end\":3},"
                               "{\"text\":\" Two.\",\"start\":4,\"end\":5}]}"))
             (result
              (cl-letf* ((start (symbol-function 'whisper--live-start))
                         ((symbol-function 'whisper--live-start)
                          (lambda (time) (when live (funcall start time))))
                         ((symbol-function 'whisper--recorded-seconds) (lambda () seconds)))
                (whisper-test--live
                 (whisper-test--audio '(5 1)) (list response)
                 (lambda ()
                   (set-window-buffer nil (current-buffer))
                   (while (not (whisper--modification-time)) (accept-process-output nil 0.02))
                   (setq seconds 1.5)
                   (whisper-voice-mark)
                   (should (memq whisper-voice--indicator global-mode-string))
                   (should (string-search "[Command]" (eval (cadr whisper-voice--indicator) t)))
                   (setq seconds 3.5)
                   (whisper-voice-mark)
                   (should-not (memq whisper-voice--indicator global-mode-string))
                   (should-not (eval (cadr whisper-voice--indicator) t))
                   (should (equal (whisper--session-marks whisper--session) '((1.5 . 3.5))))
                   (should (< (- (float-time) 60) (whisper--session-started whisper--session)
                              (float-time)))
                   (sleep-for 0.1))))))
        (should (equal (car result) expected))
        (should (whisper-test--field-p "response_format" "verbose_json"
                                       (car (last (cadr result)))))))))

(ert-deftest whisper-test-voice-mark-live ()
  :tags '(:slow)
  (whisper-test--with-voice ""
    (let* ((whisper-server-mode 'openai)
           (whisper-live-preview-split 5)
           (whisper-return-cursor 'end)
           (start (symbol-function 'whisper--live-start)))
      (cl-letf (((symbol-function 'whisper--live-start)
                 (lambda (time)
                   (setf (whisper--session-marks whisper--session) (list (list 0.1))
                         (whisper--session-marks-function whisper--session)
                         #'whisper-voice--find-marked
                         (whisper--session-text-function whisper--session)
                         #'whisper-voice--dictated-marks)
                   (funcall start time)))
                ((symbol-function 'whisper-voice--open-mark) #'ignore))
        (should
         (equal (car (whisper-test--live
                      (whisper-test--audio '(3 100) '(0.2 0) '(3 101))
                      (list (whisper-test--split-response "Do it now." "Two.")
                            "{\"text\":\" Two.\"}")
                      (lambda ()
                        (set-window-buffer nil (current-buffer))
                        (whisper-test--wait-preview " Two.")
                        ;; During recording
                        (should (equal (buffer-string) "[NOW]"))
                        (should-not (whisper--session-marks whisper--session)))))
                "[NOW Two.]"))))))

(ert-deftest whisper-test-voice-find-live ()
  (whisper-test--with-voice ""
    (let ((whisper-voice-live-commands '(whisper-test--command))
          (segments (whisper-test--segments
                     '(("One." 0 1)) '((" Do" 2 2.5) (" it." 2.5 3)) '((" New" 4 4.5) (" line." 4.5 5))
                     '((" Two." 6 7)))))
      (cl-flet ((try (marks)
                  (setq whisper--session (make-whisper--session :marks (reverse marks)))
                  (let* ((text (copy-sequence "One. Do it. New line. Two."))
                         (now (whisper-voice--find-marked text segments 10 'preview)))
                    (should (equal (whisper--session-marks whisper--session) (reverse marks)))
                    (list now (whisper-voice--preview text)))))
        (should (equal (try '((11.5 . 13.5)))
                       '((11 . 3.5) "One. [whisper-test--command] New line. Two.")))
        (should (equal (try '((11.5 . 13.5) (13.6)))
                       '((11 . 3.5) "One. [whisper-test--command]\nTwo.")))
        ;; Not when only the start is marked, or something else is said
        (should (equal (try '((11.5))) '(nil "One. [whisper-test--command] New line. Two.")))
        (should-not (car (try '((11.5 . 14.4)))))
        (let ((whisper-voice-confirm-commands whisper-voice-live-commands))
          (should-not (car (try '((11.5 . 13.5))))))
        (let ((whisper-voice-live-commands nil))
          (should-not (car (try '((11.5 . 13.5))))))
        (should (equal (try '((13.6 . 15.5))) '(nil "One. Do it.\nTwo.")))))
    (should (equal (whisper-voice--preview "One. Computer, new line.") "One.\n"))
    (should (equal (whisper-voice--preview-marks "Computer, new line.") "Computer, new line."))
    (should (equal (whisper-voice--preview
                    (concat "One. " (propertize "Du it." 'whisper-voice-mark
                                                (list (make-whisper-voice--spoken :heard "Du it." :unsure t)))
                            " Two."))
                   "One. Du it. Two."))))

(ert-deftest whisper-test-voice-live-preview-lines ()
  (whisper-test--with-voice ""
    (pcase-dolist (`(,function ,expected)
                   '((whisper-voice-dictated "One\nTwo") (insert "One. Computer, new line. Two")
                     (whisper-voice--dictated-marks "One. Computer,\nTwo")))
      (setq whisper--session (make-whisper--session :text-function function))
      (let ((live (make-whisper--live :overlay (make-overlay 1 1)))
            (mark (propertize "new line." 'whisper-voice-mark '("\n"))))
        (whisper--live-show live (concat "One. Computer, " mark " Two"))
        (should (equal (string-replace "One." "One"
                                       (substring-no-properties
                                        (overlay-get (whisper--live-overlay live) 'after-string)))
                       (string-replace "One." "One" expected)))))))

(ert-deftest whisper-test-voice-live-too-early ()
  ;; The end was marked after the audio was read, so it is not in it
  (whisper-test--with-voice ""
    (let ((whisper-voice-live-commands '(whisper-test--command))
          (response (json-parse-string
                     "{\"text\":\"Do it.\",\"segments\":[{\"text\":\"Do it.\",\"start\":1,\"end\":2}]}")))
      (pcase-dolist (`(,end ,offset) '((2.9 92800) (3.5 0)))
        (setq whisper--session (make-whisper--session
                                :marks (list (cons 0.5 end))
                                :marks-function #'whisper-voice--find-marked
                                :text-function #'whisper-voice--dictated-marks))
        (set-marker (whisper--session-end-marker whisper--session) (point))
        (let ((live (make-whisper--live :overlay (make-overlay 1 1))))
          (whisper--live-received live response (whisper-test--audio '(2.5 100) '(0.5 0)) nil)
          (should (< (abs (- (whisper--live-offset live) offset)) 10000))
          (should (eq (null (whisper--session-marks whisper--session)) (> offset 0))))))))

(ert-deftest whisper-test-voice-command-first ()
  (pcase-dolist (`(,before ,text ,expected)
                 '(("One." "Computer, do it. Two." "One. Two.")
                   ("One. " "Computer, do it. Two." "One. Two.")
                   ("One.\n" "Computer, do it. Two." "One.\nTwo.")
                   ("One." "Computer, do it." "One.")
                   (nil "Computer, do it. Two." "Two.")))
    (whisper-test--with-voice ""
      (insert (or before ""))
      (setq whisper--session (make-whisper--session :inserted before))
      (set-marker (whisper--session-end-marker whisper--session) (point))
      (whisper-voice-dictated text)
      (sit-for 0.02)
      (should (equal (buffer-string) expected))
      (should (= (length whisper-test--ran) 1)))))

;; What it removes is what was just said, but not what was there before
(ert-deftest whisper-test-voice-undo ()
  (whisper-test--with-voice ""
    (buffer-enable-undo)
    (insert "Before. ")
    (undo-boundary)
    (let ((whisper-voice-commands '(("en" ("undo" . undo)))))
      (setq whisper--session (make-whisper--session :inserted "Before. "))
      (set-marker (whisper--session-end-marker whisper--session) (point))
      (whisper-voice-dictated "One. Computer, undo. Two.")
      (sit-for 0.02)
      (should (equal (buffer-string) "Before. Two.")))))

(ert-deftest whisper-test-voice-live-command ()
  :tags '(:slow)
  ;; The rest of the audio is silent, or not
  (pcase-dolist (`(,level ,expected ,preview) '((0 "[One. NOW]" nil) (100 "[One. NOWTwo.]" " Two.")))
    (whisper-test--with-voice ""
      (let* ((whisper-server-mode 'openai)
             (whisper-live-preview-split 60)
             (whisper-return-cursor 'end)
             (whisper-voice-live-commands '(whisper-test--insert))
             (finished 0)
             (whisper-after-insert-hook (list (lambda () (cl-incf finished))))
             (whisper-voice-commands '(("en" ("do it" . whisper-test--insert))))
             (start (symbol-function 'whisper--live-start))
             (result
              (cl-letf (((symbol-function 'whisper-test--insert)
                         (lambda () (interactive) (insert "NOW")))
                        ((symbol-function 'whisper--live-start)
                         (lambda (time)
                           (setf (whisper--session-marks whisper--session) (list (cons 2 4))
                                 (whisper--session-marks-function whisper--session)
                                 #'whisper-voice--find-marked
                                 (whisper--session-text-function whisper--session)
                                 #'whisper-voice--dictated-marks)
                           (funcall start time))))
                (whisper-test--live
                 (whisper-test--audio '(4 100) (list 3 level))
                 (list (json-serialize
                        '(:text "One. Do it." :segments [(:text "One." :start 0 :end 1)
                                                         (:text "Do it." :start 2.5 :end 3.5)]))
                       "{\"text\":\" Two.\"}")
                 (lambda ()
                   (set-window-buffer nil (current-buffer))
                   (let ((deadline (+ (float-time) 10)))
                     (while (and (not (equal (buffer-string) "[One. NOW]"))
                                 (< (float-time) deadline))
                       (accept-process-output nil 0.02)))
                   ;; While recording, and only once
                   (if preview (whisper-test--wait-preview preview) (sleep-for 0.3))
                   (should (equal (buffer-string) "[One. NOW]"))
                   (should (equal (or (whisper-test--preview) "") (or preview ""))))))))
        (should (equal (car result) expected))
        (should (= finished 1))
        ;; Silence is not sent
        (unless preview
          (should (= (length (cadr result)) 1)))))))

(ert-deftest whisper-test-voice-mark-states ()
  (whisper-test--with-voice ""
    (let ((seconds 1) (recording t) ran)
      (cl-letf (((symbol-function 'whisper--recorded-seconds) (lambda () seconds))
                ((symbol-function 'whisper-recording-p) (lambda () recording))
                ((symbol-function 'whisper-voice-run) (lambda () (setq ran t))))
        (cl-flet ((start (function)
                    (setq whisper--session (make-whisper--session :text-function function)
                          ran nil)
                    (set-marker (whisper--session-end-marker whisper--session) (point))))
          (start nil)
          (should-error (whisper-voice-mark) :type 'user-error)
          (setq whisper-server-mode 'openai)
          ;; After a while, it is the start of another
          (dolist (time '(1 6.1 11.1 12))
            (setq seconds time)
            (whisper-voice-mark))
          (should (equal (whisper--session-marks whisper--session) '((12) (6.1 . 11.1) (1))))
          (should (eq (whisper--session-text-function whisper--session)
                      #'whisper-voice--dictated-marks))
          (should-not ran)
          ;; Functions that do not know about marks
          (start #'insert)
          (should-error (whisper-voice-mark) :type 'user-error)
          ;; Not inserted at point
          (start nil)
          (set-marker (whisper--session-end-marker whisper--session) nil)
          (should-error (whisper-voice-mark) :type 'user-error)
          (start #'whisper-voice--command-spoken)
          (whisper-voice-mark)
          (should ran)
          (start nil)
          (setq recording nil)
          (whisper-voice-mark)
          (should ran)
          (should-not (whisper--session-marks whisper--session)))))))

(ert-deftest whisper-test-recorded-seconds ()
  (whisper-test--with-env
    (let ((whisper--session (make-whisper--session :started (- (float-time) 100))))
      (whisper--write-audio (whisper-test--audio '(2 1)) whisper--temp-file)
      (should (< 1.99 (whisper--recorded-seconds) 2.01))
      ;; The previous recording
      (setf (whisper--session-started whisper--session) (float-time))
      (should (< (whisper--recorded-seconds) 0.5))
      (delete-file whisper--temp-file)
      (should (<= (whisper--recorded-seconds) 0)))))

;;;; Mode line

(defun whisper-test--mode-line-button ()
  "Return the text of the button in the mode line, and what clicking it runs."
  ;; Batch mode does not format mode lines
  (let* ((form (cadr (car global-mode-string)))
         (string (if (eq (car-safe form) :eval) (eval (cadr form) t) form)))
    (list (substring-no-properties string)
          (lookup-key (get-text-property 2 'local-map string) [mode-line mouse-1])
          (get-text-property 2 'help-echo string))))

(ert-deftest whisper-test-mode-line-button ()
  (whisper-test--with-env
    (let ((whisper-server-mode nil)
          (whisper-install-whispercpp nil)
          (whisper--mode-line-recording-indicator "R")
          (whisper--mode-line-transcribing-indicator "T"))
      (cl-letf (((symbol-function 'whisper--record-command)
                 (lambda (file)
                   (list "sh" "-c" (concat "trap 'exit 255' INT; printf audio >\"$0\"; "
                                           "while :; do sleep 0.02; done")
                         file)))
                ((symbol-function 'whisper-command) (lambda (_file) (list "sleep" "30")))
                ((symbol-function 'yes-or-no-p) #'always))
        (with-temp-buffer
          (whisper-run)
          (pcase-let ((`(,text ,command ,help) (whisper-test--mode-line-button)))
            (should (equal text " [R Recording] "))
            (should (string-search "Stop recording" help))
            ;; For the trap to be set
            (sleep-for 0.2)
            ;; From another buffer, as when clicking in another window
            (with-temp-buffer (call-interactively command)))
          (let ((deadline (+ (float-time) 5)))
            (while (and (not (whisper-transcribing-p)) (< (float-time) deadline))
              (accept-process-output nil 0.02)))
          (pcase-let ((`(,text ,command ,help) (whisper-test--mode-line-button)))
            (should (equal text " [T Transcribing] "))
            (should (string-search "Cancel" help))
            (call-interactively command))
          (whisper-test--wait)
          (should-not global-mode-string)
          ;; Does not start recording
          (whisper-stop)
          (should-not (whisper-recording-p)))
        (let ((whisper--using-whispercpp t)
              (whisper--progress-level "40"))
          (whisper--setup-mode-line :show 'transcribing)
          (should (equal (car (whisper-test--mode-line-button)) " [T Transcribing 40%%] "))
          (whisper--setup-mode-line :hide 'transcribing)
          (should-not global-mode-string))))))

;;;; Settings for one recording

(ert-deftest whisper-test-special-settings ()
  (let ((default (default-toplevel-value 'whisper-language)))
    (unwind-protect
        (progn
          (set-default-toplevel-value 'whisper-language "de")
          (should-not (assq 'whisper-language (whisper--special-settings)))
          (let ((whisper-language "sv"))
            (should (equal (assq 'whisper-language (whisper--special-settings))
                           '(whisper-language . "sv"))))
          (with-temp-buffer
            (setq-local whisper-language "fi")
            (should (equal (assq 'whisper-language (whisper--special-settings))
                           '(whisper-language . "fi")))
            ;; Seen from other buffers, and from this one
            (let ((whisper--session (make-whisper--session
                                     :settings (whisper--special-settings))))
              (whisper--with-session-settings
                (should (equal whisper-language "fi"))
                (with-temp-buffer (should (equal whisper-language "fi")))))
            (should (equal (default-value 'whisper-language) "de"))))
      (set-default-toplevel-value 'whisper-language default))))

(ert-deftest whisper-test-settings-during-recording ()
  "Settings are remembered if bound, and can otherwise be changed."
  :tags '(:slow)
  (pcase-dolist (`(,bound ,expected) '((t "sv") (nil "fi")))
    (whisper-test--with-env
      (let* ((default (default-toplevel-value 'whisper-language))
             (run (symbol-function 'whisper-run))
             (requests
              (unwind-protect
                  (cl-letf (((symbol-function 'whisper-run)
                             (lambda (&optional arg)
                               (cl-progv (and bound (not (whisper-recording-p)) '(whisper-language))
                                   '("sv")
                                 (funcall run arg)))))
                    ;; As when it is not bound by the tests
                    (set-default-toplevel-value 'whisper-language "en")
                    (cadr (whisper-test--live
                           (whisper-test--audio '(2 1)) '("{\"text\":\"One\"}")
                           (lambda ()
                             (whisper-test--wait-preview "One")
                             (setq whisper-language "fi")))))
                (set-default-toplevel-value 'whisper-language default))))
        (should (whisper-test--field-p "language" expected (car (last requests))))
        (when bound
          (dolist (request requests)
            (should (whisper-test--field-p "language" "sv" request))))))))

(ert-deftest whisper-test-voice-run-language ()
  (whisper-test--with-voice "ångra det"
    (let ((whisper-language "sv"))
      (whisper-voice-run whisper--temp-file))
    (whisper-test--wait-voice)
    (should (equal whisper-test--ran '("")))))

;;;; Saving recordings

(defmacro whisper-test--with-saving (&rest body)
  "Run BODY with recordings saved in `directory', and `stamp' as the time."
  (declare (indent 0) (debug t))
  `(whisper-test--with-env
     (let* ((directory (file-name-as-directory (make-temp-file "whisper-test-" t)))
            (stamp (format-time-string "T%Y"))
            (whisper-save-recordings t))
       (ignore stamp)
       (unwind-protect (progn ,@body)
         (delete-directory directory t)))))

(defun whisper-test--record (said file &optional command)
  "Pretend to record in a buffer for FILE, with SAID as the text.
COMMAND is what to start it with instead of `whisper-run'.  Return the text."
  (let ((whisper-server-mode nil)
        (whisper-install-whispercpp nil))
    (cl-letf (((symbol-function 'whisper--record-command)
               (lambda (file) (list "sh" "-c" "printf audio >\"$0\"" file)))
              ((symbol-function 'whisper-command)
               (lambda (_file) (list "sh" "-c" said))))
      (with-temp-buffer
        (setq buffer-file-name file)
        (unwind-protect
            (progn
              (insert "[]")
              (goto-char 2)
              (funcall (or command #'whisper-run))
              (whisper-test--wait)
              (buffer-string))
          (set-buffer-modified-p nil)
          (setq buffer-file-name nil))))))

(ert-deftest whisper-test-save-recordings ()
  (whisper-test--with-saving
    (let ((file (concat directory "notes.org"))
          (whisper-after-transcription-hook (list (lambda () (upcase-region 1 (point-max))))))
      (should (equal (whisper-test--record "echo ' hello'" file) (format "[%s: HELLO]" stamp)))
      (should (equal (whisper-test--contents (concat directory stamp ".wav")) "audio"))
      ;; Never overwritten
      (should (equal (whisper-test--record "echo more" file) (format "[%s-1: MORE]" stamp)))
      ;; Kept if there is no text
      (should (equal (whisper-test--error (lambda () (whisper-test--record "exit 1" file)))
                     "Transcribing failed: exited with code 1"))
      (should (equal (whisper-test--record "true" file) "[]"))
      (should (equal (directory-files directory nil "wav")
                     (sort (mapcar (lambda (end) (concat stamp end ".wav")) '("" "-1" "-2" "-3"))
                           #'string<))))))

(ert-deftest whisper-test-save-recordings-not ()
  (whisper-test--with-saving
    (let ((file (concat directory "notes.org")))
      (should (equal (whisper-test--record "echo a" nil) "[a]"))
      (should (equal (whisper-test--record
                      "echo a" file (lambda () (whisper-run whisper--temp-file)))
                     "[a]"))
      (whisper-test--record "echo a" file #'whisper-voice-run)
      (let ((whisper-save-recordings nil))
        (should (equal (whisper-test--record "echo a" file) "[a]")))
      (should-not (directory-files directory nil "wav"))
      (let ((whisper-save-recordings-format "%Y/%m"))
        (should (string-search "cannot contain"
                               (whisper-test--error
                                (lambda () (whisper-test--record "echo a" file))))))
      ;; The text is inserted even if saving fails
      (let (warning)
        (cl-letf (((symbol-function 'display-warning)
                   (lambda (_type message &rest _) (setq warning message))))
          (should (equal (whisper-test--record "echo a" (concat directory "none/notes.org"))
                         "[a]")))
        (should (string-search "Could not save the recording" warning))))))

(ert-deftest whisper-test-save-recordings-indirect ()
  (whisper-test--with-saving
    (with-temp-buffer
      (setq buffer-file-name (concat directory "notes.org"))
      (let* ((buffer (make-indirect-buffer (current-buffer) " *whisper-indirect*"))
             (whisper--session (make-whisper--session :save t :buffer buffer)))
        (unwind-protect
            (progn
              (whisper--prepare-saving whisper--session)
              (should (equal (whisper--session-saved-file whisper--session)
                             (concat directory stamp ".wav"))))
          (kill-buffer buffer)
          (setq buffer-file-name nil))))))

(ert-deftest whisper-test-save-recordings-live-preview ()
  :tags '(:slow)
  (dolist (function '(nil whisper-voice-dictated))
    (whisper-test--with-saving
      (let* ((whisper-live-preview-split 5)
             (whisper-text-function function)
             (run (symbol-function 'whisper-run))
             (audio (whisper-test--audio '(3 100) '(0.2 0) '(3 101)))
             (text
              (cl-letf (((symbol-function 'whisper-run)
                         (lambda (&optional arg)
                           (setq buffer-file-name (concat directory "notes.org"))
                           (funcall run arg)
                           (setq buffer-file-name nil))))
                (car (whisper-test--live
                      audio
                      (list (whisper-test--split-response "One." "Two.") "{\"text\":\"Two.\"}")
                      (lambda ()
                        (whisper-test--wait-preview " Two.")
                        (should (equal (buffer-string) (format "[%s: One.]" stamp)))))))))
        ;; Only once, and with all of the audio
        (should (equal text (format "[%s: One. Two.]" stamp)))
        (should (> (file-attribute-size
                    (file-attributes (concat directory stamp ".wav")))
                   (length audio)))))))

;;;; When something goes wrong

(defun whisper-test--interrupted (during)
  "Record \"hello\" in a buffer, calling DURING in it before stopping.
Return the text of the buffer, if it still exists, and any error."
  (let ((whisper-server-mode nil)
        (whisper-install-whispercpp nil)
        (buffer (generate-new-buffer "whisper-test")))
    (unwind-protect
        (cl-letf (((symbol-function 'whisper--record-command)
                   (lambda (file)
                     (list "sh" "-c" (concat "trap 'exit 255' INT; printf audio >\"$0\"; "
                                             "while :; do sleep 0.02; done")
                           file)))
                  ((symbol-function 'whisper-command) (lambda (_file) '("echo" "hello"))))
          (set-file-times whisper--temp-file 0)
          (with-current-buffer buffer
            (insert "one\ntwo\nthree\n")
            (goto-char 5)
            (whisper-run))
          (let ((deadline (+ (float-time) 5)))
            (while (and (zerop (float-time (whisper--modification-time)))
                        (< (float-time) deadline))
              (sleep-for 0.02)))
          (sleep-for 0.1)
          (with-current-buffer buffer (funcall during))
          (whisper-stop)
          (let ((err (condition-case err (progn (whisper-test--wait) nil)
                       (error (error-message-string err)))))
            (list (and (buffer-live-p buffer)
                       (with-current-buffer buffer (widen) (buffer-string)))
                  err)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(defun whisper-test--rescued ()
  "Return the rescued text, if any, and forget it."
  (when-let* ((buffer (get-buffer whisper--rescue-buffer-name)))
    (prog1 (with-current-buffer buffer (buffer-string))
      (kill-buffer buffer))))

(ert-deftest whisper-test-rescue ()
  :tags '(:slow)
  (dolist (during (list #'kill-buffer
                        (lambda () (setq buffer-read-only t))
                        (lambda ()
                          (setq whisper-after-transcription-hook
                                (list (lambda () (error "Bug in hook")))))))
    (whisper-test--with-env
      (pcase-let ((`(,text ,err) (whisper-test--interrupted during)))
        (should (member text '(nil "one\ntwo\nthree\n")))
        (should (string-search "The text is in *whisper-rescued*" err))
        (when (eq during #'kill-buffer)
          (should (string-search "The buffer to insert text in is gone" err)))
        (should (equal (whisper-test--rescued) "hello\n\n")))))
  ;; Not otherwise
  (whisper-test--with-env
    (should (equal (whisper-test--interrupted #'ignore) '("one\nhellotwo\nthree\n" nil)))
    (should-not (whisper-test--rescued))))

(ert-deftest whisper-test-narrowed ()
  :tags '(:slow)
  (dolist (function '(nil whisper-voice-dictated insert))
    (whisper-test--with-env
      (let ((whisper-text-function function))
        (should (equal (whisper-test--interrupted
                        (lambda ()
                          (narrow-to-region 9 14)
                          (goto-char 11)))
                       '("one\nhellotwo\nthree\n" nil)))))))

(ert-deftest whisper-test-rescue-live-preview ()
  "Text that was held until the end is kept if the last request fails."
  (whisper-test--with-env
    (let ((whisper-live-preview-split 5)
          (whisper-insert-text-at-point nil))
      (cl-letf (((symbol-function 'whisper--transcribe-via-openai)
                 (lambda () (error "No connection"))))
        (should
         (equal (whisper-test--error
                 (lambda ()
                   (whisper-test--live
                    (whisper-test--audio '(3 100) '(0.2 0) '(3 101))
                    (list (whisper-test--split-response "One." "Two.") "{\"text\":\"Two.\"}")
                    (lambda () (whisper-test--wait-preview "One. Two.")))))
                "No connection")))
      (should-not whisper--live)
      (should (equal (whisper-test--rescued) "One.\n\n")))))

(ert-deftest whisper-test-nothing-recorded ()
  "The previous recording is not used if there is no new one."
  :tags '(:slow)
  (dolist (script '("trap 'exit 255' INT; while :; do sleep 0.02; done" "sleep 30"))
    (whisper-test--with-saving
      (let ((whisper-server-mode nil)
            (whisper-install-whispercpp nil)
            (whisper-live-preview t))
        (cl-letf (((symbol-function 'whisper--record-command)
                   (lambda (_file) (list "sh" "-c" (concat "exec 2>&1; " script))))
                  ((symbol-function 'whisper-command) (lambda (_file) '("echo" "old"))))
          (with-temp-buffer
            (setq buffer-file-name (concat directory "notes.org"))
            (whisper-run)
            (sleep-for 0.2)
            (whisper-stop)
            (whisper-test--wait)
            (setq buffer-file-name nil)
            (should (equal (buffer-string) ""))
            (should-not (directory-files directory nil "wav"))
            (should-not global-mode-string)))))))

(ert-deftest whisper-test-recording-killed ()
  (whisper-test--with-env
    (let ((whisper-live-preview t)
          (whisper-openai-api-baseurl "http://127.0.0.1:9/"))
      (cl-letf (((symbol-function 'whisper--record-command) (lambda (_file) '("sleep" "30"))))
        (with-temp-buffer
          (whisper-run)
          (sleep-for 0.1)
          (signal-process whisper--recording-process 'SIGKILL)
          (should (equal (whisper-test--error #'whisper-test--wait)
                         "FFmpeg failed to record audio: killed"))
          (should-not whisper--live)
          (should-not (overlays-in (point-min) (point-max))))))))

(ert-deftest whisper-test-cancel-finished ()
  "There is no error if transcribing finishes before the question is answered."
  (whisper-test--with-env
    (let ((whisper-server-mode nil)
          (whisper-install-whispercpp nil))
      (cl-letf (((symbol-function 'whisper-command)
                 ;; Not finished before it is asked about
                 (lambda (_file) '("sh" "-c" "sleep 0.2; echo hello")))
                ((symbol-function 'yes-or-no-p) (lambda (_prompt) (whisper-test--wait) t)))
        (with-temp-buffer
          (whisper-run whisper--temp-file)
          (should (whisper-transcribing-p))
          (whisper-stop)
          (should (equal (buffer-string) "hello")))))))

(ert-deftest whisper-test-voice-rescue ()
  (let ((command (lambda () (interactive))))
    (with-temp-buffer
      (whisper-voice--perform (list "one " command "two") (point-marker))
      (should (equal (buffer-string) "one two"))
      (setq buffer-read-only t)
      (whisper-voice--perform (list "three" command) (point-marker))
      (should (equal (whisper-test--rescued) "three\n\n")))
    ;; In the selected window
    (save-window-excursion
      (with-temp-buffer
        (set-window-buffer nil (current-buffer))
        (setq buffer-read-only t)
        (whisper-voice--perform (list " three " command "more") (point-marker))
        (should (equal (whisper-test--rescued) "three\n\nmore\n\n"))))
    (whisper-voice--perform (list "four" command) (make-marker))
    (should (equal (whisper-test--rescued) "four\n\n"))))

(ert-deftest whisper-test-voice-narrowed ()
  (save-window-excursion
    (with-temp-buffer
      (set-window-buffer nil (current-buffer))
      (insert "one\ntwo\nthree")
      (let ((marker (copy-marker 5)))
        (narrow-to-region 9 14)
        (whisper-voice--perform (list "new " #'ignore) marker))
      (widen)
      (should (equal (buffer-string) "one\nnew two\nthree")))))

(ert-deftest whisper-test-voice-closest ()
  (cl-flet ((closest (heard &rest phrases)
              (car (whisper-voice--closest heard (mapcar #'list phrases)))))
    (should (equal (closest "save the filo" "save thy fils" "save the file") "save the file"))
    (should (equal (closest "save the filo" "save the file" "save thy fils") "save the file"))
    (should-not (closest "something else" "save the file"))
    (should (equal (closest "ab" "ac") "ac"))
    (should-not (closest "ab" "cd"))))

;;;; Transcribing files

(defmacro whisper-test--with-transcribe (script &rest body)
  "Run BODY with `recording' as a file, and the shell SCRIPT to transcribe it."
  (declare (indent 1) (debug t))
  `(whisper-test--with-env
     (let* ((directory (file-name-as-directory (make-temp-file "whisper-test-" t)))
            (recording (concat directory "a recording.mp3"))
            (whisper-transcribe-script (concat directory "script"))
            (whisper-transcribe-command '("sh"))
            (whisper-transcribe-arguments nil)
            (whisper-transcribe--processes nil)
            (messages nil))
       (write-region "" nil recording nil 'silent)
       (write-region ,script nil whisper-transcribe-script nil 'silent)
       (unwind-protect
           (cl-letf (((symbol-function 'message)
                      (lambda (format &rest args)
                        (when format (push (apply #'format format args) messages)))))
             (save-window-excursion ,@body))
         (dolist (buffer (buffer-list))
           (when (string-prefix-p directory (or (buffer-file-name buffer) ""))
             (kill-buffer buffer)))
         (delete-directory directory t)))))

(defun whisper-test--wait-transcribe ()
  "Wait for all files to be transcribed."
  (let ((deadline (+ (float-time) 10)))
    (while whisper-transcribe--processes
      (when (> (float-time) deadline)
        (error "Timed out"))
      (accept-process-output nil 0.02)))
  (should-not (memq 'whisper-transcribe--mode-line global-mode-string))
  (should-not (cl-some (lambda (buffer)
                         (string-prefix-p " *whisper-transcribe" (buffer-name buffer)))
                       (buffer-list))))

(defun whisper-test--contents (file)
  "Return the contents of FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (buffer-string)))

(ert-deftest whisper-test-transcribe-file ()
  (whisper-test--with-transcribe "echo \"$WHISPER_API_KEY åäö\"; printf '%s\\n' \"$@\""
    (let ((whisper-openai-api-baseurl "http://x/")
          (whisper-transcribe-models '(("en" . "m1") (t . "m2")))
          (whisper-transcribe-arguments '("--threshold" "0.5")))
      (whisper-transcribe-file recording "srt")
      (should (memq 'whisper-transcribe--mode-line global-mode-string))
      (whisper-test--wait-transcribe)
      (let ((output (concat directory "a recording.srt")))
        (should (equal (split-string (whisper-test--contents output) "\n" t)
                       (list "secret åäö" "--language" "en" "--model" "m1" "--format" "srt"
                             "--url" "http://x/" "--threshold" "0.5" "--" recording)))
        (should (get-buffer-window (find-buffer-visiting output))))
      ;; Without speakers, and with another language and kind of server
      (let ((whisper-language "sv")
            (whisper-server-mode nil))
        (whisper-transcribe-file recording "text" t)
        (whisper-test--wait-transcribe))
      (let ((lines (split-string (whisper-test--contents (concat directory "a recording.txt"))
                                 "\n" t)))
        (should (member "m2" lines))
        (should (member "--no-speakers" lines))
        (should-not (member "--url" lines))))))

(ert-deftest whisper-test-transcribe-overwrite ()
  :tags '(:slow)
  (whisper-test--with-transcribe "sleep 0.2; echo new"
    (let ((output (concat directory "a recording.txt")))
      (write-region "old" nil output nil 'silent)
      (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
        (should (equal (whisper-test--error (lambda () (whisper-transcribe-file recording "text")))
                       "Not transcribed")))
      (should-not whisper-transcribe--processes)
      (cl-letf (((symbol-function 'y-or-n-p) #'always))
        (whisper-transcribe-file recording "text")
        (whisper-test--wait-transcribe)
        (should (equal (whisper-test--contents output) "new\n"))
        ;; Changed after the question
        (whisper-transcribe-file recording "text")
        (write-region "edited" nil output nil 'silent)
        (whisper-test--wait-transcribe))
      (should (equal (whisper-test--contents output) "edited"))
      (should (equal (whisper-test--contents (concat directory "a recording-1.txt")) "new\n")))))

(ert-deftest whisper-test-transcribe-again ()
  :tags '(:slow)
  (whisper-test--with-transcribe "sleep 0.1; echo $$"
    (let ((output (concat directory "a recording.txt"))
          asked)
      (cl-flet ((answer (prompt &rest _) (push prompt asked) t))
        (cl-letf (((symbol-function 'y-or-n-p) #'answer)
                  ((symbol-function 'yes-or-no-p) #'answer))
          (whisper-transcribe-file recording "text")
          (whisper-test--wait-transcribe)
          (whisper-transcribe-file recording "text")
          (whisper-test--wait-transcribe)
          ;; Only whether to overwrite it, and the buffer is updated
          (should (= (length asked) 1))
          (with-current-buffer (find-buffer-visiting output)
            (should (equal (buffer-string) (whisper-test--contents output)))
            ;; Changes that are not saved are kept
            (insert "edited")
            (whisper-transcribe-file recording "text")
            (whisper-test--wait-transcribe)
            (should (string-prefix-p "edited" (buffer-string)))
            (should (file-exists-p (concat directory "a recording-1.txt")))
            (set-buffer-modified-p nil)))))))

(ert-deftest whisper-test-transcribe-not-writable ()
  (skip-unless (/= (user-uid) 0))
  (whisper-test--with-transcribe "sleep 0.2; echo text"
    (unwind-protect
        (progn
          (whisper-transcribe-file recording "text")
          (set-file-modes directory #o500)
          ;; Changed too late to refuse, so the text is kept in a buffer
          (let ((debug-on-error t))
            (should (string-search "The transcript is in *whisper-transcript*"
                                   (whisper-test--error #'whisper-test--wait-transcribe))))
          (with-current-buffer "*whisper-transcript*"
            (should (equal (buffer-string) "text\n"))
            (kill-buffer))
          (should (string-search "Cannot write"
                                 (whisper-test--error
                                  (lambda () (whisper-transcribe-file recording "text"))))))
      (set-file-modes directory #o700))))

(ert-deftest whisper-test-transcribe-errors ()
  (whisper-test--with-transcribe "echo 'Found 2 speakers' >&2; echo Oops >&2; exit 1"
    (whisper-transcribe-file recording "text")
    (whisper-test--wait-transcribe)
    (should (equal (car messages) "Could not transcribe a recording.mp3: Oops"))
    (should-not (file-exists-p (concat directory "a recording.txt")))
    ;; Parts of it
    (write-region "echo text; echo Oops >&2; exit 1" nil whisper-transcribe-script nil 'silent)
    (whisper-transcribe-file recording "text")
    (whisper-test--wait-transcribe)
    (should (string-match-p "a recording.txt, but it is not complete: Oops" (car messages)))
    (should (equal (whisper-test--contents (concat directory "a recording.txt")) "text\n"))
    ;; Only the last messages
    (write-region "printf 'a\\nb\\nc\\n' >&2; exit 1" nil whisper-transcribe-script nil 'silent)
    (delete-file (concat directory "a recording.txt"))
    (whisper-transcribe-file recording "text")
    (whisper-test--wait-transcribe)
    (should (string-suffix-p ": b\nc" (car messages)))))

(ert-deftest whisper-test-transcribe-refused ()
  (whisper-test--with-transcribe "echo text"
    (cl-flet ((refused (message file &optional format)
                (should (string-search message
                                       (whisper-test--error
                                        (lambda ()
                                          (whisper-transcribe-file file (or format "text"))))))
                (should-not whisper-transcribe--processes)))
      (write-region "" nil (concat directory "notes.txt") nil 'silent)
      (refused "not a recording" (concat directory "notes.txt"))
      (refused "Cannot read" (concat directory "nothing.mp3"))
      (refused "Unknown format" recording "doc")
      (cl-letf (((symbol-function 'file-remote-p) #'always))
        (refused "Remote files" recording))
      (let ((whisper-transcribe-command '("no-such-program")))
        (refused "Cannot find no-such-program" recording))
      (let ((whisper-transcribe-script "/nonexistent.py"))
        (refused "Cannot find /nonexistent.py" recording)))
    (should (= (whisper-transcribe--seconds "1:02:03") 3723))))

(ert-deftest whisper-test-transcribe-progress-and-cancel ()
  (whisper-test--with-transcribe
      ;; With a child process, as with uv
      "echo 'Transcribing 0:01:00 of 0:04:00' >&2; sh -c 'echo $$ >\"$0.pid\"; exec sleep 30' \"$0\""
    (whisper-transcribe-file recording "text")
    (let ((deadline (+ (float-time) 5))
          (pid-file (concat whisper-transcribe-script ".pid")))
      (while (and (not (and (equal (whisper-transcribe--progress) " [a recording.mp3 25%%]")
                            (file-exists-p pid-file)
                            (> (file-attribute-size (file-attributes pid-file)) 0)))
                  (< (float-time) deadline))
        (accept-process-output nil 0.02))
      (should (equal (whisper-transcribe--progress) " [a recording.mp3 25%%]"))
      (let ((pid (string-to-number (whisper-test--contents pid-file))))
        (should (process-attributes pid))
        (whisper-transcribe-cancel)
        (whisper-test--wait-transcribe)
        (while (and (process-attributes pid) (< (float-time) deadline))
          (sleep-for 0.02))
        (should-not (process-attributes pid))))
    (should (equal (car messages) "Canceled transcribing a recording.mp3"))
    (should-not (file-exists-p (concat directory "a recording.txt")))
    (should (string-search "Nothing" (whisper-test--error #'whisper-transcribe-cancel)))))

(ert-deftest whisper-test-transcribe-cancel-one ()
  (whisper-test--with-transcribe "exec sleep 30"
    (let ((second (concat directory "second.mp3")))
      (write-region "" nil second nil 'silent)
      (whisper-transcribe-file recording "text")
      (let ((process (whisper-transcribe-file second "text")))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_ choices &rest _) (car (assoc recording choices)))))
          (whisper-transcribe-cancel))
        (let ((deadline (+ (float-time) 10)))
          (while (and (cdr whisper-transcribe--processes) (< (float-time) deadline))
            (accept-process-output nil 0.02)))
        (should (equal whisper-transcribe--processes (list process)))
        (whisper-transcribe-cancel)
        (whisper-test--wait-transcribe)))))

;;;; Live server

(ert-deftest whisper-test-lemonade ()
  :tags '(:integration :slow)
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
