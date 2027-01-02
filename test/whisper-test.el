;;; whisper-test.el --- Tests for whisper.el  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with "make test", which loads all files in this directory.
;;
;; Requests go through the real curl to a stub HTTP server in this Emacs.  No
;; audio is recorded, and whisper.cpp is not needed.
;;
;; Tests tagged `:integration' talk to a live lemonade server on
;; localhost:13305, and are skipped when it, the model or espeak-ng is missing.

;;; Code:

(require 'auth-source)
(require 'cl-lib)
(require 'ert)
(require 'whisper)
(require 'whisper-test-helpers)

;;;; Helpers

(defun whisper-test--transcribe ()
  "Transcribe into a buffer containing \"[]\", between the brackets.
Return a list of the resulting text and the position of point."
  (with-temp-buffer
    (insert "[]")
    (goto-char 2)
    (whisper-run whisper--temp-file)
    (whisper-test--wait)
    (list (buffer-string) (point))))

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
      (should (string-search "No API key for api.openai.com"
                             (whisper-test--error #'whisper-test--transcribe))))))

(defmacro whisper-test--with-authinfo (content &rest body)
  "Run BODY with no key set, and CONTENT in the file for `auth-sources'."
  (declare (indent 1) (debug t))
  `(whisper-test--with-env
     (let* ((authinfo (make-temp-file "whisper-test-authinfo" nil nil ,content))
            (auth-sources (list authinfo))
            (whisper-openai-api-key nil))
       (auth-source-forget-all-cached)
       (unwind-protect (progn ,@body)
         (auth-source-forget-all-cached)
         (delete-file authinfo)))))

(ert-deftest whisper-test-api-key ()
  (whisper-test--with-authinfo "machine a.example login me password wrong
machine a.example login apikey password key-a
machine b.example login apikey port 443 password key-b
machine c.example login me password wrong
machine localhost login apikey password wrong\n"
    (cl-flet ((key (url) (let ((whisper-openai-api-baseurl url)) (whisper--api-key))))
      (should (equal (key "https://a.example/") "key-a"))
      (should (equal (key "https://b.example/x") "key-b"))
      ;; Not for something else on that host
      (should (string-search "machine c.example login apikey"
                             (whisper-test--error (lambda () (key "https://c.example")))))
      (dolist (url '("http://localhost:13305/" "http://127.0.0.1:1/" "http://[::1]:1/"))
        (should (equal (key url) "none")))
      (should-error (key "https://localhost.example/") :type 'user-error)
      ;; It can be added without restarting Emacs
      (write-region "machine c.example login apikey password key-c\n" nil authinfo t 'silent)
      (should (equal (key "https://c.example") "key-c"))
      (let ((whisper-openai-api-key "set"))
        (should (equal (key "https://a.example/") "set"))))))

(ert-deftest whisper-test-api-key-once ()
  ;; Looked up before recording, and not again
  (whisper-test--with-authinfo "machine a.example login apikey password key-a\n"
    (let ((whisper-openai-api-baseurl "https://a.example/")
          (searches 0)
          (recorded nil)
          (search (symbol-function 'auth-source-search)))
      (cl-letf (((symbol-function 'auth-source-search)
                 (lambda (&rest args)
                   (should-not recorded)
                   (cl-incf searches)
                   (apply search args)))
                ((symbol-function 'whisper--record-audio) (lambda () (setq recorded t))))
        (with-temp-buffer
          (whisper-run)
          (should recorded)
          (dotimes (_ 2)
            (should (member "Authorization: Bearer key-a" (nth 1 (whisper--request "x" nil)))))
          (should (= searches 1))
          ;; That was only for that recording
          (setq recorded nil)
          (let ((whisper-openai-api-baseurl "https://b.example/"))
            (should-error (whisper-run) :type 'user-error)
            (should-not recorded)
            (should-not whisper--session))
          ;; Other servers have none
          (setq searches 0)
          (let ((whisper-server-mode 'remote))
            (whisper-run))
          (should (= searches 0)))))))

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

;;;; Recording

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
