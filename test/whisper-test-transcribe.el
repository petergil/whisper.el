;;; whisper-test-transcribe.el --- Tests for transcribing files  -*- lexical-binding: t; -*-

;;; Commentary:

;; See whisper-test.el.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'whisper)
(require 'whisper-transcribe)
(require 'whisper-test-helpers)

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

(ert-deftest whisper-test-transcribe-key ()
  (whisper-test--with-transcribe "echo \"$WHISPER_API_KEY\""
    (let ((whisper-openai-api-key nil)
          (whisper-openai-api-baseurl "http://localhost:1/"))
      (whisper-transcribe-file recording "text")
      (whisper-test--wait-transcribe)
      (should (equal (whisper-test--contents (concat directory "a recording.txt")) "none\n"))
      (let ((whisper-openai-api-baseurl "https://a.example/"))
        (should-error (whisper-transcribe-file recording "srt") :type 'user-error)))))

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

(provide 'whisper-test-transcribe)
;;; whisper-test-transcribe.el ends here
