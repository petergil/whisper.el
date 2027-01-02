;;; whisper-test-live.el --- Tests for the live preview  -*- lexical-binding: t; -*-

;;; Commentary:

;; See whisper-test.el.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'whisper)
(require 'whisper-test-helpers)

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

(provide 'whisper-test-live)
;;; whisper-test-live.el ends here
