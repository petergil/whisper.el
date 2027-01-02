;;; whisper-test-voice-mark.el --- Tests for marking voice commands with a key  -*- lexical-binding: t; -*-

;;; Commentary:

;; See whisper-test.el.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'whisper)
(require 'whisper-voice)
(require 'whisper-voice-mark)
(require 'whisper-test-helpers)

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

(provide 'whisper-test-voice-mark)
;;; whisper-test-voice-mark.el ends here
