;;; whisper-test-voice.el --- Tests for voice commands  -*- lexical-binding: t; -*-

;;; Commentary:

;; See whisper-test.el.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'whisper)
(require 'whisper-voice)
(require 'whisper-voice-mark)
(require 'whisper-test-helpers)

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

(ert-deftest whisper-test-voice-run-language ()
  (whisper-test--with-voice "ångra det"
    (let ((whisper-language "sv"))
      (whisper-voice-run whisper--temp-file))
    (whisper-test--wait-voice)
    (should (equal whisper-test--ran '("")))))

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

(provide 'whisper-test-voice)
;;; whisper-test-voice.el ends here
