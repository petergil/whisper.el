;;; whisper-test-voice-commands.el --- Tests for voice commands for Org and Markdown  -*- lexical-binding: t; -*-

;;; Commentary:

;; See whisper-test.el.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'whisper)
(require 'whisper-voice)
(require 'whisper-voice-commands)
(require 'whisper-voice-mark)
(require 'whisper-test-helpers)

(defvar org-blank-before-new-entry)

(defvar org-footnote-section)

(declare-function org-element-context "org-element" (&optional element))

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

(provide 'whisper-test-voice-commands)
;;; whisper-test-voice-commands.el ends here
