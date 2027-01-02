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
;; insert some text.  There are three ways:
;;
;; - `whisper-voice-run' records only a phrase.
;;
;; - While dictating, say a trigger word before the phrase, as in "computer,
;;   new paragraph".  Enable this with:
;;
;;     (setq whisper-text-function #'whisper-voice-dictated)
;;
;; - While dictating, use `whisper-voice-mark' before the phrase, and optionally
;;   after it too.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'whisper)

(declare-function org-current-level "org" ())
(declare-function org-do-demote "org" ())
(declare-function org-do-promote "org" ())
(declare-function org-footnote-new "org-footnote" ())
(declare-function org-get-valid-level "org-macs" (level &optional change))
(declare-function org-insert-heading "org" (&optional arg invisible-ok level))
(defvar org-footnote-auto-label)
(defvar org-footnote-define-inline)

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

A phrase either runs a command or inserts a string.  It can also be for a list
of `:text' and a function, which is called with what is said after the phrase:
the rest of the sentence or, if `whisper-voice-mark' is used after it, all up to
there.  Upper case and punctuation
in phrases do not matter."
  :type '(alist :key-type (choice (const :tag "Any language" t) string)
                :value-type (alist :key-type (string :tag "Phrase")
                                   :value-type (choice (string :tag "Insert")
                                                       (function :tag "Command")
                                                       (list :tag "Command with text"
                                                             (const :format "" :text)
                                                             function))))
  :group 'whisper)

(defcustom whisper-voice-mode-commands
  '((org-mode
     ("en"
      ("new section" . whisper-voice-org-section)
      ("new subsection" . whisper-voice-org-subsection)
      ("new item" . "\n- ")
      ("new footnote" :text whisper-voice-org-footnote)
      ("quote" :text whisper-voice-org-quote)
      ("comment" :text whisper-voice-org-comment)
      ("bold" :text whisper-voice-org-bold)
      ("italic" :text whisper-voice-org-italic)
      ("underline" :text whisper-voice-org-underline)
      ("underlined" :text whisper-voice-org-underline)
      ("verbatim" :text whisper-voice-org-verbatim)
      ;; Not only "code", as "computer code" is not a command
      ("inline code" :text whisper-voice-org-code))
     ("sv"
      ("nytt avsnitt" . whisper-voice-org-section)
      ("nytt underavsnitt" . whisper-voice-org-subsection)
      ("ny punkt" . "\n- ")
      ("ny fotnot" :text whisper-voice-org-footnote)
      ("citat" :text whisper-voice-org-quote)
      ("kommentar" :text whisper-voice-org-comment)
      ("fetstil" :text whisper-voice-org-bold)
      ("kursiv" :text whisper-voice-org-italic)
      ("understruken" :text whisper-voice-org-underline)
      ("ordagrant" :text whisper-voice-org-verbatim)
      ("kod" :text whisper-voice-org-code)))
    (markdown-mode
     ("en"
      ("new section" . "\n\n## ")
      ("new subsection" . "\n\n### ")
      ("new item" . "\n- ")
      ("new footnote" :text whisper-voice-markdown-footnote)
      ("bold" :text whisper-voice-markdown-bold)
      ("italic" :text whisper-voice-markdown-italic)
      ("inline code" :text whisper-voice-markdown-code))
     ("sv"
      ("nytt avsnitt" . "\n\n## ")
      ("nytt underavsnitt" . "\n\n### ")
      ("ny punkt" . "\n- ")
      ("ny fotnot" :text whisper-voice-markdown-footnote)
      ("fetstil" :text whisper-voice-markdown-bold)
      ("kursiv" :text whisper-voice-markdown-italic)
      ("kod" :text whisper-voice-markdown-code)))
    (markdown-ts-mode
     ("en"
      ("new section" . "\n\n## ")
      ("new subsection" . "\n\n### ")
      ("new item" . "\n- ")
      ("new footnote" :text whisper-voice-markdown-footnote)
      ("bold" :text whisper-voice-markdown-bold)
      ("italic" :text whisper-voice-markdown-italic)
      ("inline code" :text whisper-voice-markdown-code))
     ("sv"
      ("nytt avsnitt" . "\n\n## ")
      ("nytt underavsnitt" . "\n\n### ")
      ("ny punkt" . "\n- ")
      ("ny fotnot" :text whisper-voice-markdown-footnote)
      ("fetstil" :text whisper-voice-markdown-bold)
      ("kursiv" :text whisper-voice-markdown-italic)
      ("kod" :text whisper-voice-markdown-code))))
  "Phrases to say in some major modes, for each language, and what they do.
For each mode, this is as `whisper-voice-commands', which still applies for
other phrases.  Modes that are derived from a mode have its phrases too, but
their own take precedence.

The mode is that of the buffer where recording was started."
  :type '(alist :key-type (symbol :tag "Major mode")
                :value-type
                (alist :key-type (choice (const :tag "Any language" t) string)
                       :value-type (alist :key-type (string :tag "Phrase")
                                          :value-type (choice (string :tag "Insert")
                                                              (function :tag "Command")
                                                              (list :tag "Command with text"
                                                                    (const :format "" :text)
                                                                    function)))))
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

(defcustom whisper-voice-live-commands '(save-buffer undo)
  "Commands that are safe to run at once while dictating.
With `whisper-live-preview', they run as soon as `whisper-voice-mark' has been
used both before and after their phrases, and the text before them is inserted
first.  Other commands run when `whisper-live-preview-split' splits the text, or
when recording stops.

These also wait if that is nil, or if they are in
`whisper-voice-confirm-commands'."
  :type '(repeat function)
  :group 'whisper)

(defcustom whisper-voice-mark-seconds 5
  "Longest time between the two uses of `whisper-voice-mark' for a phrase.
After this, using it again instead marks the start of another phrase."
  :type 'number
  :group 'whisper)

(defcustom whisper-voice-mark-text-seconds 30
  "As `whisper-voice-mark-seconds', for phrases that are followed by text.
This needs `whisper-live-preview', for the phrase to be recognized in time."
  :type 'number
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

(defun whisper-voice--modes ()
  "Return the major mode where recording was started and those it derives from.
The closest ones are first."
  (let* ((buffer (and whisper--session (whisper--session-buffer whisper--session)))
         (mode (buffer-local-value 'major-mode
                                   (if (buffer-live-p buffer) buffer (current-buffer)))))
    (if (fboundp 'derived-mode-all-parents)
        (derived-mode-all-parents mode)
      (cl-loop while mode collect mode
               do (setq mode (get mode 'derived-mode-parent))))))

(defun whisper-voice--phrases ()
  "Return an alist of normalized phrases and what they do.
If a phrase is there more than once, the first one counts."
  (cl-loop for (phrase . action)
           in (apply #'append
                     (append (cl-loop for mode in (whisper-voice--modes)
                                      append (whisper-voice--for-language
                                              (alist-get mode whisper-voice-mode-commands)))
                             (whisper-voice--for-language whisper-voice-commands)))
           for normalized = (whisper-voice--normalize phrase)
           unless (string-empty-p normalized)
           collect (cons normalized action)))

;;;; Running

(cl-defstruct whisper-voice--unsure
  "A marked phrase that is only close to one of `whisper-voice-commands'."
  (heard nil :documentation "What was heard.")
  (phrase nil :documentation "The closest phrase, and what it does."))

(cl-defstruct whisper-voice--call
  "A function to call with what was said after a phrase."
  (function nil :documentation "The function.")
  (phrase nil :documentation "The phrase.")
  (text nil :documentation "What was said after it.")
  (heard nil :documentation "All that was heard."))

(defun whisper-voice--resolve (phrase text heard)
  "Return PHRASE, a cons of that and what it does, for when TEXT is after it.
HEARD is all that was heard.  Only what it does can be different."
  (pcase phrase
    (`(,name :text ,function)
     (cons name (make-whisper-voice--call
                 :function function :phrase name :heard heard
                 :text (string-trim (replace-regexp-in-string "[[:space:]]+" " " text)))))
    (_ phrase)))

(defun whisper-voice--heard (action)
  "Return what was heard for ACTION, if that is not to be lost."
  (cond ((whisper-voice--unsure-p action) (whisper-voice--unsure-heard action))
        ((whisper-voice--call-p action) (whisper-voice--call-heard action))))

(defun whisper-voice--terminal-p ()
  "Return non-nil if the text in the current buffer is not its own."
  (memq major-mode '(ghostel-mode vterm-mode eat-mode exwm-mode)))

(defun whisper-voice--name (command)
  "Return the name of COMMAND for messages."
  (cond ((whisper-voice--call-p command)
         (whisper-voice--name (whisper-voice--call-function command)))
        ((whisper-voice--unsure-p command)
         (whisper-voice--name (cdr (whisper-voice--unsure-phrase command))))
        ((stringp command) (format "%S" command))
        ((symbolp command) (symbol-name command))
        (t "unnamed command")))

(defun whisper-voice--describe (action)
  "Return a description of ACTION for messages."
  (if (stringp action)
      (let ((print-escape-newlines t))
        (format "insert %S" action))
    (format "run %s" (whisper-voice--name action))))

(defun whisper-voice--act (action)
  "Run ACTION, or insert it if it is a string, in the selected window.
Return nil if the user declines."
  (set-buffer (window-buffer (selected-window)))
  (undo-boundary)
  (cond
   ((stringp action) (whisper--insert-text action) t)
   ((whisper-voice--unsure-p action) (whisper-voice--ask action))
   ((whisper-voice--call-p action) (whisper-voice--call action))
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

(defun whisper-voice--call (call)
  "Call the function in CALL, a `whisper-voice--call', with its text.
Return nil if there is none, or if the user declines."
  (let ((function (whisper-voice--call-function call))
        (text (whisper-voice--call-text call)))
    (cond
     ((string-empty-p text)
      (message "Nothing was said after \"%s\"" (whisper-voice--call-phrase call))
      nil)
     ((and (memq function whisper-voice-confirm-commands)
           (not (y-or-n-p (format "Run %s? " (whisper-voice--name function)))))
      (whisper--insert-text (concat (whisper-voice--call-heard call) " "))
      nil)
     (t
      (message "Voice command: %s" (whisper-voice--name function))
      (funcall function text)
      (undo-boundary)
      t))))

(defun whisper-voice--ask-p (heard phrase)
  "Ask if HEARD is supposed to be PHRASE, a cons of that and what it does."
  (y-or-n-p (format "Heard \"%s\".  Did you mean \"%s\" (%s)? "
                    heard (car phrase) (whisper-voice--describe (cdr phrase)))))

(defun whisper-voice--ask (unsure)
  "Do what UNSURE, a `whisper-voice--unsure', says if the user agrees.
Otherwise insert what was heard, as it is what was said."
  (let ((heard (whisper-voice--unsure-heard unsure))
        (phrase (whisper-voice--unsure-phrase unsure)))
    (if (ignore-error quit (whisper-voice--ask-p heard phrase))
        (let ((action (cdr phrase)))
          (when (and (stringp action) (string-prefix-p "\n" action)
                     (not (whisper-voice--terminal-p)))
            (delete-horizontal-space t))
          (whisper-voice--act action))
      (whisper--insert-text (concat heard " "))
      nil)))

(defun whisper-voice--selected-p (buffer)
  "Non-nil if BUFFER is the one in the selected window."
  (eq buffer (window-buffer (selected-window))))

;;;; Commands for formatting

(defun whisper-voice--emphasize (marker text)
  "Insert TEXT between MARKERs, and a space.
Punctuation at the end of it is not between them."
  (string-match "[[:space:].,;:!?…]*\\'" text)
  (let ((end (match-beginning 0)))
    (insert (if (= end 0)
                text
              (concat marker (substring text 0 end) marker (substring text end)))
            " ")))

;;;; Commands for Org

(defvar whisper-voice--start nil
  "Marker for where the dictation that a command is in started, or nil.")

(defun whisper-voice--org-heading (change)
  "Insert an Org heading, CHANGE levels below that where dictation started.
Otherwise a heading after a subsection would be one too."
  (let ((level (org-get-valid-level
                (or (save-excursion
                      (when (and whisper-voice--start
                                 (eq (marker-buffer whisper-voice--start) (current-buffer)))
                        (goto-char whisper-voice--start))
                      (org-current-level))
                    1)
                change)))
    (org-insert-heading)
    (while (< (org-current-level) level)
      (org-do-demote))
    (while (> (org-current-level) level)
      (org-do-promote))))

(defun whisper-voice-org-section ()
  "Insert an Org heading of the same level as where dictation started."
  (interactive)
  (whisper-voice--org-heading 0))

(defun whisper-voice-org-subsection ()
  "Insert an Org heading one level below that where dictation started."
  (interactive)
  (whisper-voice--org-heading 1))

(defun whisper-voice-org-footnote (text)
  "Insert an Org footnote with TEXT, and stay after the reference to it."
  (delete-horizontal-space t)
  ;; At the start of a line, it would be a definition
  (when (bolp)
    (user-error "No text to add a footnote to"))
  (insert " ")
  (let ((after (point-marker))
        (org-footnote-auto-label t)
        (org-footnote-define-inline nil)
        (inhibit-message t))
    (backward-char)
    (save-excursion
      (org-footnote-new)
      (delete-horizontal-space)
      (insert " " text))
    (goto-char after)
    (set-marker after nil)))

(defun whisper-voice--org-block (type text)
  "Insert an Org block of TYPE with TEXT, and go to the line after it."
  (delete-horizontal-space t)
  (unless (bolp)
    (insert "\n"))
  (insert "#+begin_" type "\n"
          ;; Or it would be taken for a heading, for example
          (if (string-match-p "\\`\\(?:\\*+ \\|#\\+\\)" text) "," "")
          text "\n#+end_" type "\n"))

(defun whisper-voice-org-bold (text)
  "Insert TEXT as bold in Org."
  (whisper-voice--emphasize "*" text))

(defun whisper-voice-org-italic (text)
  "Insert TEXT as italic in Org."
  (whisper-voice--emphasize "/" text))

(defun whisper-voice-org-underline (text)
  "Insert TEXT as underlined in Org."
  (whisper-voice--emphasize "_" text))

(defun whisper-voice-org-verbatim (text)
  "Insert TEXT as verbatim in Org."
  (whisper-voice--emphasize "=" text))

(defun whisper-voice-org-code (text)
  "Insert TEXT as code in Org."
  (whisper-voice--emphasize "~" text))

(defun whisper-voice-org-quote (text)
  "Insert an Org quote block with TEXT."
  (whisper-voice--org-block "quote" text))

(defun whisper-voice-org-comment (text)
  "Insert an Org comment block with TEXT."
  (whisper-voice--org-block "comment" text))

;;;; Commands for Markdown

(defun whisper-voice-markdown-bold (text)
  "Insert TEXT as bold in Markdown."
  (whisper-voice--emphasize "**" text))

(defun whisper-voice-markdown-italic (text)
  "Insert TEXT as italic in Markdown."
  (whisper-voice--emphasize "*" text))

(defun whisper-voice-markdown-code (text)
  "Insert TEXT as code in Markdown."
  (whisper-voice--emphasize "`" text))

(defun whisper-voice-markdown-footnote (text)
  "Insert a Markdown footnote with TEXT, and stay after the reference to it."
  (delete-horizontal-space t)
  (when (bolp)
    (user-error "No text to add a footnote to"))
  (save-restriction
    (widen)
    (let ((number (save-excursion
                    (goto-char (point-min))
                    (1+ (cl-loop while (re-search-forward "\\[\\^\\([0-9]+\\)\\]" nil t)
                                 maximize (string-to-number (match-string 1)) into last
                                 finally return (or last 0))))))
      (insert (format "[^%d] " number))
      (save-excursion
        (goto-char (point-max))
        (let ((end (point)))
          (beginning-of-line)
          (skip-chars-backward "\n")
          (beginning-of-line)
          (let ((after-footnote (looking-at-p "\\[\\^[0-9]+\\]:")))
            (goto-char end)
            (unless (bolp)
              (insert "\n"))
            (unless (or after-footnote (looking-back "\n\n" (- (point) 2)))
              (insert "\n"))))
        (insert (format "[^%d]: %s\n" number text))))))

;;;; Only a phrase

(defconst whisper-voice--separator "[^[:alnum:]]+"
  "Regexp for what is between words.")

(defun whisper-voice--words-regexp (string)
  "Return a regexp for the words in STRING, with anything between them."
  (mapconcat #'regexp-quote (split-string (whisper-voice--normalize string))
             whisper-voice--separator))

(defun whisper-voice--closest (heard phrases)
  "Return the element of PHRASES that is almost what was HEARD, if any."
  (let (best best-distance)
    (dolist (phrase phrases best)
      (let ((distance (string-distance heard (car phrase))))
        (when (and (<= distance (max 1 (/ (length (car phrase)) 4)))
                   (or (not best) (< distance best-distance)))
          (setq best phrase
                best-distance distance))))))

(defun whisper-voice--before-text (text phrases)
  "Return the one of PHRASES that TEXT starts with, if it takes more text.
What it does is then to call its function with the rest."
  (let ((case-fold-search t))
    (cl-loop for phrase in phrases
             when (and (eq (car-safe (cdr phrase)) :text)
                       (string-match (concat "\\`[^[:alnum:]]*"
                                             (whisper-voice--words-regexp (car phrase))
                                             "\\(?:[^[:alnum:]]+\\|\\'\\)")
                                     text))
             return (whisper-voice--resolve phrase (substring text (match-end 0))
                                            (string-trim text)))))

(defun whisper-voice--run-phrase (text phrases buffer)
  "Do what the phrase TEXT in PHRASES says, if BUFFER is still selected."
  (let* ((heard (whisper-voice--normalize text))
         (exact (or (whisper-voice--before-text text phrases) (assoc heard phrases)))
         (match (or exact
                    (when-let* ((phrase (whisper-voice--closest heard phrases)))
                      (whisper-voice--resolve phrase "" (string-trim text))))))
    (cond
     ((not match)
      (message "No voice command for \"%s\"" (string-trim text)))
     ((not (whisper-voice--selected-p buffer))
      (when (whisper-voice--heard (cdr match))
        (whisper--rescue text))
      (message "Did not %s, as you have switched buffer" (whisper-voice--describe (cdr match))))
     ((or exact
          (whisper-voice--ask-p (string-trim text) match))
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
  (concat "\\b\\(?:"
          (mapconcat #'whisper-voice--words-regexp
                     (whisper-voice--for-language whisper-voice-triggers) "\\|")
          "\\)" whisper-voice--separator "\\("
          ;; Longest first, in case one is the start of another
          (mapconcat #'whisper-voice--words-regexp
                     (sort (mapcar #'car phrases)
                           (lambda (a b) (> (length a) (length b))))
                     "\\|")
          "\\)\\b[.,;:!?]*"))

(defun whisper-voice--sentence-end (text position)
  "Return the position after the sentence in TEXT that is at POSITION."
  (let ((case-fold-search nil))
    (if (string-match (concat "\\([.!?…]+[\"'”’»)]*\\)"
                              "\\(?:[[:space:]]+[^[:lower:][:space:]]\\|[[:space:]]*\\'\\)"
                              "\\|[。！？]+")
                      text position)
        (or (match-end 1) (match-end 0))
      (length text))))

(defun whisper-voice--triggered (text)
  "Return where there are phrases after a trigger word in TEXT.
This is a list of (START END ACTION)."
  (let ((phrases (whisper-voice--phrases))
        (case-fold-search t)
        (position 0)
        found)
    (when (and phrases (whisper-voice--for-language whisper-voice-triggers))
      (with-syntax-table (standard-syntax-table)
        (let ((regexp (whisper-voice--regexp phrases)))
          (while (string-match regexp text position)
            (let* ((start (match-beginning 0))
                   (after (match-end 0))
                   (phrase (assoc (save-match-data
                                    (whisper-voice--normalize (match-string 1 text)))
                                  phrases)))
              (setq position after)
              (when (eq (car-safe (cdr phrase)) :text)
                (setq position (min (whisper-voice--sentence-end text after)
                                    ;; The next phrase
                                    (if (string-match regexp text after)
                                        (match-beginning 0)
                                      (length text)))
                      phrase (whisper-voice--resolve
                              phrase (substring text after position)
                              (string-trim (substring text start position)))))
              (push (list start position (cdr phrase)) found))))))
    (nreverse found)))

(defun whisper-voice--marked (text)
  "Return where `whisper-voice--find-marked' found phrases in TEXT.
This is as from `whisper-voice--triggered'."
  (let ((position 0)
        found)
    (while (setq position (text-property-not-all position (length text)
                                                 'whisper-voice-mark nil text))
      (let ((mark (get-text-property position 'whisper-voice-mark text))
            (end (next-single-property-change position 'whisper-voice-mark text (length text))))
        ;; Hooks may have replaced the space between the words
        (if (eq mark (nth 2 (car found)))
            (setf (nth 1 (car found)) end)
          (push (list position end mark) found))
        (setq position end)))
    (mapcar (pcase-lambda (`(,start ,end (,action))) (list start end action))
            (nreverse found))))

(defun whisper-voice--split (text)
  "Split TEXT into a list of strings to insert and commands to run.
Phrases that insert something are already replaced."
  (let* ((triggered (whisper-voice--triggered text))
         (marked (cl-remove-if (pcase-lambda (`(,start ,end ,_))
                                 (cl-some (pcase-lambda (`(,other-start ,other-end ,_))
                                            (and (< start other-end) (< other-start end)))
                                          triggered))
                               (whisper-voice--marked text)))
         (position 0)
         (pieces (list "")))
    (cl-flet ((add (string)
                (if (stringp (car pieces))
                    (setcar pieces (concat (car pieces) string))
                  (push string pieces))))
      (pcase-dolist (`(,start ,end ,action)
                     (sort (append triggered marked) (lambda (a b) (< (car a) (car b)))))
        (let ((before (substring text (min position start) start))
              (string-p (stringp action)))
          (add (if (and string-p (string-prefix-p "\n" action))
                   (string-trim-right before)
                 before))
          (if string-p (add action) (push action pieces))
          ;; No space first on a line, or doubled by leaving out a command
          (setq position (if (or (not string-p) (string-match-p "[[:space:]]\\'" action))
                             (string-match "[^ \t\n]\\|\\'" text end)
                           end))))
      (add (substring text position)))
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
          ;; For no space to be added after what ends with one, or a new line
          (when (and (not (whisper-voice--terminal-p))
                     (memq (char-before) '(?\s ?\n)))
            (setf (whisper--session-inserted whisper--session) (string (char-before))))
          (when whisper--live
            (move-overlay (whisper--live-overlay whisper--live) (point) (point))))))))

(defun whisper-voice--strings (pieces)
  "Return the strings in PIECES as one, with what was heard of some others."
  (mapconcat (lambda (piece)
               (cond ((stringp piece) piece)
                     ((whisper-voice--heard piece)
                      (concat (whisper-voice--heard piece) " "))
                     (t "")))
             pieces ""))

(defun whisper-voice--go-to (marker)
  "Go to MARKER, also if the buffer is narrowed to somewhere else."
  (unless (<= (point-min) marker (point-max))
    (widen))
  (goto-char marker))

(defun whisper-voice--perform (pieces marker &optional start)
  "Insert the strings and run the commands in PIECES, starting at MARKER.
START is a marker for where the whole dictation started."
  (let ((buffer (marker-buffer marker))
        (whisper-voice--start start))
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
               (when (whisper-voice--heard piece)
                 (whisper--rescue (whisper-voice--heard piece)))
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
    (set-marker marker nil)
    (when start
      (set-marker start nil))))

;;;###autoload
(defun whisper-voice-dictated (text)
  "Insert TEXT, doing what phrases after a trigger word in it say.
See `whisper-voice-commands' and `whisper-voice-triggers'.  This is for use as
`whisper-text-function'.  If any commands are run, the cursor stays where they
and the text leave it, whatever `whisper-return-cursor' is."
  (let ((pieces (whisper-voice--split text)))
    (if (stringp (car pieces))
        (setq pieces (cons (whisper--separate (car pieces)) (cdr pieces)))
      ;; As it would be if the text before was in PIECES too
      (when-let* ((next (cl-find-if #'stringp pieces))
                  ((string-prefix-p " " (whisper--separate next))))
        (push " " pieces)))
    (if (cl-every #'stringp pieces)
        (whisper--insert-at-marker (apply #'concat pieces))
      (setf (whisper--session-inserted whisper--session)
            (or (car (last (cl-remove-if-not #'stringp pieces)))
                (whisper--session-inserted whisper--session)
                ""))
      (run-at-time 0 nil #'whisper-voice--perform pieces
                   (copy-marker (whisper--session-end-marker whisper--session))
                   ;; The session may have ended by then
                   (copy-marker (whisper--session-marker whisper--session))))))

(defun whisper-voice--splittable-p (text)
  "Return nil if TEXT ends with a trigger word, with the phrase still to come.
Also if it ends with a phrase where the text after it is still to come."
  (let ((words (split-string (whisper-voice--normalize text)))
        (last (car (last (whisper-voice--split text)))))
    (not (or (member (car (last words))
                     (mapcar #'whisper-voice--normalize
                             (whisper-voice--for-language whisper-voice-triggers)))
             (and (whisper-voice--call-p last)
                  (string-empty-p (whisper-voice--call-text last)))))))

;; Insert text during recording with `whisper-live-preview'
(put 'whisper-voice-dictated 'whisper-incremental #'whisper-voice--splittable-p)

;;;; Marking phrases while dictating

(cl-defstruct whisper-voice--word
  "A word in a transcribed text."
  (text nil :documentation "The word in lower case.")
  (start nil :documentation "Position in the text.")
  (end nil :documentation "Position after it.")
  (from nil :documentation "Time when it starts.")
  (to nil :documentation "Time when it ends."))

(defun whisper-voice--words (text segments offset)
  "Return a vector of the words in TEXT, with times from SEGMENTS plus OFFSET.
If there are only times for whole segments, those of words are estimated."
  (let ((case-fold-search nil)
        (position 0)
        (time offset)
        units words)
    (seq-doseq (unit (whisper--timed-units segments))
      (let* ((part (string-trim (or (gethash "word" unit) (gethash "text" unit) "")))
             (from (gethash "start" unit))
             (to (gethash "end" unit))
             (start (and (not (string-empty-p part)) (numberp from) (numberp to)
                         (string-match (regexp-quote part) text position))))
        ;; Not much later, which would be another place with the same word
        (when (and start (< (- start position) 20))
          (setq position (+ start (length part)))
          (push (list start position (+ offset from) (+ offset to)) units))))
    (setq units (nreverse units)
          position 0)
    (cl-flet ((at (unit position)
                (pcase-let ((`(,start ,end ,from ,to) unit))
                  (+ from (* (- to from) (/ (float (- position start)) (- end start)))))))
      (while (string-match "[[:alnum:]]+" text position)
        (let ((start (match-beginning 0))
              (end (match-end 0)))
          ;; Words can have several units, and units several words
          (while (and units (<= (nth 1 (car units)) start))
            (pop units))
          (let* ((inside (cl-loop for unit in units
                                  while (< (car unit) end) collect unit))
                 (last (car (last inside)))
                 (from (if inside (at (car inside) (max start (caar inside))) time)))
            (setq time (if inside (at last (min end (nth 1 last))) time))
            (push (make-whisper-voice--word :text (downcase (substring text start end))
                                            :start start :end end :from from :to time)
                  words))
          (setq position end))))
    (vconcat (nreverse words))))

(defun whisper-voice--between-p (word mark)
  "Return non-nil if WORD was said between the start and end of MARK."
  (< (car mark)
     (/ (+ (whisper-voice--word-from word) (whisper-voice--word-to word)) 2.0)
     (cdr mark)))

(defun whisper-voice--between (words mark first)
  "Return the indexes of the WORDS from FIRST that were said in MARK."
  (when (cdr mark)
    (cl-loop for n from first below (length words)
             when (whisper-voice--between-p (aref words n) mark)
             collect n)))

(defun whisper-voice--candidates (words phrases mark first)
  "Return what in WORDS could be what MARK is for, as a list of (START . END).
These are indexes in WORDS.  Each has as many words as one of PHRASES, and
starts at FIRST or later."
  (pcase-let* ((`(,from . ,to) mark)
               (next (or (cl-position-if (lambda (word) (>= (whisper-voice--word-from word)
                                                            (- from 0.1)))
                                         words :start first)
                         (length words)))
               (between (whisper-voice--between words mark first))
               (lengths (seq-uniq (mapcar (lambda (phrase) (length (split-string (car phrase))))
                                          phrases))))
    ;; Some models give times up to a second too early, but then for all of the
    ;; phrase, which also seems to last longer.  So it is enough that it
    ;; overlaps what was marked.
    (cl-loop for start from first below (length words)
             append (cl-loop for length in lengths
                             for end = (+ start length)
                             when (and (<= end (length words))
                                       (> (whisper-voice--word-to (aref words (1- end))) from)
                                       (if to
                                           (cl-some (lambda (n) (< (1- start) n end)) between)
                                         (<= start next)))
                             collect (cons start end)))))

(defun whisper-voice--text-end (words text mark first)
  "Return the index in WORDS after the text that belongs to a phrase in MARK.
WORDS are those in TEXT, and FIRST is the index after the phrase."
  (if (not (cdr mark))
      (let ((end (whisper-voice--sentence-end
                  text (whisper-voice--after-word text (aref words (1- first))))))
        (or (cl-position-if (lambda (word) (>= (whisper-voice--word-start word) end))
                            words :start first)
            (length words)))
    (let* ((last (car (last (whisper-voice--between words mark first))))
           (end (if last (1+ last) first)))
      (if (not last)
          first
        ;; Some models give too early times, so that words said after the mark
        ;; seem to be before it.  So prefer the end of a sentence just before.
        (or (cl-loop for n in (list end (1- end) (- end 2))
                     when (and (< first n) (<= n (length words))
                               (string-match-p "\\`[.!?…。！？]"
                                               (substring text (whisper-voice--word-end
                                                                (aref words (1- n))))))
                     return n)
            end)))))

(defun whisper-voice--find-phrase (words text mark first)
  "Find the phrase in WORDS that MARK is for, at index FIRST or later.
WORDS are those in TEXT.  MARK is a cons of the times where it starts and ends,
or nil instead of the latter.  Return a list of the indexes in WORDS where the
phrase, and any text belonging to it, starts and ends and what to do, or nil if
there is none."
  (let* ((phrases (whisper-voice--phrases))
         (between (whisper-voice--between words mark first))
         best best-score)
    (pcase-dolist (`(,start . ,end) (whisper-voice--candidates words phrases mark first))
      (let* ((heard (mapconcat #'whisper-voice--word-text (seq-subseq words start end) " "))
             (exact (assoc heard phrases))
             ;; Only ask when it is clear what was meant as a phrase
             (phrase (or exact (and (cdr mark) (whisper-voice--closest heard phrases))))
             (takes-text (eq (car-safe (cdr phrase)) :text))
             (score (and phrase
                         (list (string-distance heard (car phrase))
                               (abs (- (whisper-voice--word-from (aref words start)) (car mark)))
                               (- start end)))))
        (when (and phrase
                   ;; Not only a part of what was said
                   (<= (cl-count-if (lambda (n) (or (< n start) (and (>= n end) (not takes-text))))
                                    between)
                       2)
                   (or (not best)
                       (cl-loop for a in score for b in best-score
                                unless (= a b) return (< a b))))
          (setq best-score score
                best (list start end phrase exact)))))
    (pcase best
      (`(,start ,end ,phrase ,exact)
       (when (eq (car-safe (cdr phrase)) :text)
         (let ((last (whisper-voice--text-end words text mark end)))
           (setq phrase (whisper-voice--resolve
                         phrase
                         (substring text
                                    (whisper-voice--after-word text (aref words (1- end)))
                                    (whisper-voice--after-word text (aref words (1- last))))
                         (substring text
                                    (whisper-voice--word-start (aref words start))
                                    (whisper-voice--after-word text (aref words (1- last)))))
                 end last)))
       (list start end (if exact (cdr phrase)
                         (make-whisper-voice--unsure :phrase phrase)))))))

(defvar whisper-voice--text-mark nil
  "The last mark that is for a phrase followed by text, if that is known.")

(defun whisper-voice--open-mark ()
  "Return the last mark if using `whisper-voice-mark' now would end it."
  (when-let* (((whisper-recording-p))
              (mark (and whisper--session (car (whisper--session-marks whisper--session)))))
    (and (not (cdr mark))
         (<= (- (whisper--recorded-seconds) (car mark))
             (if (eq mark whisper-voice--text-mark)
                 (max whisper-voice-mark-seconds whisper-voice-mark-text-seconds)
               whisper-voice-mark-seconds))
         mark)))

(defun whisper-voice--find-marked (text segments offset &optional split)
  "Add the property `whisper-voice-mark' to the phrases marked in TEXT.
SEGMENTS, OFFSET, SPLIT and the value are as for the function in
`whisper--session-marks-function'.  The property is a list of what to do."
  (let ((words (whisper-voice--words text segments offset)))
    (if (eq split 'preview)
        (whisper-voice--find-live text words offset)
      (whisper-voice--find-final text words offset split))))

(defun whisper-voice--after-word (text word)
  "Return the position in TEXT after WORD and any punctuation."
  (string-match "[.,;:!?…]*[\"'”’»)]*" text (whisper-voice--word-end word))
  (match-end 0))

(defun whisper-voice--put-mark (text words start end action)
  "Mark the words from START to END of WORDS in TEXT as meaning ACTION.
Return the position after them and any punctuation."
  (let ((from (whisper-voice--word-start (aref words start)))
        (to (whisper-voice--after-word text (aref words (1- end)))))
    (when (whisper-voice--unsure-p action)
      (setf (whisper-voice--unsure-heard action) (substring text from to)))
    (put-text-property from to 'whisper-voice-mark (list action) text)
    to))

(defun whisper-voice--find-live (text words offset)
  "Mark phrases in TEXT, which has WORDS and starts at OFFSET, for a preview.
Return the position and time after the first of `whisper-voice-live-commands',
if it is certain that nothing else was said before its end."
  (let ((first 0)
        now)
    (dolist (mark (reverse (whisper--session-marks whisper--session)) now)
      (pcase (whisper-voice--find-phrase words text mark first)
        (`(,start ,end ,action)
         (setq first end)
         (let ((position (whisper-voice--put-mark text words start end action))
               (command (if (whisper-voice--call-p action)
                            (whisper-voice--call-function action)
                          action)))
           (when (and (not (cdr mark)) (whisper-voice--call-p action))
             (setq whisper-voice--text-mark mark))
           (when (and (not now)
                      (cdr mark)
                      (memq command whisper-voice-live-commands)
                      (not (memq command whisper-voice-confirm-commands))
                      (not (cl-some (lambda (word) (whisper-voice--between-p word mark))
                                    (seq-subseq words end))))
             (setq now (cons position (- (cdr mark) offset))))))))))

(defun whisper-voice--find-final (text words offset split)
  "Mark phrases in TEXT, which has WORDS and starts at OFFSET.
SPLIT and the value are as for `whisper-voice--find-marked'."
  (let ((split-position (if split (car split) (length text)))
        (split-time (and split (+ offset (cdr split))))
        (first 0)
        (ok (not (and split (whisper-voice--open-mark))))
        found missing remaining)
    (dolist (mark (reverse (whisper--session-marks whisper--session)))
      (pcase (whisper-voice--find-phrase words text mark first)
        (`(,start ,end ,action)
         (let ((from (whisper-voice--word-start (aref words start)))
               (to (whisper-voice--word-end (aref words (1- end))))
               (phrase (list start end action)))
           (setq first end)
           (cond ((<= to split-position) (push phrase found))
                 ;; Still shown in the preview
                 ((>= from split-position) (push phrase found) (push mark remaining))
                 (t (setq ok nil)))))
        ;; What comes after it may not have been said yet
        ((guard (and split
                     (or (>= (or (cdr mark) (car mark)) split-time)
                         (not (cl-some (lambda (word)
                                         (and (>= (whisper-voice--word-from word) (car mark))
                                              (<= (whisper-voice--word-end word) split-position)))
                                       words)))))
         (push mark remaining))
        (_ (push mark missing))))
    (when ok
      (setf (whisper--session-marks whisper--session) remaining)
      (pcase-dolist (`(,start ,end ,action) found)
        (whisper-voice--put-mark text words start end action))
      (when missing
        (message (if (cl-every (lambda (word) (= (whisper-voice--word-to word) offset)) words)
                     "No voice command, as the server did not say when words were said"
                   "No voice command where you marked one, so what you said is kept as text"))))
    ok))

(defun whisper-voice--dictated-marks (text)
  "Insert TEXT, doing what marked phrases but not trigger words say."
  (let ((whisper-voice-triggers nil))
    (whisper-voice-dictated text)))

(put 'whisper-voice--dictated-marks 'whisper-incremental (lambda (_text) t))

(defun whisper-voice--preview (text)
  "Return how to show TEXT in a preview, with what phrases in it insert.
Commands are shown as their names."
  (replace-regexp-in-string
   "[ \t]+\\(\n\\|\\'\\)" "\\1"
   (mapconcat (lambda (piece)
                (cond ((stringp piece) piece)
                      ((whisper-voice--unsure-p piece)
                       (concat (whisper-voice--unsure-heard piece) " "))
                      ((whisper-voice--call-p piece)
                       (format "[%s: %s] " (whisper-voice--call-phrase piece)
                               (whisper-voice--call-text piece)))
                      (t (format "[%s] " (whisper-voice--name piece)))))
              (whisper-voice--split text) "")))

(defun whisper-voice--preview-marks (text)
  "As `whisper-voice--preview' for TEXT, but without looking for trigger words."
  (let ((whisper-voice-triggers nil))
    (whisper-voice--preview text)))

(put 'whisper-voice-dictated 'whisper-preview #'whisper-voice--preview)
(put 'whisper-voice--dictated-marks 'whisper-preview #'whisper-voice--preview-marks)

(defvar whisper-voice--indicator
  '(:eval (when (whisper-voice--open-mark)
            (propertize "[Command] " 'face 'font-lock-warning-face)))
  "What to show in the mode line after the start of a phrase has been marked.")

(defun whisper-voice--show-mark ()
  "Show or hide `whisper-voice--indicator'."
  (setq global-mode-string (remove whisper-voice--indicator global-mode-string))
  (when (and whisper-show-progress-in-mode-line (whisper-voice--open-mark))
    (setq global-mode-string (append global-mode-string (list whisper-voice--indicator)))
    (run-at-time (+ whisper-voice-mark-seconds 0.2) nil #'whisper-voice--show-mark))
  (force-mode-line-update t))

;;;###autoload
(defun whisper-voice-mark ()
  "Mark where a phrase in `whisper-voice-commands' starts, while dictating.
Use this, say the phrase and go on dictating.  Use it again directly after the
phrase, within `whisper-voice-mark-seconds', to also mark where it ends.  All
that is said between is then taken to be a phrase, and if it is only close to
one, you are asked about it.  What is not a phrase is inserted as usual.

For phrases that are followed by text, such as \"new footnote\", all until the
second use is that text, or else the rest of the sentence.  With
`whisper-live-preview', you then have `whisper-voice-mark-text-seconds'.

With `whisper-live-preview', the preview shows what phrases insert.  Those in
`whisper-voice-live-commands' run as soon as their end is marked, and others
when the text before them is inserted.  Pause a little when
using this, so that it is not in the middle of a word.  The server needs to
support times for words or segments, see `whisper-segment-timestamps'.

When not recording, this is the same as `whisper-voice-run'."
  (interactive)
  (let ((function (and whisper--session (whisper--session-text-function whisper--session))))
    (cond
     ((or (not (whisper-recording-p)) (eq function #'whisper-voice--command-spoken))
      (whisper-voice-run))
     ((not whisper-server-mode)
      (user-error "Marking phrases needs a server, see `whisper-server-mode'"))
     ((not (or (memq function '(whisper-voice-dictated whisper-voice--dictated-marks))
               (and (not function)
                    (marker-buffer (whisper--session-end-marker whisper--session)))))
      (user-error "Phrases can only be marked when the text is to be inserted at point"))
     (t
      (let ((mark (whisper-voice--open-mark))
            (time (whisper--recorded-seconds)))
        (if mark
            (setcdr mark time)
          (push (cons time nil) (whisper--session-marks whisper--session)))
        (setf (whisper--session-marks-function whisper--session) #'whisper-voice--find-marked)
        (unless function
          (setf (whisper--session-text-function whisper--session)
                #'whisper-voice--dictated-marks))
        (whisper-voice--show-mark)
        (message (if mark "Voice command ends" "Voice command starts")))))))

(provide 'whisper-voice)
;;; whisper-voice.el ends here
