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
(require 'whisper-voice-commands)

(autoload 'whisper-voice-mark "whisper-voice-mark" nil t)

(defconst whisper-voice--commands-type
  '(alist :key-type (choice (const :tag "Any language" t) string)
          :value-type (alist :key-type (string :tag "Phrase")
                             :value-type (choice (string :tag "Insert")
                                                 (function :tag "Command")
                                                 (list :tag "Command with text"
                                                       (const :format "" :text)
                                                       function))))
  "Customization type of `whisper-voice-commands'.")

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
there.

Upper case and punctuation in phrases do not matter."
  :type whisper-voice--commands-type
  :group 'whisper)

(defconst whisper-voice--markdown-commands
  '(("en"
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
  "Default phrases in `whisper-voice-mode-commands' for Markdown.")

(defcustom whisper-voice-mode-commands
  `((org-mode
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
    ;; Not the same list, as adding a phrase can change it in place
    (markdown-mode . ,(copy-tree whisper-voice--markdown-commands))
    (markdown-ts-mode . ,(copy-tree whisper-voice--markdown-commands)))
  "Phrases to say in some major modes, for each language, and what they do.
For each mode, this is as `whisper-voice-commands', which still applies for
other phrases.  Modes that are derived from a mode have its phrases too, but
their own take precedence.

The mode is that of the buffer where recording was started."
  :type `(alist :key-type (symbol :tag "Major mode")
                :value-type ,whisper-voice--commands-type)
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

(cl-defstruct whisper-voice--spoken
  "What to do for a phrase, if that depends on what was heard."
  (heard nil :documentation "All that was heard, to not lose it.")
  (phrase nil :documentation "The phrase.")
  (action nil :documentation "A string to insert, or a command or function.")
  (text nil :documentation "What to call the function with, or nil for a command.")
  (unsure nil :documentation "Non-nil if what was heard is only close to the phrase."))

(defun whisper-voice--takes-text-p (phrase)
  "Return non-nil if PHRASE, a cons of that and what it does, takes more text."
  (eq (car-safe (cdr phrase)) :text))

(defun whisper-voice--resolve (phrase text heard &optional unsure)
  "Return what to do for PHRASE, a cons of that and what it does.
TEXT is what was said after it, and HEARD all that was heard.  UNSURE is non-nil
if the phrase is only close to what was heard."
  (let ((takes-text (whisper-voice--takes-text-p phrase)))
    (if (or takes-text unsure)
        (make-whisper-voice--spoken
         :heard heard :phrase (car phrase) :unsure unsure
         :action (if takes-text (nth 2 phrase) (cdr phrase))
         :text (and takes-text
                    (string-trim (replace-regexp-in-string "[[:space:]]+" " " text))))
      (cdr phrase))))

(defun whisper-voice--name (action)
  "Return the name of the command in ACTION for messages."
  (cond ((whisper-voice--spoken-p action)
         (whisper-voice--name (whisper-voice--spoken-action action)))
        ((stringp action) (format "%S" action))
        ((symbolp action) (symbol-name action))
        (t "unnamed command")))

(defun whisper-voice--describe (action)
  "Return a description of ACTION for messages."
  (if (stringp action)
      (let ((print-escape-newlines t))
        (format "insert %S" action))
    (format "run %s" (whisper-voice--name action))))

(defun whisper-voice--confirmed-p (command)
  "Return nil if the user has to agree to run COMMAND, and does not."
  (or (not (memq command whisper-voice-confirm-commands))
      (y-or-n-p (format "Run %s? " (whisper-voice--name command)))))

(defun whisper-voice--act (action)
  "Run ACTION, or insert it if it is a string, in the selected window.
Return nil if the user declines."
  (set-buffer (window-buffer (selected-window)))
  (undo-boundary)
  (cond
   ((stringp action) (whisper--insert-text action) t)
   ((whisper-voice--spoken-p action) (whisper-voice--act-spoken action))
   ((whisper-voice--confirmed-p action)
    ;; First, for messages from the command itself to stay visible
    (message "Voice command: %s" (whisper-voice--name action))
    (setq this-command action)
    (command-execute action 'record)
    (undo-boundary)
    t)))

(defun whisper-voice--act-spoken (spoken)
  "Do what SPOKEN, a `whisper-voice--spoken', says.
If the user declines, insert what was heard, as it is what was said."
  (let ((heard (whisper-voice--spoken-heard spoken))
        (phrase (whisper-voice--spoken-phrase spoken))
        (action (whisper-voice--spoken-action spoken))
        (text (whisper-voice--spoken-text spoken)))
    (cond
     ((and (whisper-voice--spoken-unsure spoken)
           (not (ignore-error quit (whisper-voice--ask-p heard phrase action))))
      (whisper--insert-text (concat heard " "))
      nil)
     ((not text)
      (when (and (stringp action) (string-prefix-p "\n" action)
                 (not (whisper--terminal-p)))
        (delete-horizontal-space t))
      (whisper-voice--act action))
     ((string-empty-p text)
      (message "Nothing was said after \"%s\"" phrase)
      nil)
     ((not (whisper-voice--confirmed-p action))
      (whisper--insert-text (concat heard " "))
      nil)
     (t
      (message "Voice command: %s" (whisper-voice--name action))
      (funcall action text)
      (undo-boundary)
      t))))

(defun whisper-voice--ask-p (heard phrase action)
  "Ask if HEARD is supposed to be PHRASE, which does ACTION."
  (y-or-n-p (format "Heard \"%s\".  Did you mean \"%s\" (%s)? "
                    heard phrase (whisper-voice--describe action))))

(defun whisper-voice--selected-p (buffer)
  "Non-nil if BUFFER is the one in the selected window."
  (eq buffer (window-buffer (selected-window))))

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
  "Return what to do if TEXT starts with one of PHRASES that takes more text."
  (let ((case-fold-search t))
    (cl-loop for phrase in phrases
             when (and (whisper-voice--takes-text-p phrase)
                       (string-match (concat "\\`[^[:alnum:]]*"
                                             (whisper-voice--words-regexp (car phrase))
                                             "\\(?:[^[:alnum:]]+\\|\\'\\)")
                                     text))
             return (whisper-voice--resolve phrase (substring text (match-end 0))
                                            (string-trim text)))))

(defun whisper-voice--run-phrase (text phrases buffer)
  "Do what the phrase TEXT in PHRASES says, if BUFFER is still selected."
  (let* ((heard (whisper-voice--normalize text))
         (text (string-trim text))
         (exact (or (whisper-voice--before-text text phrases)
                    (cdr (assoc heard phrases))))
         (closest (and (not exact) (whisper-voice--closest heard phrases)))
         (action (or exact (and closest (whisper-voice--resolve closest "" text)))))
    (cond
     ((not action)
      (message "No voice command for \"%s\"" text))
     ((not (whisper-voice--selected-p buffer))
      (when (whisper-voice--spoken-p action)
        (whisper--rescue text))
      (message "Did not %s, as you have switched buffer" (whisper-voice--describe action)))
     ((or exact (whisper-voice--ask-p text (car closest) action))
      (save-current-buffer (whisper-voice--act action))))))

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
              (when (whisper-voice--takes-text-p phrase)
                (setq position (min (whisper-voice--sentence-end text after)
                                    ;; The next phrase
                                    (if (string-match regexp text after)
                                        (match-beginning 0)
                                      (length text)))))
              (push (list start position
                          (whisper-voice--resolve
                           phrase (substring text after position)
                           (string-trim (substring text start position))))
                    found))))))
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
          (when (and (not (whisper--terminal-p))
                     (memq (char-before) '(?\s ?\n)))
            (setf (whisper--session-inserted whisper--session) (string (char-before))))
          (when whisper--live
            (move-overlay (whisper--live-overlay whisper--live) (point) (point))))))))

(defun whisper-voice--strings (pieces)
  "Return the strings in PIECES as one, with what was heard of some others."
  (mapconcat (lambda (piece)
               (cond ((stringp piece) piece)
                     ((whisper-voice--spoken-p piece)
                      (concat (whisper-voice--spoken-heard piece) " "))
                     (t "")))
             pieces ""))

(defun whisper-voice--rescue (text err)
  "Keep TEXT, which could not be inserted because of ERR."
  (whisper--rescue text)
  (message "%s.  The text is in %s" (error-message-string err) whisper--rescue-buffer-name))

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
                 (whisper-voice--rescue piece err)
               (when (whisper-voice--spoken-p piece)
                 (whisper--rescue (whisper-voice--spoken-heard piece)))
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
              (error (whisper-voice--rescue (whisper-voice--strings pieces) err)))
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
             (and (whisper-voice--spoken-p last)
                  (equal (whisper-voice--spoken-text last) ""))))))

;; Insert text during recording with `whisper-live-preview'
(put 'whisper-voice-dictated 'whisper-incremental #'whisper-voice--splittable-p)

(provide 'whisper-voice)
;;; whisper-voice.el ends here
