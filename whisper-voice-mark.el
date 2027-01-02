;;; whisper-voice-mark.el --- Mark voice commands with a key  -*- lexical-binding: t; -*-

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

;; While dictating, use `whisper-voice-mark' before a phrase in
;; `whisper-voice-commands', and optionally after it too.  The phrase is then
;; found with the times when words were said, from the server's response.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'whisper)
(require 'whisper-voice)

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
  (let ((units (cl-loop for (unit start end) in (whisper--locate-units
                                                 text (whisper--timed-units segments))
                        for from = (gethash "start" unit)
                        for to = (gethash "end" unit)
                        when (and start (numberp from) (numberp to))
                        collect (list start end (+ offset from) (+ offset to))))
        (position 0)
        (time offset)
        words)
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

(defun whisper-voice--best-candidate (words mark first)
  "Find the phrase in WORDS that MARK is for, at index FIRST or later.
MARK is a cons of the times where it starts and ends, or nil instead of the
latter.  Return a list of the indexes in WORDS where the phrase starts and ends,
the phrase with what it does, and if that is exactly what was heard.  Return nil
if there is none."
  (let ((phrases (whisper-voice--phrases))
        (between (whisper-voice--between words mark first))
        best best-score)
    (pcase-dolist (`(,start . ,end) (whisper-voice--candidates words phrases mark first))
      (let* ((heard (mapconcat #'whisper-voice--word-text (seq-subseq words start end) " "))
             (exact (assoc heard phrases))
             ;; Only ask when it is clear what was meant as a phrase
             (phrase (or exact (and (cdr mark) (whisper-voice--closest heard phrases))))
             (takes-text (whisper-voice--takes-text-p phrase))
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
                best (list start end phrase (and exact t))))))
    best))

(defun whisper-voice--find-phrase (words text mark first)
  "Find the phrase in WORDS that MARK is for, and any text belonging to it.
WORDS are those in TEXT, and MARK and FIRST are as for
`whisper-voice--best-candidate'.  Return a list of the indexes in WORDS where
all of it starts and ends and what to do, or nil if there is none."
  (pcase (whisper-voice--best-candidate words mark first)
    (`(,start ,end ,phrase ,exact)
     (let* ((last (if (whisper-voice--takes-text-p phrase)
                      (whisper-voice--text-end words text mark end)
                    end))
            (from (whisper-voice--word-start (aref words start)))
            (after (whisper-voice--after-word text (aref words (1- end))))
            (to (whisper-voice--after-word text (aref words (1- last)))))
       (list start last (whisper-voice--resolve phrase (substring text after to)
                                                (substring text from to) (not exact)))))))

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
               (command (cond ((not (whisper-voice--spoken-p action)) action)
                              ((not (whisper-voice--spoken-unsure action))
                               (whisper-voice--spoken-action action)))))
           ;; It is never an unsure one then
           (when (and (not (cdr mark)) (whisper-voice--spoken-p action))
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
                      ((not (whisper-voice--spoken-p piece))
                       (format "[%s] " (whisper-voice--name piece)))
                      ((whisper-voice--spoken-unsure piece)
                       (concat (whisper-voice--spoken-heard piece) " "))
                      (t
                       (format "[%s: %s] " (whisper-voice--spoken-phrase piece)
                               (whisper-voice--spoken-text piece)))))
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

(provide 'whisper-voice-mark)
;;; whisper-voice-mark.el ends here
