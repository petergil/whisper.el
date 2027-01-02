;;; whisper-segments.el --- Times in transcribed text  -*- lexical-binding: t; -*-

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

;; Part of whisper.el, which loads this.  Servers can say when segments of the
;; text, and sometimes its words, were said.  This finds them in the text, to know
;; where it can be split, where paragraphs end and when each part was said.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

;; From whisper.el, which cannot be required here as it requires this
(declare-function whisper--session-buffer "whisper" (session) t)
(declare-function whisper--session-marks "whisper" (session) t)
(declare-function whisper--terminal-p "whisper" (&optional buffer))
(defvar whisper--session)
(defvar whisper-paragraph-pause)

(defun whisper--timed-units (segments)
  "Return a list of the words in SEGMENTS, or segments if they have no words."
  (cl-loop for segment across (or segments [])
           for words = (gethash "words" segment)
           append (if (and (vectorp words) (> (length words) 0))
                      (append words nil)
                    (list segment))))

(defun whisper--locate-units (text units)
  "Find UNITS, words or segments from a server's response, in TEXT.
Return a list with (UNIT START END) for each, where the last two are positions
in TEXT, or nil if it is not there."
  (let ((case-fold-search nil)
        (position 0)
        (skipped 0))
    (mapcar (lambda (unit)
              (let* ((part (string-trim (or (gethash "word" unit) (gethash "text" unit) "")))
                     (start (and (not (string-empty-p part))
                                 (string-match (regexp-quote part) text position))))
                ;; Not much later than after those that were not found, as that
                ;; would be another place with the same word
                (if (and start (< (- start position skipped) 20))
                    (progn
                      (setq position (+ start (length part))
                            skipped 0)
                      (list unit start position))
                  (cl-incf skipped (1+ (length part)))
                  (list unit nil nil))))
            units)))

(defun whisper--sentence-ends (text segments)
  "Return where there are sentences with another after them in TEXT.
SEGMENTS are from the server's response.  The value is a list of the position
after each sentence, the time when it ended and the time when the next started."
  (let ((case-fold-search nil))
    (cl-loop
     for ((unit _ position) (next)) on (whisper--locate-units
                                        text (whisper--timed-units segments))
     when (and position next
               (string-match-p "[.!?…。！？][]\"'”’»)]*\\'" (substring text 0 position))
               (string-match "[[:space:]]*\\([^[:space:]]\\)" text position)
               (or (> (match-beginning 1) position)
                   (string-match-p "[。！？]\\'" (substring text 0 position)))
               ;; Lower case is after an abbreviation
               (let ((char (aref text (match-beginning 1))))
                 (= char (upcase char)))
               (numberp (gethash "end" unit))
               (numberp (gethash "start" next)))
     collect (list position (gethash "end" unit) (gethash "start" next)))))

(defun whisper--find-split (text segments seconds)
  "Find the last sentence in TEXT that has certainly ended.
SEGMENTS are from the server's response, for SECONDS of audio.  Return the
position in TEXT after the sentence and the time between it and the next, or
nil if there is none."
  (let (best)
    (pcase-dolist (`(,position ,end ,next-start) (whisper--sentence-ends text segments))
      (let ((middle (/ (+ end next-start) 2.0)))
        ;; The last words may still change when more is said
        (when (< 1 middle (- seconds 2))
          (setq best (cons position middle)))))
    best))

(defun whisper--add-timestamps (text segments offset &optional last)
  "Add the times in SEGMENTS, from a server's response, to TEXT as properties.
OFFSET is added to them, after limiting them to LAST if that is non-nil.
Segments that are not found in TEXT are ignored."
  (pcase-dolist (`(,segment ,start ,end) (whisper--locate-units text segments))
    (when start
      (add-text-properties start end
                           (cl-loop for (property key) in '((whisper-start "start")
                                                            (whisper-end "end"))
                                    for time = (gethash key segment)
                                    when (numberp time)
                                    append (list property
                                                 (+ offset (if last (min last time) time))))
                           text)))
  text)

(defconst whisper--unfinished-regexp
  (rx word-start (or "and" "or" "but" "then" "because" "och" "eller" "men" "sedan" "att")
      (+ (any ".!?…")) eos)
  "Regexp for the end of what is not a sentence, although a model may think so.")

(defun whisper--find-paragraphs (text segments offset)
  "Add the property `whisper-paragraph' where paragraphs in TEXT end.
It is on the last character before pauses of `whisper-paragraph-pause' in
SEGMENTS, from a server's response, which start at OFFSET."
  (when (and whisper-paragraph-pause
             (not (and whisper--session
                       (buffer-live-p (whisper--session-buffer whisper--session))
                       (whisper--terminal-p (whisper--session-buffer whisper--session)))))
    (let ((marks (and whisper--session
                      (flatten-tree (whisper--session-marks whisper--session))))
          (case-fold-search t))
      (pcase-dolist (`(,position ,end ,next-start) (whisper--sentence-ends text segments))
        (when (and (>= (- next-start end) whisper-paragraph-pause)
                   (not (string-match-p whisper--unfinished-regexp (substring text 0 position)))
                   ;; That pause was for something else
                   (not (cl-some (lambda (mark) (<= end (- mark offset) next-start)) marks)))
          (put-text-property (1- position) position 'whisper-paragraph t text))))))

(defun whisper--break-paragraphs (text)
  "Return TEXT with empty lines where `whisper--find-paragraphs' found them."
  (let ((position 0)
        (parts nil)
        end)
    (while (setq end (text-property-any position (length text) 'whisper-paragraph t text))
      (push (substring text position (1+ end)) parts)
      (push "\n\n" parts)
      (setq position (string-match "[^[:space:]]\\|\\'" text (1+ end))))
    (push (substring text position) parts)
    (let ((text (apply #'concat (nreverse parts))))
      (remove-text-properties 0 (length text) '(whisper-paragraph nil) text)
      text)))

(provide 'whisper-segments)
;;; whisper-segments.el ends here
