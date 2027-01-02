;;; whisper-voice-commands.el --- Voice commands for Org and Markdown  -*- lexical-binding: t; -*-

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

;; What the phrases in `whisper-voice-mode-commands' do.  Those that are followed
;; by text are functions with that as their argument.

;;; Code:

(require 'cl-lib)

(declare-function org-current-level "org" ())
(declare-function org-do-demote "org" ())
(declare-function org-do-promote "org" ())
(declare-function org-footnote-new "org-footnote" ())
(declare-function org-get-valid-level "org-macs" (level &optional change))
(declare-function org-insert-heading "org" (&optional arg invisible-ok level))
(defvar org-footnote-auto-label)
(defvar org-footnote-define-inline)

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

(provide 'whisper-voice-commands)
;;; whisper-voice-commands.el ends here
