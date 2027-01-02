;;; whisper-live.el --- Preview of dictated text while recording  -*- lexical-binding: t; -*-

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

;; Part of whisper.el, which loads this.  With `whisper-live-preview', what has
;; been recorded so far is transcribed over and over, and shown in an overlay.
;; Long recordings are split after sentences that have ended.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

;; From whisper.el, which cannot be required here as it requires this
(declare-function whisper--add-prefix "whisper" (text))
(declare-function whisper--add-timestamps "whisper" (text segments offset &optional last))
(declare-function whisper--break-paragraphs "whisper" (text))
(declare-function whisper--call-with-session-settings "whisper" (function))
(declare-function whisper--ensure-server "whisper" ())
(declare-function whisper--find-paragraphs "whisper" (text segments offset))
(declare-function whisper--incremental "whisper" ())
(declare-function whisper--insert-part "whisper" (text))
(declare-function whisper--join "whisper" (before after))
(declare-function whisper--modification-time "whisper" ())
(declare-function whisper--request "whisper" (file timestamps))
(declare-function whisper--separate "whisper" (text))
(declare-function whisper--session-buffer "whisper" (session) t)
(declare-function whisper--session-end-marker "whisper" (session) t)
(declare-function whisper--session-inserted "whisper" (session) t)
(declare-function whisper--session-marks "whisper" (session) t)
(declare-function whisper--session-marks-function "whisper" (session) t)
(declare-function whisper--session-text-function "whisper" (session) t)
(declare-function whisper--start-curl "whisper" (arguments headers &rest options))
(declare-function whisper--timestamps-p "whisper" ())
(declare-function whisper-recording-p "whisper" ())
(defvar whisper--ffmpeg-input-file)
(defvar whisper--session)
(defvar whisper--temp-file)
(defvar whisper-segment-timestamps)
(defvar whisper-server-mode)
(defvar whisper-translate)

(defcustom whisper-live-preview nil
  "Whether to show a preview of the text while recording.
What has been said so far is transcribed over and over, and shown where the
text will be inserted.  This keeps the server busy, and costs money for each
time if you pay for it.

This has no effect when `whisper-server-mode' is nil."
  :type 'boolean
  :group 'whisper)

(defcustom whisper-live-preview-interval 1
  "Least number of seconds between updates of the live preview.
They are less frequent if transcribing takes longer than this."
  :type 'number
  :group 'whisper)

(defcustom whisper-live-preview-split 25
  "Number of seconds after which to split recordings with a live preview.
The split is made after the last sentence that has ended.  Text before it is
inserted, and only what comes after is transcribed from then on, also when
recording stops.  This keeps long recordings fast.

`whisper-after-transcription-hook' then runs for each part of the text, but
`whisper-after-insert-hook' only once, at the end.  If the text is not to be
inserted where recording started, all of it is instead handled at the end.

If nil, recordings are never split.  Neither are they when translating, or if
the server does not say when words or segments were said."
  :type '(choice (const :tag "Never" nil) number)
  :group 'whisper)

(defface whisper-live-preview '((t :inherit shadow))
  "Face for the live preview."
  :group 'whisper)

(cl-defstruct whisper--live
  "State of the live preview of a recording."
  (timer nil :documentation "Timer for the next update.")
  (process nil :documentation "Process transcribing what to show next.")
  (overlay nil :documentation "Overlay showing the text.")
  (old-time nil :documentation "Modification time of the previous recording.")
  (file nil :documentation "File for the part of the audio to transcribe.")
  (offset 0 :documentation "Bytes of audio that TEXT is for.")
  (text "" :documentation "Final text that is not inserted until the end.")
  (no-split nil :documentation "Non-nil if the server refused to give times.")
  (loudness nil :documentation "How loud speech is, if there may be none left."))

(defvar whisper--live nil
  "The `whisper--live' of the current recording, until it is transcribed.")

;;;; Audio files

(defconst whisper--bytes-per-second 32000
  "Size of a second of recorded audio, which is 16 bit mono at 16 kHz.")

(defun whisper--read-audio (file offset)
  "Return the audio in the WAV file FILE after OFFSET bytes of it.
FILE may still be being written.  Return nil if it is not in the format that
`whisper--record-command' makes."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (when (file-exists-p file)
      (insert-file-contents-literally file nil 0 512))
    (let ((header (buffer-string)))
      (when (and (string-match "\\`RIFF\\(?:.\\|\n\\)\\{4\\}WAVEfmt " header)
                 (>= (length header) 36)
                 ;; PCM, 1 channel, 16000 Hz; and 16 bits
                 (equal (substring header 20 28) "\1\0\1\0\200\76\0\0")
                 (equal (substring header 34 36) "\20\0")
                 (string-match "data\\(?:.\\|\n\\)\\{4\\}" header 36))
        (let ((start (+ (match-end 0) offset)))
          (erase-buffer)
          (when (> (file-attribute-size (file-attributes file)) start)
            (insert-file-contents-literally file nil start))
          ;; Only whole samples
          (buffer-substring (point-min) (- (point-max) (% (buffer-size) 2))))))))

(defun whisper--write-audio (audio file)
  "Write AUDIO, as from `whisper--read-audio', to the WAV file FILE."
  (cl-flet ((bytes (count number)
              (apply #'unibyte-string
                     (cl-loop for i below count collect (logand 255 (ash number (* -8 i)))))))
    (let ((coding-system-for-write 'no-conversion))
      (with-file-modes #o600
        (write-region (concat "RIFF" (bytes 4 (+ 36 (length audio))) "WAVEfmt "
                              (bytes 4 16) (bytes 2 1) (bytes 2 1) (bytes 4 16000)
                              (bytes 4 whisper--bytes-per-second) (bytes 2 2) (bytes 2 16)
                              "data" (bytes 4 (length audio)) audio)
                      nil file nil 'silent)))))

(defun whisper--loudness (audio start step)
  "Return the average level of the 20 ms of AUDIO from the byte START.
Only look at the samples that are STEP bytes apart."
  (/ (cl-loop for i from start below (+ start 640) by step
              for sample = (+ (aref audio i) (ash (aref audio (1+ i)) 8))
              sum (if (> sample 32767) (- 65536 sample) sample))
     (/ 640.0 step)))

(defun whisper--loudnesses (audio)
  "Return a list of the `whisper--loudness' of each 20 ms of AUDIO."
  (cl-loop for start from 0 to (- (length audio) 640) by 640
           collect (whisper--loudness audio start 8)))

(defun whisper--speech-loudness (audio seconds)
  "Return how loud the speech in AUDIO is, just before SECONDS."
  (let* ((end (min (length audio) (* 640 (round (* seconds 50)))))
         (levels (sort (whisper--loudnesses (substring audio (max 0 (- end (* 640 250))) end))
                       #'>)))
    (nth (/ (length levels) 10) levels)))

(defun whisper--silent-p (live audio)
  "Return non-nil if there is certainly no speech in AUDIO, the rest of LIVE.
Some models make up text for silence.  This is only for what comes after a split
where nothing more may have been said."
  (when-let* ((loudness (whisper--live-loudness live)))
    ;; Less than 0.1 s, as for the sound of a key
    (< (cl-count-if (lambda (level) (> level (* 0.1 loudness))) (whisper--loudnesses audio))
       5)))

(defun whisper--quietest (audio seconds)
  "Return the byte position of the quietest part of AUDIO close to SECONDS.
Times from the server are not exact, and could be in the middle of a word."
  (let* ((frame 640)                    ; 20 ms
         (middle (round (* seconds 50)))
         (last (1- (/ (length audio) frame)))
         best best-level)
    (cl-loop for n from (max 0 (- middle 15)) to (min last (+ middle 15))
             for start = (* n frame)
             for level = (whisper--loudness audio start 2)
             ;; Closest to the middle, if equal
             do (when (or (not best) (< level best-level)
                          (and (= level best-level)
                               (< (abs (- n middle)) (abs (- best middle)))))
                  (setq best n
                        best-level level)))
    (+ (* (or best 0) frame) (/ frame 2))))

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

;;;; Preview

(defun whisper--live-show (live text)
  "Show TEXT as the preview of LIVE."
  (let* ((text (string-trim-right (replace-regexp-in-string "[[:space:]]+" " " text)))
         (text-function (whisper--session-text-function whisper--session))
         (preview (and (symbolp text-function) (get text-function 'whisper-preview))))
    (unless (whisper--session-inserted whisper--session)
      (setq text (whisper--add-prefix (string-trim-left text))))
    (setq text (whisper--break-paragraphs text))
    (when preview
      (setq text (funcall preview text)))
    (when (overlay-buffer (whisper--live-overlay live))
      ;; Emacs does not scroll through overlays that do not fit in the window
      (when (> (length text) 600)
        (setq text (concat "…" (substring text -600))))
      (unless (string-empty-p text)
        (setq text (propertize text 'face 'whisper-live-preview))
        ;; Show the cursor before the text, not after
        (put-text-property 0 1 'cursor t text))
      (overlay-put (whisper--live-overlay live) 'after-string text)
      (whisper--live-scroll live text))))

(defun whisper--live-scroll (live text)
  "Scroll for TEXT, the preview of LIVE, to be visible.
Only in windows where the cursor is at the preview."
  (let* ((overlay (whisper--live-overlay live))
         (position (overlay-start overlay)))
    (dolist (window (get-buffer-window-list (overlay-buffer overlay) nil t))
      (when (= (window-point window) position)
        (with-selected-window window
          (let* ((column (save-excursion (goto-char position) (current-column)))
                 (width (max 1 (1- (window-body-width))))
                 (lines (cl-loop for line in (split-string text "\n")
                                 for before = (% column (max 1 (window-body-width))) then 0
                                 sum (1+ (/ (+ (length line) before) width))))
                 (row (cdr (posn-col-row (or (posn-at-point position) '(nil nil (0 . 0) 0)))))
                 (height (window-body-height)))
            ;; Text wraps before the edge with `visual-line-mode'
            (when (and row (< (- height row) (1+ lines)))
              (recenter (max 0 (- height lines 2))))))))))

(defun whisper--live-finished (live text)
  "Insert TEXT, which is final, while LIVE goes on.
Otherwise keep it in LIVE until the end."
  (condition-case err
      (if (or (not (whisper--incremental))
              (not (string-empty-p (whisper--live-text live))))
          (setf (whisper--live-text live) (whisper--join (whisper--live-text live) text))
        (whisper--insert-part text)
        (let ((end (whisper--session-end-marker whisper--session)))
          (when (marker-buffer end)
            (move-overlay (whisper--live-overlay live) end end))))
    (error
     (setf (whisper--live-text live) text)
     (message "Could not insert text yet: %s" (error-message-string err)))))

(defun whisper--live-schedule (live seconds)
  "Update the preview of LIVE in SECONDS."
  (setf (whisper--live-timer live)
        (run-at-time (max 0 seconds) nil #'whisper--call-with-session-settings
                     (lambda () (whisper--live-update live)))))

(defun whisper--live-update (live)
  "Transcribe what has been said since the last split in LIVE, and show it."
  (when (and (eq live whisper--live) (whisper-recording-p))
    (let* ((started (float-time))
           ;; The file has the previous recording until FFmpeg opens it
           (audio (unless (equal (whisper--modification-time) (whisper--live-old-time live))
                    (whisper--read-audio whisper--temp-file (whisper--live-offset live)))))
      (cond
       ((< (whisper--audio-seconds audio) 1)
        (whisper--live-schedule live 0.2))
       ((whisper--silent-p live audio)
        (whisper--live-show live (whisper--live-text live))
        (whisper--live-schedule live 0.2))
       (t
        (whisper--live-request live audio started))))))

(defun whisper--live-request (live audio started)
  "Send AUDIO to the server, for the preview of LIVE.
STARTED is the time when this update did."
  (let* ((can-split (and whisper-live-preview-split
                         (not whisper-translate)
                         (not (whisper--live-no-split live))))
         (long (and can-split (>= (whisper--audio-seconds audio) whisper-live-preview-split)))
         (split (or long
                    (and can-split (whisper--session-marks whisper--session)))))
    (whisper--write-audio audio (whisper--live-file live))
    (pcase-let ((`(,url ,headers ,params)
                 (whisper--request (whisper--live-file live)
                                   (or split (and (whisper--timestamps-p)
                                                  (not (whisper--live-no-split live)))))))
      (setf (whisper--live-process live)
            (whisper--start-curl
             `("-s" "-m" "60" ,url ,@(mapcan (lambda (p) (list "-F" p)) params))
             headers
             :name "whisper-live"
             :buffer (generate-new-buffer " *whisper-live*")
             :noquery t
             :sentinel
             (lambda (process _event)
               (unless (process-live-p process)
                 (whisper--live-request-ended process live started (and split audio) long))))))))

(defun whisper--live-request-ended (process live started audio long)
  "Show the response from PROCESS, and schedule the next update of LIVE.
STARTED is as for `whisper--live-request', and AUDIO and LONG are as for
`whisper--live-received'."
  (let ((response (with-current-buffer (process-buffer process)
                    (goto-char (point-min))
                    (ignore-errors (json-parse-buffer)))))
    (kill-buffer (process-buffer process))
    (when (and (eq live whisper--live) (whisper-recording-p))
      (unwind-protect
          (whisper--call-with-session-settings
           (lambda () (whisper--live-received live response audio long)))
        (whisper--live-schedule
         live (- whisper-live-preview-interval (- (float-time) started)))))))

(defun whisper--live-received (live response audio long)
  "Show the text in RESPONSE from the server as the preview of LIVE.
If AUDIO, which it is for, is non-nil, it can be split.  LONG is as for
`whisper--live-find-split'."
  (let* ((text (and (hash-table-p response) (gethash "text" response)))
         (segments (and (stringp text) (gethash "segments" response))))
    ;; Errors are otherwise ignored, as the recording is not affected
    (if (not (stringp text))
        (when (and audio (hash-table-p response))
          (setf (whisper--live-no-split live) t))
      (unless (vectorp segments)
        (setq segments []))
      ;; Before the marks are used up
      (whisper--find-paragraphs text segments (whisper--live-seconds live))
      (when-let* ((split (whisper--live-find-split live text segments audio long)))
        (whisper--live-split live text segments audio split)
        (setq text (substring text (car split))))
      (let ((shown (whisper--join (whisper--live-text live) text)))
        (whisper--live-show
         live (concat (and (whisper--session-inserted whisper--session)
                           (string-match-p "\\`[[:space:]]" (whisper--separate (string-trim shown)))
                           " ")
                      shown))))))

(defun whisper--live-find-split (live text segments audio long)
  "Return where to split TEXT, which is what has been said so far in LIVE.
This is a cons of the position in TEXT and the time in AUDIO, or nil.  It is
after a sentence if LONG is non-nil, or else where the function for marks says.
That function is called in any case, for it to add to TEXT what the preview is
to show.  SEGMENTS are from the server's response."
  (let* ((seconds (whisper--audio-seconds audio))
         (offset (whisper--live-seconds live))
         (marks-function (whisper--session-marks-function whisper--session))
         (incremental (whisper--incremental))
         (split (and audio long (whisper--find-split text segments seconds))))
    (when (and split (functionp incremental)
               (not (funcall incremental (substring text 0 (car split)))))
      (setq split nil))
    (if (or (not marks-function)
            (and split (funcall marks-function text segments offset split)))
        split
      (let ((now (funcall marks-function text segments offset 'preview)))
        (when (and now audio
                   (<= (cdr now) seconds)
                   (funcall marks-function text segments offset now))
          (setf (whisper--live-loudness live)
                (whisper--speech-loudness audio (cdr now)))
          now)))))

(defun whisper--live-split (live text segments audio split)
  "Insert TEXT until SPLIT, and let LIVE go on after that in AUDIO.
SEGMENTS are from the server's response."
  (when whisper-segment-timestamps
    (whisper--add-timestamps text segments (whisper--live-seconds live) (cdr split)))
  (cl-incf (whisper--live-offset live) (whisper--quietest audio (cdr split)))
  (whisper--live-finished live (substring text 0 (car split))))

(defun whisper--audio-seconds (audio)
  "Return the length of AUDIO in seconds."
  (/ (length audio) (float whisper--bytes-per-second)))

(defun whisper--live-seconds (live)
  "Return the time of the last split in LIVE."
  (/ (whisper--live-offset live) (float whisper--bytes-per-second)))

(defun whisper--live-start (old-time)
  "Start the live preview of the current recording, if enabled.
OLD-TIME is `whisper--modification-time' from before it was started."
  (whisper--live-end)
  (when (and whisper-live-preview whisper-server-mode (not whisper--ffmpeg-input-file))
    (when (eq whisper-server-mode 'local)
      (whisper--ensure-server))
    (with-current-buffer (whisper--session-buffer whisper--session)
      (setq whisper--live
            (make-whisper--live
             :overlay (make-overlay (point) (point) nil t t)
             :old-time old-time
             :file (concat (file-name-sans-extension whisper--temp-file) "-live.wav"))))
    (whisper--live-schedule whisper--live 0)))

(defun whisper--live-stop ()
  "Stop updating the live preview, but keep showing it.
Return the file with the audio that remains to transcribe, or nil if there is
nothing more in it."
  (let ((live whisper--live)
        audio)
    (when live
      (when (whisper--live-timer live)
        (cancel-timer (whisper--live-timer live)))
      (when (process-live-p (whisper--live-process live))
        (delete-process (whisper--live-process live))))
    (if (and live
             (> (whisper--live-offset live) 0)
             (setq audio (whisper--read-audio whisper--temp-file (whisper--live-offset live))))
        (unless (whisper--silent-p live audio)
          (whisper--write-audio audio (whisper--live-file live))
          (whisper--live-file live))
      whisper--temp-file)))

(defun whisper--live-end ()
  "Remove the live preview and everything belonging to it."
  (when whisper--live
    (whisper--live-stop)
    (delete-overlay (whisper--live-overlay whisper--live))
    (when (file-exists-p (whisper--live-file whisper--live))
      (delete-file (whisper--live-file whisper--live)))
    (setq whisper--live nil)))

(provide 'whisper-live)
;;; whisper-live.el ends here
