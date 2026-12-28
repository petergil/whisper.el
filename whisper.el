;;; whisper.el --- Speech-to-Text interface using OpenAI's whisper model -*- lexical-binding: t; -*-

;; Copyright (C) 2022 Imran Khan.

;; Author: Imran Khan <imran@khan.ovh>
;; URL: https://github.com/natrys/whisper.el
;; Version: 0.4.9
;; Package-Requires: ((emacs "27.1"))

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
;;
;; Speech-to-Text interface for Emacs using OpenAI's whisper model
;; Uses the awesome C/C++ port that runs on CPU.
;; See: https://github.com/ggerganov/whisper.cpp
;;
;;; Code:

(require 'ansi-color)
(require 'cl-lib)
(require 'url-parse)
(require 'whisper-languages)

;; Defined further down, or in other packages
(defvar whisper--install-path)
(defvar eat-terminal)

;;; User facing options

(defgroup whisper ()
  "Speech-to-text interface using OpenAI's whisper model."
  :group 'external)

(defcustom whisper-enable-speed-up nil
  "Whether to sacrifices some accuracy to speed up transcribing.

Basically whether to use \"-su\" flag in whisper.cpp.  You should experiment
enabling it to see if it works well enough for you.

It's currently disabled by upstream because of bugs, so does nothing."
  :type 'boolean
  :group 'whisper)

(defcustom whisper-use-threads nil
  "How many threads to use for transcribing.

Default is whisper.cpp default (which is number of cores but maxed at 4)."
  :type 'integer
  :group 'whisper)

(defcustom whisper-install-directory (locate-user-emacs-file ".cache/")
  "Location of where whisper.cpp is installed."
  :type 'directory
  :group 'whisper
  :set (lambda (sym val)
         (set-default sym val)
         (setq whisper--install-path
               (concat
                (expand-file-name (file-name-as-directory val))
                "whisper.cpp/"))))

(defcustom whisper-recording-timeout 300
  "Number of seconds after which recording will be automatically stopped."
  :type '(choice integer (const nil))
  :group 'whisper)

(defcustom whisper-model "base"
  "Which whisper model to use (default is base).

Choose between: tiny, base, small, medium, large.

The first four comes with .en variant that only works with English, but
might speed up transcribing."
  :type 'string
  :group 'whisper)

(defcustom whisper-language "en"
  "Set spoken language for audio.

When dealing with unknown language, set this to `auto'.

Be sure to use generic model (without .en suffix) when language is not English."
  :type 'string
  :group 'whisper)

(defcustom whisper-translate nil
  "Whether to translate to English first, before transcribing."
  :type 'boolean
  :group 'whisper)

(defcustom whisper-quantize nil
  "Whether to use quantized version of the model in whisper.cpp.

Quantization is a technique to reduce the computational and memory costs of
running inference by representing the weights and activations with low-precision
data types.  This sacrifices precision for resource efficiency.  The idea is
that quantized version of bigger model may afford you to use it (if you are RAM
constrained e.g.) with some penalty, while still being better than the smaller
model you would be using otherwise.

Valid values are (from lowest to highest quality):
- q4_0
- q4_1
- q4_k
- q5_0
- q5_1
- q5_k
- q6_k
- q8_0"
  :type '(choice string (const nil))
  :group 'whisper)

(defcustom whisper-install-whispercpp t
  "Specify whether to install whisper.cpp automatically.

By default whisper.el compiles whisper.cpp automatically.   But if you are on a
platform where our automatic whisper.cpp install doesn't work but you are able
to do so manually, you can set this to `manual' to skip our try (and failure)
to install it automatically.  Note that in case a functional install is found
at `whisper-install-directory', we can still do model download, quantization
automatically.

But if you are planning to use something other than whisper.cpp entirely, as
such don't want to install it nor run checks for it, you may opt out of
whisper.cpp as a whole by setting this to nil.  In that case it's your
responsibility to override `whisper-command' with appropriate function."
  :type '(choice boolean (const manual))
  :group 'whisper)

(defcustom whisper-server-mode nil
  "Server mode to use for transcription.
Possible values:
- nil: Use local whisper.cpp directly
- local: Run whisper.cpp as local HTTP server
- remote: Use a remote whisper.cpp server
- openai: Use OpenAI's Whisper API (requires API key)"
  :type '(choice (const :tag "Direct" nil)
                 (const :tag "Local Server" local)
                 (const :tag "Remote Server" remote)
                 (const :tag "OpenAI API" openai))
  :set (lambda (sym val)
         (set-default sym val)
         (when (bound-and-true-p whisper--server-process)
           (delete-process whisper--server-process)
           (setq whisper--server-process nil)))
  :group 'whisper)

(defcustom whisper-server-baseurl nil
  "Base URL for the whisper server.
This should be the full URL including protocol, host, and port.
For example: \"http://localhost:8642\" or \"https://whisper.example.com\"

If this is nil, falls back to constructing URL from `whisper-server-host'
and `whisper-server-port' (for backward compatibility)."
  :type '(choice (const :tag "Use host/port instead (for backward compatibility)" nil)
                 string)
  :group 'whisper)

(defcustom whisper-server-host "127.0.0.1"
  "Host address for the whisper server.
This is now only used when `whisper-server-baseurl' is nil."
  :type 'string
  :group 'whisper)

(defcustom whisper-server-port 8642
  "Port number for the whisper server.
This is now only used when `whisper-server-baseurl' is nil."
  :type 'integer
  :group 'whisper)

(make-obsolete-variable 'whisper-server-host 'whisper-server-baseurl "0.4.5")
(make-obsolete-variable 'whisper-server-port 'whisper-server-baseurl "0.4.5")

(defcustom whisper-openai-api-baseurl "https://api.openai.com/"
  "URL for OpenAI compatible transcription API endpoint."
  :type 'string
  :group 'whisper)

(defcustom whisper-openai-api-key nil
  "API key for OpenAI compatible transcription API.
Required when using openai server mode."
  :type '(choice (const nil) string)
  :group 'whisper)

(defcustom whisper-openai-model "gpt-4o-transcribe"
  "Model to use in OpenAI compatible API."
  :type 'string
  :group 'whisper)

(defcustom whisper-segment-timestamps nil
  "Whether to ask the server for the time of each segment of the text.
The text then has the text properties `whisper-start' and `whisper-end',
in seconds from the start of the audio.  Hooks can use these too.

This has no effect when `whisper-server-mode' is nil.  Not all models
support it: with OpenAI's own service, `whisper-1' does, but
`gpt-4o-transcribe' does not."
  :type 'boolean
  :group 'whisper)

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

(defcustom whisper-insert-text-at-point t
  "Whether to put whisper output under point in current buffer.

When nil, instead of inserting text under current point, a temporary buffer
containing whisper output text is created.  The buffer name is distinguished
with current timestamp and it's the user's responsibility to kill the buffer if
they want to.  Whether this buffer is displayed is controlled by
`whisper-display-transcription-buffer'."
  :type 'boolean
  :group 'whisper)

(defcustom whisper-text-function nil
  "Function to call with the transcribed text, instead of inserting it.
It is called in the buffer where recording was started, with point where it was
then, and after `whisper-after-transcription-hook'.

What counts is the value when recording starts.  A command can therefore bind
this around a call to `whisper-run' to only affect that recording.

With `whisper-live-preview', a symbol with a non-nil property
`whisper-incremental' is also called with parts of the text during recording.
The property is a function that is called with such a part, and returns nil if
the text must not be split after it.  The text then belongs at
`whisper--end-marker' instead of at point."
  :type '(choice (const :tag "Insert the text" nil) function)
  :group 'whisper)

(defcustom whisper-save-recordings nil
  "Whether to keep recordings, next to the file of the current buffer.
They are named TIMESTAMP.wav, and the text then starts with \"TIMESTAMP: \",
with the time when recording started, see `whisper-save-recordings-format'.

Recordings are saved before they are transcribed, and so also if that fails.
Nothing is saved, or added to the text, in buffers without a file, or when
transcribing a file instead of recording.

What counts is the value when recording starts, as for `whisper-text-function'."
  :type 'boolean
  :group 'whisper)

(defcustom whisper-save-recordings-format "%Y-%m-%d_%H-%M-%S"
  "Format of the timestamps for `whisper-save-recordings'.
See `format-time-string'.  It is used in file names, so it cannot contain \"/\"."
  :type 'string
  :group 'whisper)

(defcustom whisper-display-transcription-buffer t
  "Whether to display the temporary buffer with transcription.

This variable only has an effect when `whisper-insert-text-at-point' is nil.
When non-nil, the buffer with transcription is displayed.
When nil, the buffer is created but not displayed.  This is useful for
non-interactive scripting where user only intends to run the functions in
`whisper-after-transcription-hook' and do their own thing with result."
  :type 'boolean
  :group 'whisper)

(defcustom whisper-transcription-buffer-name-function #'whisper--timestamped-transcription-buffer-name
  "Function to generate the name of the transcription buffer.

By default we create a timestamp based new buffer, but if you prefer to name
it something simple and deterministic to avoid proliferation of such buffers
then set it to `whisper--simple-transcription-buffer-name' instead."
  :type 'function
  :group 'whisper)

(define-obsolete-variable-alias 'whisper-return-cursor-to-start 'whisper-return-cursor "0.4.6")
(defcustom whisper-return-cursor-to-start t
  "Whether to re-position the cursor after transcription.

This variable is obsolete; use `whisper-return-cursor' instead.

When non-nil, the cursor is returned to the original invocation point.
Otherwise, the cursor remains at the end of the inserted transcription."
  :type 'boolean
  :set (lambda (sym val)
         (set-default sym val)
         ;; Defined below
         (with-suppressed-warnings ((free-vars whisper-return-cursor))
           (setq whisper-return-cursor (if val 'start 'end))))
  :group 'whisper)

(defcustom whisper-return-cursor whisper-return-cursor-to-start
  "Where to place cursor after transcription text is inserted.

The text is always inserted at the original invocation point, but this
controls where the cursor ends up afterwards.

Possible values:
- nil: cursor doesn't move
- `start': cursor moves to start of inserted text
- `end': cursor moves to end of inserted text"
  :type '(choice (const :tag "Stay where cursor is" nil)
                 (const :tag "At start of inserted text" start)
                 (const :tag "At end of inserted text" end))
  :group 'whisper)

(defcustom whisper-show-progress-in-mode-line t
  "Whether to show transcription progress in mode line."
  :type 'boolean
  :group 'whisper)

(define-obsolete-variable-alias 'whisper-pre-process-hook 'whisper-before-transcription-hook "0.3.0")
(defcustom whisper-before-transcription-hook '(whisper--check-buffer-read-only-p)
  "Hook run before whisper.el does anything."
  :type 'hook
  :group 'whisper)

(define-obsolete-variable-alias 'whisper-post-process-hook 'whisper-after-transcription-hook "0.3.0")
(defcustom whisper-after-transcription-hook nil
  "Hook run after whisper command finishes producing output.

If you want to transform the command output text in some way before they are
inserted into the original buffer, add your function here.  Each function in
the hook will be run in a buffer containing the whisper command output text
as its current buffer, and with point set to beginning of that buffer."
  :type 'hook
  :group 'whisper)

(defcustom whisper-after-insert-hook nil
  "Hook run after whisper command has inserted the transcription.

This hook will be run in the original buffer the text was just inserted."
  :type 'hook
  :group 'whisper)

;;; Internal variables

(defvar whisper--stdout-buffer-name "*whisper-stdout*")
(defvar whisper--stderr-buffer-name "*whisper-stderr*")
(defvar whisper--compilation-buffer-name "*whisper-compilation*")
(defvar whisper--rescue-buffer-name "*whisper-rescued*"
  "Name of the buffer for text that could not be inserted.")

(defvar whisper--point-buffer nil)
(defvar whisper--text-function nil
  "Value of `whisper-text-function' when the current recording was started.")
(defvar whisper--save-recording nil
  "Value of `whisper-save-recordings' when the current recording was started.")
(defvar whisper--saved-file nil
  "Where to save the current recording, or nil to not do so.")
(defvar whisper--prefix nil
  "What to put before the text of this recording, or nil if there is nothing.
It is also nil once it has been inserted.")
(defvar whisper--compilation-buffer nil)

(defvar whisper--install-step nil
  "What `whisper--compilation-buffer' is for: `build', `download' or `quantize'.")

(defvar whisper--recording-process nil)
(defvar whisper--transcribing-process nil)
(defvar whisper--server-process nil)

(cl-defstruct whisper--live
  "State of the live preview of a recording."
  (timer nil :documentation "Timer for the next update.")
  (process nil :documentation "Process transcribing what to show next.")
  (overlay nil :documentation "Overlay showing the text.")
  (old-time nil :documentation "Modification time of the previous recording.")
  (file nil :documentation "File for the part of the audio to transcribe.")
  (offset 0 :documentation "Bytes of audio that TEXT is for.")
  (text "" :documentation "Final text that is not inserted until the end.")
  (no-split nil :documentation "Non-nil if the server refused to give times."))

(defvar whisper--live nil
  "The `whisper--live' of the current recording, until it is transcribed.")

;; Kill server process when Emacs exits
(add-hook 'kill-emacs-hook
          (lambda ()
            (when (process-live-p whisper--server-process)
              (delete-process whisper--server-process))))

(defvar whisper--marker (make-marker))
(defvar whisper--end-marker (make-marker)
  "Where to insert text next, after what is already inserted.")
(defvar whisper--inserted nil
  "The last text inserted for this recording, or nil if there is none yet.")

(defvar whisper--install-path
  (when whisper-install-directory
    (concat
     (expand-file-name (file-name-as-directory whisper-install-directory))
     "whisper.cpp/")))

(defvar whisper--temp-file
  ;; Expanded as external programs do not understand "~"
  (expand-file-name "emacs-whisper.wav" (temporary-file-directory))
  "Location of the temporary audio file.")

(defvar whisper--ffmpeg-input-format
  (pcase system-type
    ('gnu/linux (if (or (executable-find "pulseaudio")
                        (executable-find "pipewire-pulse"))
                    "pulse"
                  "alsa"))
    ('darwin "avfoundation")
    ('windows-nt "dshow")
    (_ nil)))

(defvar whisper--ffmpeg-input-device
  (pcase whisper--ffmpeg-input-format
    ("pulse" "default")
    (_ nil)))

(defvar whisper--ffmpeg-input-file nil)

(defvar whisper--using-whispercpp nil)

(defvar whisper--progress-level "0")

(defvar whisper--mode-line-recording-indicator
  (propertize "" 'face 'font-lock-warning-face))

(defvar whisper--mode-line-transcribing-indicator
  (propertize "" 'face 'font-lock-warning-face))

(defun whisper--timestamped-transcription-buffer-name ()
  "Return a new transcription buffer name based on timestamp."
  (format "*whisper-%s*" (format-time-string "%+4Y%m%d%H%M%S")))

(defun whisper--simple-transcription-buffer-name ()
  "Return a fixed transcription buffer name."
  "*whisper-transcription-buffer*")

(defun whisper--check-buffer-read-only-p ()
  "Error out if current buffer is read-only."
  (when (and whisper-insert-text-at-point
             buffer-read-only
             (not (eq major-mode 'ghostel-mode))
             (not (eq major-mode 'vterm-mode)))
    (error "Buffer is read-only, can't insert text here")))

;; Maybe sox would be a lighter choice for something this simple?
(defun whisper--record-command (output-file)
  "Produces FFmpeg command to be run given location of OUTPUT-FILE."
  (unless (executable-find "ffmpeg")
    (error "Needs FFmpeg to record audio"))

  (unless (or whisper--ffmpeg-input-file
              whisper--ffmpeg-input-format)
    (error "Set a suitable value for whisper--ffmpeg-input-format"))

  (unless (or whisper--ffmpeg-input-file
              whisper--ffmpeg-input-device)
    (error "Set a suitable value for whisper--ffmpeg-input-device"))

  `("ffmpeg"
    "-loglevel" "error"
    ,@(unless whisper--ffmpeg-input-file
        (list "-f" whisper--ffmpeg-input-format))
    "-i" ,(or whisper--ffmpeg-input-file whisper--ffmpeg-input-device)
    ,@(when (and (not whisper--ffmpeg-input-file) whisper-recording-timeout)
        (list "-t" (number-to-string whisper-recording-timeout)))
    "-ac" "1"
    "-ar" "16000"
    ;; To not get the audio only once per second
    ,@(when whisper-live-preview '("-flush_packets" "1"))
    "-y" ,output-file))

(defun whisper-command (input-file)
  "Produces whisper.cpp command to be run on the INPUT-FILE.

If you want to use something other than whisper.cpp, you should override this
function to produce the command for the inference engine of your choice."
  `(,(whisper--find-whispercpp-main)
    ,@(when whisper-use-threads (list "--threads" (number-to-string whisper-use-threads)))
    ,@(when whisper-translate '("--translate"))
    ,@(when whisper-show-progress-in-mode-line '("--print-progress"))
    "--language" ,whisper-language
    "--model" ,(whisper--model-file whisper-quantize)
    "--no-timestamps"
    "--file" ,input-file))

(defalias 'whisper--transcribe-command 'whisper-command)
(make-obsolete 'whisper--transcribe-command 'whisper-command "0.1.6")

(defvar whisper--mode-line-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] #'whisper-stop)
    (define-key map [header-line mouse-1] #'whisper-stop)
    map)
  "Keymap for the buttons in the mode line.")

(defun whisper--mode-line-button (label help)
  "Return a button for the mode line with LABEL, and HELP as its tooltip."
  (concat " "
          (propertize (concat "[" label "]")
                      'face 'font-lock-warning-face
                      'mouse-face 'mode-line-highlight
                      'help-echo help
                      'local-map whisper--mode-line-map)
          " "))

(defun whisper--mode-line-indicator (phase)
  "Determine what to show in mode line depending on PHASE."
  (if (eq phase 'recording)
      (whisper--mode-line-button (concat whisper--mode-line-recording-indicator " Recording")
                                 "mouse-1: Stop recording and transcribe")
    (let ((label (concat whisper--mode-line-transcribing-indicator " Transcribing"))
          (help "mouse-1: Cancel transcribing"))
      (if (and (not whisper-server-mode) whisper--using-whispercpp)
          `(:eval (whisper--mode-line-button
                   (concat ,label " " whisper--progress-level "%%") ,help))
        (whisper--mode-line-button label help)))))

(defun whisper--setup-mode-line (command phase)
  "Set up PHASE appropriate indicator in the mode line.

Depending on the COMMAND we either show the indicator or hide it."
  (when whisper-show-progress-in-mode-line
    (let ((indicator `(t ,(whisper--mode-line-indicator phase))))
      (if (eq command :show)
          (cl-pushnew indicator global-mode-string :test #'equal)
        (setf global-mode-string (remove indicator global-mode-string))
        (setq whisper--progress-level "0")))
    (force-mode-line-update t)))

(defun whisper--get-whispercpp-progress (process output)
  "Notify user of transcription progress by parsing whisper.cpp OUTPUT.
It is also kept in the buffer of PROCESS, for error messages."
  (when (buffer-live-p (process-buffer process))
    (with-current-buffer (process-buffer process)
      (goto-char (point-max))
      (insert output)))
  (let ((marker "whisper_print_progress_callback: progress ="))
    (when (string-match (rx-to-string `(seq bol ,marker (* blank) (group (+ digit)) "%")) output)
      (setq whisper--progress-level (match-string 1 output))
      (force-mode-line-update))))

(defun whisper--using-whispercpp-p ()
  "Crude way to check we are in fact using whisper.cpp."
  (let ((command (car (whisper-command whisper--temp-file)))
        (pattern '(seq (or bol (any "/\\"))
                       (or "main" "whisper-cli")
                       (? ".exe")
                       eol)))
    (or (string-match-p (rx-to-string pattern) command)
        ;; for the staunch Nix user
        (string-equal command "whisper-cpp"))))

(defun whisper--find-whispercpp-main ()
  "Find whisper.cpp main binary in a backward compatible way."
  (let* ((base (expand-file-name (file-name-as-directory whisper--install-path)))
         (old-bin-name (if (eq system-type 'windows-nt) "main.exe" "main"))
         (bin-name (if (eq system-type 'windows-nt) "whisper-cli.exe" "whisper-cli"))
         (old-bin-path (concat base old-bin-name))
         (bin-path (concat base "build/bin/" bin-name)))
    (if (file-exists-p old-bin-path) old-bin-path bin-path)))

(defun whisper--find-whispercpp-server ()
  "Find whisper.cpp server binary."
  (let* ((base (expand-file-name (file-name-as-directory whisper--install-path)))
         (bin-name (if (eq system-type 'windows-nt) "whisper-server.exe" "whisper-server"))
         (bin-path (concat base "build/bin/" bin-name)))
    bin-path))

(defun whisper--server-base-url ()
  "Return the effective server base URL.
Uses `whisper-server-baseurl' if set, otherwise constructs from
`whisper-server-host' and `whisper-server-port'."
  (or whisper-server-baseurl
      (format "http://%s:%d" whisper-server-host whisper-server-port)))

(defun whisper--server-host ()
  "Extract host from server base URL for local server binding."
  (if whisper-server-baseurl
      (let ((url (url-generic-parse-url whisper-server-baseurl)))
        (or (url-host url) "127.0.0.1"))
    whisper-server-host))

(defun whisper--server-port ()
  "Extract port from server base URL for local server binding."
  (if whisper-server-baseurl
      (let* ((url (url-generic-parse-url whisper-server-baseurl))
             (port (url-port url)))
        (or port 8642))
    whisper-server-port))

(defun whisper--take-ffmpeg-output (process)
  "Return the end of the output of PROCESS, and kill its buffer."
  (let ((buffer (process-buffer process)))
    (if (not (buffer-live-p buffer))
        "no output"
      (let ((output (with-current-buffer buffer (string-trim (ansi-color-filter-apply (buffer-string))))))
        (kill-buffer buffer)
        (cond ((string-empty-p output) "no output")
              ((> (length output) 500) (concat "..." (substring output -500)))
              (t output))))))

;; Live preview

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

(defun whisper--quietest (audio seconds)
  "Return the byte position of the quietest part of AUDIO close to SECONDS.
Times from the server are not exact, and could be in the middle of a word."
  (let* ((frame 640)                    ; 20 ms
         (middle (round (* seconds 50)))
         (last (1- (/ (length audio) frame)))
         best best-level)
    (cl-loop for n from (max 0 (- middle 15)) to (min last (+ middle 15))
             for start = (* n frame)
             for level = (cl-loop for i from start below (+ start frame) by 2
                                  for sample = (+ (aref audio i) (ash (aref audio (1+ i)) 8))
                                  sum (if (> sample 32767) (- 65536 sample) sample))
             ;; Closest to the middle, if equal
             do (when (or (not best) (< level best-level)
                          (and (= level best-level)
                               (< (abs (- n middle)) (abs (- best middle)))))
                  (setq best n
                        best-level level)))
    (+ (* (or best 0) frame) (/ frame 2))))

(defun whisper--find-split (text segments seconds)
  "Find the last sentence in TEXT that has certainly ended.
SEGMENTS are from the server's response, for SECONDS of audio.  Return the
position in TEXT after the sentence and the time between it and the next, or
nil if there is none."
  (let ((units (cl-loop for segment across segments
                        for words = (gethash "words" segment)
                        append (if (and (vectorp words) (> (length words) 0))
                                   (append words nil)
                                 (list segment))))
        (case-fold-search nil)
        (position 0)
        best)
    (cl-loop
     for (unit next) on units
     for part = (string-trim (or (gethash "word" unit) (gethash "text" unit) ""))
     for start = (and (not (string-empty-p part))
                      (string-match (regexp-quote part) text position))
     ;; Not much later, which would be another place with the same word
     do (when (and start (< (- start position) 20))
          (setq position (+ start (length part)))
          (when (and next
                     (string-match-p "[.!?…。！？][]\"'”’»)]*\\'" (substring text 0 position))
                     (string-match "[[:space:]]*\\([^[:space:]]\\)" text position)
                     (= (match-beginning 0) position)
                     (or (> (match-beginning 1) position)
                         (string-match-p "[。！？]\\'" (substring text 0 position))))
            (let ((char (aref text (match-beginning 1)))
                  (end (gethash "end" unit))
                  (next-start (gethash "start" next)))
              ;; Lower case is after an abbreviation.  The last words may still
              ;; change when more is said.
              (when (and (= char (upcase char))
                         (numberp end) (numberp next-start)
                         (< 1 (/ (+ end next-start) 2.0) (- seconds 2)))
                (setq best (cons position (/ (+ end next-start) 2.0))))))))
    best))

(defun whisper--join (before after)
  "Return the texts BEFORE and AFTER with a space between if needed."
  (if (and (string-match-p "[^[:space:]。！？]\\'" before)
           (string-match-p "\\`[^[:space:]]" after))
      (concat before " " after)
    (concat before after)))

(defun whisper--live-show (live text)
  "Show TEXT as the preview of LIVE."
  (let ((text (string-trim-right (replace-regexp-in-string "[[:space:]]+" " " text))))
    (unless whisper--inserted
      (setq text (whisper--add-prefix (string-trim-left text))))
    (when (overlay-buffer (whisper--live-overlay live))
      ;; Emacs does not scroll through overlays that do not fit in the window
      (when (> (length text) 600)
        (setq text (concat "…" (substring text -600))))
      (unless (string-empty-p text)
        (setq text (propertize text 'face 'whisper-live-preview))
        ;; Show the cursor before the text, not after
        (put-text-property 0 1 'cursor t text))
      (overlay-put (whisper--live-overlay live) 'after-string text)
      (whisper--live-scroll live (length text)))))

(defun whisper--live-scroll (live length)
  "Scroll for the preview of LIVE, of LENGTH characters, to be visible.
Only in windows where the cursor is at the preview."
  (let* ((overlay (whisper--live-overlay live))
         (position (overlay-start overlay)))
    (dolist (window (get-buffer-window-list (overlay-buffer overlay) nil t))
      (when (= (window-point window) position)
        (with-selected-window window
          (let* ((column (save-excursion (goto-char position) (current-column)))
                 (lines (1+ (/ (+ length (% column (max 1 (window-body-width))))
                               (max 1 (1- (window-body-width))))))
                 (row (cdr (posn-col-row (or (posn-at-point position) '(nil nil (0 . 0) 0)))))
                 (height (window-body-height)))
            ;; Text wraps before the edge with `visual-line-mode'
            (when (and row (< (- height row) (1+ lines)))
              (recenter (max 0 (- height lines 2))))))))))

(defun whisper--incremental ()
  "Return non-nil if text can be inserted before recording has ended.
If it is a function, it tells if the text can be split after its argument."
  (if whisper--text-function
      (and (symbolp whisper--text-function)
           (get whisper--text-function 'whisper-incremental))
    whisper-insert-text-at-point))

(defun whisper--live-finished (live text)
  "Insert TEXT, which is final, while LIVE goes on.
Otherwise keep it in LIVE until the end."
  (condition-case err
      (if (or (not (whisper--incremental))
              (not (string-empty-p (whisper--live-text live))))
          (setf (whisper--live-text live) (whisper--join (whisper--live-text live) text))
        (let ((text (with-temp-buffer
                      (insert text)
                      (let ((buffer (current-buffer)))
                        (goto-char (point-min))
                        (run-hook-wrapped 'whisper-after-transcription-hook
                                          (lambda (f)
                                            (with-current-buffer buffer
                                              (save-excursion (funcall f)))
                                            nil)))
                      (buffer-string))))
          (unless (string-empty-p text)
            (setq text (whisper--add-prefix text))
            (if whisper--text-function
                (whisper--deliver-text text)
              (whisper--insert-at-marker (whisper--separate text)))
            (setq whisper--prefix nil)
            (when (marker-buffer whisper--end-marker)
              (move-overlay (whisper--live-overlay live)
                            whisper--end-marker whisper--end-marker)))))
    (error
     (setf (whisper--live-text live) text)
     (message "Could not insert text yet: %s" (error-message-string err)))))

(defun whisper--live-schedule (live seconds)
  "Update the preview of LIVE in SECONDS."
  (setf (whisper--live-timer live)
        (run-at-time (max 0 seconds) nil #'whisper--live-update live)))

(defun whisper--live-update (live)
  "Transcribe what has been said since the last split in LIVE, and show it."
  (when (and (eq live whisper--live) (whisper-recording-p))
    (let* ((started (float-time))
           ;; The file has the previous recording until FFmpeg opens it
           (audio (unless (equal (whisper--modification-time) (whisper--live-old-time live))
                    (whisper--read-audio whisper--temp-file (whisper--live-offset live))))
           (seconds (/ (length audio) (float whisper--bytes-per-second))))
      (if (< seconds 1)
          (whisper--live-schedule live 0.2)
        (let ((split (and whisper-live-preview-split
                          (not whisper-translate)
                          (not (whisper--live-no-split live))
                          (>= seconds whisper-live-preview-split))))
          (whisper--write-audio audio (whisper--live-file live))
          (pcase-let ((`(,url ,headers ,params)
                       (whisper--request (whisper--live-file live)
                                         (or split whisper-segment-timestamps))))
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
                       (let ((response (with-current-buffer (process-buffer process)
                                         (goto-char (point-min))
                                         (ignore-errors (json-parse-buffer)))))
                         (kill-buffer (process-buffer process))
                         (when (and (eq live whisper--live) (whisper-recording-p))
                           (unwind-protect
                               (whisper--live-received live response (and split audio))
                             (whisper--live-schedule
                              live (- whisper-live-preview-interval
                                      (- (float-time) started))))))))))))))))

(defun whisper--live-received (live response audio)
  "Show the text in RESPONSE from the server as the preview of LIVE.
If AUDIO, which it is for, is non-nil, split it if possible."
  (let* ((text (and (hash-table-p response) (gethash "text" response)))
         (segments (and (stringp text) (gethash "segments" response)))
         (split (and audio (vectorp segments)
                     (whisper--find-split text segments
                                          (/ (length audio)
                                             (float whisper--bytes-per-second)))))
         (incremental (whisper--incremental)))
    (when (and split (functionp incremental)
               (not (funcall incremental (substring text 0 (car split)))))
      (setq split nil))
    ;; Errors are otherwise ignored, as the recording is not affected
    (if (not (stringp text))
        (when (and audio (hash-table-p response))
          (setf (whisper--live-no-split live) t))
      (when split
        (when whisper-segment-timestamps
          (whisper--add-timestamps text segments (whisper--live-seconds live) (cdr split)))
        (cl-incf (whisper--live-offset live) (whisper--quietest audio (cdr split)))
        (whisper--live-finished live (substring text 0 (car split)))
        (setq text (substring text (car split))))
      (let ((shown (whisper--join (whisper--live-text live) text)))
        (whisper--live-show
         live (concat (and whisper--inserted
                           (string-match-p "\\`[[:space:]]" (whisper--separate (string-trim shown)))
                           " ")
                      shown))))))

(defun whisper--live-seconds (live)
  "Return the time of the last split in LIVE."
  (/ (whisper--live-offset live) (float whisper--bytes-per-second)))

(defun whisper--modification-time ()
  "Return when `whisper--temp-file' was modified, or nil if it does not exist."
  (file-attribute-modification-time (file-attributes whisper--temp-file)))

(defun whisper--live-start (old-time)
  "Start the live preview of the current recording, if enabled.
OLD-TIME is `whisper--modification-time' from before it was started."
  (whisper--live-end)
  (when (and whisper-live-preview whisper-server-mode (not whisper--ffmpeg-input-file))
    (when (eq whisper-server-mode 'local)
      (whisper--ensure-server))
    (with-current-buffer whisper--point-buffer
      (setq whisper--live
            (make-whisper--live
             :overlay (make-overlay (point) (point) nil t t)
             :old-time old-time
             :file (concat (file-name-sans-extension whisper--temp-file) "-live.wav"))))
    (whisper--live-schedule whisper--live 0)))

(defun whisper--live-stop ()
  "Stop updating the live preview, but keep showing it.
Return the file with the audio that remains to transcribe."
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
        (progn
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

(defun whisper--add-prefix (text)
  "Return TEXT after `whisper--prefix', if there is one and TEXT is not blank."
  (if (and whisper--prefix (string-match-p "[^[:space:]]" text))
      (concat whisper--prefix (string-trim-left text))
    text))

(defun whisper--prepare-saving ()
  "Decide where to save the recording that is about to start, if anywhere."
  (setq whisper--saved-file nil
        whisper--prefix nil)
  (when-let* ((whisper--save-recording)
              ((not whisper--ffmpeg-input-file))
              ;; Indirect buffers, as when capturing with Org, have no file
              (file (buffer-file-name (or (buffer-base-buffer whisper--point-buffer)
                                          whisper--point-buffer)))
              (time (format-time-string whisper-save-recordings-format)))
    (when (string-search "/" time)
      (user-error "`whisper-save-recordings-format' cannot contain \"/\""))
    (cl-loop for n from 0
             for name = time then (format "%s-%d" time n)
             for path = (expand-file-name (concat name ".wav") (file-name-directory file))
             unless (file-exists-p path)
             return (setq whisper--saved-file path
                          whisper--prefix (concat name ": ")))))

(defun whisper--save-recording ()
  "Save the recording that has just ended, if it is to be saved."
  (when whisper--saved-file
    (condition-case err
        (copy-file whisper--temp-file whisper--saved-file)
      (error
       ;; Not a message, which would be replaced at once
       (display-warning 'whisper (format "Could not save the recording as %s: %s"
                                         whisper--saved-file (error-message-string err)))
       (setq whisper--prefix nil)))
    (setq whisper--saved-file nil)))

(defun whisper--record-audio ()
  "Start audio recording process in the background."
  (when (or whisper-insert-text-at-point whisper--text-function)
    (with-current-buffer whisper--point-buffer
      (setq whisper--marker (point-marker)
            whisper--end-marker (point-marker))))
  (setq whisper--inserted nil)
  (whisper--prepare-saving)
  (if whisper--ffmpeg-input-file
      (message "[*] Pre-processing media file")
    (message (if (and whisper--save-recording (not whisper--saved-file))
                 "[*] Recording audio (not to be saved, as this buffer has no file)"
               "[*] Recording audio"))
    (whisper--setup-mode-line :show 'recording))
  (if (string-equal whisper--ffmpeg-input-file whisper--temp-file)
      (whisper--transcribe-audio)
    (let ((old-time (whisper--modification-time)))
      (setq whisper--recording-process
            (make-process
             :name "whisper-recording"
             :command (whisper--record-command whisper--temp-file)
             :connection-type nil
             :buffer (generate-new-buffer " *whisper-ffmpeg*")
             :sentinel (lambda (process event)
                         (whisper--setup-mode-line :hide 'recording)
                         (let ((output (whisper--take-ffmpeg-output process))
                               (file (whisper--live-stop))
                               (stopped (member event '("finished\n"
                                                        ;; this is would be sane
                                                        "terminated\n"
                                                        ;; but this is reality
                                                        "exited abnormally with code 255\n"
                                                        ;; or this, just after starting
                                                        "interrupt\n"))))
                           (cond ((and stopped (equal old-time (whisper--modification-time)))
                                  ;; The file is still the previous recording
                                  (whisper--cleanup-transcription)
                                  (message "Stopped before anything was recorded%s"
                                           (if (equal output "no output") "" (concat ": " output))))
                                 (stopped
                                  (progn
                                    (set-file-modes whisper--temp-file #o600 'nofollow)
                                    (whisper--save-recording)
                                    (let ((whisper--temp-file file))
                                      (whisper--transcribe-audio))))
                                 (t
                                  (whisper--cleanup-transcription)
                                  (unless (string-prefix-p "exited" event)
                                    (setq output (string-trim event)))
                                  (if whisper--ffmpeg-input-file
                                      (error "FFmpeg failed to convert given file: %s" output)
                                    (error "FFmpeg failed to record audio: %s" output))))))))
      (whisper--live-start old-time))))

(defun whisper--ensure-server ()
  "Ensure the whisper server is running."
  (unless (and whisper--server-process
               (process-live-p whisper--server-process))
    (let ((server-buffer (get-buffer-create "*whisper-server*"))
          (error-buffer (get-buffer-create "*whisper-server-error*")))
      (setq whisper--server-process
            (make-process
             :name "whisper-server"
             :command `(,(whisper--find-whispercpp-server)
                        "--host" ,(whisper--server-host)
                        "--port" ,(number-to-string (whisper--server-port))
                        "--model" ,(whisper--model-file whisper-quantize)
                        "--language" ,whisper-language
                        "--no-timestamps"
                        ,@(when whisper-translate '("--translate"))
                        ,@(when whisper-use-threads (list "--threads" (number-to-string whisper-use-threads))))
             :buffer server-buffer
             :stderr error-buffer))
      ;; Give server time to start and verify it's running
      (sleep-for 1)
      (unless (process-live-p whisper--server-process)
        (with-current-buffer error-buffer
          (error "Failed to start whisper server: %s"
                 (buffer-substring-no-properties (point-min) (point-max))))))))

(defun whisper--add-timestamps (text segments offset &optional last)
  "Add the times in SEGMENTS, from a server's response, to TEXT as properties.
OFFSET is added to them, after limiting them to LAST if that is non-nil.
Segments that are not found in TEXT are ignored."
  (let ((position 0)
        (case-fold-search nil))
    (seq-doseq (segment segments)
      (let ((part (string-trim (gethash "text" segment ""))))
        (when (and (not (string-empty-p part))
                   (string-match (regexp-quote part) text position))
          (setq position (match-end 0))
          (add-text-properties (match-beginning 0) position
                               (cl-loop for (property key) in '((whisper-start "start")
                                                                (whisper-end "end"))
                                        for time = (gethash key segment)
                                        when (numberp time)
                                        append (list property
                                                     (+ offset (if last (min last time) time))))
                               text))))
    text))

(defun whisper--pre-process-json-output ()
  "Parse JSON output in current buffer and replace it in-place with text.
Signal an error with the server's message if there is no transcribed text."
  (goto-char (point-min))
  (let* ((response (ignore-errors (json-parse-buffer)))
         (text (and (hash-table-p response) (gethash "text" response))))
    (unless (stringp text)
      (let* ((err (and (hash-table-p response) (gethash "error" response)))
             ;; Usually {"error": {"message": "..."}}, but some servers use {"error": "..."}
             (msg (if (hash-table-p err) (gethash "message" err) err))
             ;; Some proxying servers nest the more specific backend error in details
             (nested (and (hash-table-p err)
                          (ignore-errors
                            (gethash "message"
                                     (gethash "error"
                                              (gethash "response"
                                                       (gethash "details" err))))))))
        (error "Whisper server error: %s"
               (cond
                ((and (stringp msg) (stringp nested)) (format "%s: %s" msg nested))
                ((stringp msg) msg)
                ((= (buffer-size) 0) "empty response")
                (t (truncate-string-to-width (string-trim (buffer-string)) 500 nil nil t))))))
    (erase-buffer)
    (let ((segments (gethash "segments" response)))
      (insert (if (vectorp segments)
                  (whisper--add-timestamps
                   text segments (if whisper--live (whisper--live-seconds whisper--live) 0))
                text)))))

(defun whisper--pre-process-text-output ()
  "Trim whitespace from output in current buffer."
  (goto-char (point-min))
  (skip-chars-forward " \n")
  (when (> (point) (point-min))
    (delete-region (point-min) (point)))
  (goto-char (point-max))
  (skip-chars-backward " \n")
  (when (> (point-max) (point))
    (delete-region (point) (point-max))))

(defun whisper--insert-text (text)
  "Insert transcribed TEXT in current buffer according to context."
  (let ((mode major-mode))
    (cond
     ((eq mode 'ghostel-mode) (when (fboundp 'ghostel-send-string)
                                (ghostel-send-string text)))
     ((eq mode 'vterm-mode) (when (fboundp 'vterm-send-string)
                              (vterm-send-string text)))
     ((eq mode 'eat-mode) (when (and (fboundp 'eat-term-send-string) eat-terminal)
                            (eat-term-send-string eat-terminal text)))
     ((eq mode 'exwm-mode) (when (fboundp 'exwm-input--fake-key)
                             (kill-new text)
                             (exwm-input--fake-key ?\C-v)
                             (setq kill-ring (cdr kill-ring)
                                   kill-ring-yank-pointer kill-ring)))
     (t (insert text)))))

(defun whisper--separate (text)
  "Return TEXT with what is needed between it and what was inserted before."
  (cond ((not whisper--inserted) text)
        ((string-match-p "[[:space:]]\\'" whisper--inserted) (string-trim-left text))
        (t (substring (whisper--join whisper--inserted text) (length whisper--inserted)))))

(defun whisper--insert-at-marker (text)
  "Insert TEXT after what is already inserted, and place the cursor.
While recording, the cursor follows the text if it was at the end of it.  When
done, it is placed according to `whisper-return-cursor'."
  (with-current-buffer (marker-buffer whisper--end-marker)
    (let* ((start (marker-position whisper--end-marker))
           (following (= (point) start))
           (windows (cl-remove-if-not (lambda (window) (= (window-point window) start))
                                      (get-buffer-window-list nil nil t)))
           end-pos)
      (save-excursion
        (save-restriction
          (widen)
          (goto-char start)
          (whisper--insert-text text)
          (setq end-pos (point))))
      (set-marker whisper--end-marker end-pos)
      ;; Unless the buffer has been narrowed to somewhere else
      (when (<= (point-min) start end-pos (point-max))
        (if whisper--live
            (when following
              (goto-char end-pos))
          (pcase whisper-return-cursor
            ((or 'start 't) (goto-char whisper--marker))
            ('end (goto-char end-pos))
            ;; Not moved, as seen from before recording
            (_ (when (and following whisper--inserted)
                 (goto-char whisper--marker))))))
      (when (or (not whisper--live) following)
        (dolist (window windows)
          (set-window-point window (point))))
      (setq whisper--inserted text)
      (unless whisper--live
        (run-hooks 'whisper-after-insert-hook)))))

(defun whisper--rescue (text)
  "Keep TEXT, which could not be inserted, in a buffer of its own."
  (unless (string-blank-p text)
    (with-current-buffer (get-buffer-create whisper--rescue-buffer-name)
      (save-excursion
        (goto-char (point-max))
        (insert (string-trim text) "\n\n")))))

(defun whisper--deliver-text (text)
  "Call `whisper--text-function' with TEXT."
  (with-current-buffer (marker-buffer whisper--end-marker)
    (if (whisper--incremental)
        (funcall whisper--text-function text)
      (save-excursion
        (save-restriction
          (widen)
          (goto-char whisper--marker)
          (funcall whisper--text-function text))))))

(defun whisper--handle-transcription-output (pre-processor)
  "Handle transcription output after process finishes.

PRE-PROCESSOR is a function that will be called first thing on the raw output."
  (with-current-buffer (get-buffer whisper--stdout-buffer-name)
    (funcall pre-processor)
    (when whisper--live
      (let ((text (whisper--join (whisper--live-text whisper--live) (buffer-string))))
        (erase-buffer)
        (insert text))
      ;; Before inserting the real text
      (whisper--live-end))
    (when (and (= (buffer-size) 0) (not whisper--inserted))
      ;; Not an error, as this is what some models return for silence
      (message "Whisper command produced no output"))
    (let ((text (whisper--add-prefix (buffer-string))))
      (condition-case err
          (whisper--insert-transcription)
        (error
         (whisper--rescue text)
         (error "%s%s" (error-message-string err)
                (if (string-blank-p text) ""
                  (format ".  The text is in %s" whisper--rescue-buffer-name))))))))

(defun whisper--insert-transcription ()
  "Run hooks on the text in the output buffer, and put it where it belongs."
  (when (and (or whisper--text-function whisper-insert-text-at-point)
             (not (marker-buffer whisper--end-marker)))
    (error "The buffer to insert text in is gone"))
  (with-current-buffer (get-buffer whisper--stdout-buffer-name)
    (goto-char (point-min))
    (when (> (buffer-size) 0)
      (run-hook-wrapped 'whisper-after-transcription-hook
                        (lambda (f)
                          (with-current-buffer (get-buffer whisper--stdout-buffer-name)
                            (save-excursion
                              (funcall f)))
                          nil))
      (when whisper--prefix
        (let ((text (whisper--add-prefix (buffer-string))))
          (erase-buffer)
          (insert text))
        (setq whisper--prefix nil)))
    ;; If the last part is empty, this still places the cursor
    (when (or (> (buffer-size) 0) whisper--inserted)
      (cond
       (whisper--text-function
        (whisper--deliver-text (buffer-string)))
       (whisper-insert-text-at-point
        (whisper--insert-at-marker (whisper--separate (buffer-string))))
       (t
        (with-current-buffer
            (get-buffer-create (funcall whisper-transcription-buffer-name-function))
          (erase-buffer)
          (insert-buffer-substring (get-buffer whisper--stdout-buffer-name))
          (when whisper-display-transcription-buffer
            (display-buffer (current-buffer))
            (visual-line-mode))
          (run-hooks 'whisper-after-insert-hook)))))))

(defun whisper--cleanup-transcription ()
  "Clean up after transcription is finished or killed."
  ;; What was final, but not yet inserted, if the rest could not be transcribed
  (when (and whisper--live (not (string-blank-p (whisper--live-text whisper--live))))
    (whisper--rescue (whisper--add-prefix (whisper--live-text whisper--live)))
    (message "The first part of the text is in %s" whisper--rescue-buffer-name))
  (whisper--live-end)
  (set-marker whisper--marker nil)
  (set-marker whisper--end-marker nil)
  (setq whisper--point-buffer nil)
  (when (get-buffer whisper--stdout-buffer-name) (kill-buffer whisper--stdout-buffer-name))
  (when (get-buffer whisper--stderr-buffer-name) (kill-buffer whisper--stderr-buffer-name))
  (whisper--setup-mode-line :hide 'transcribing)
  ;; Clear our progress message, but not one about the result
  (when (string-prefix-p "[-] " (or (current-message) ""))
    (message nil)))

(defun whisper--curl-error-message (exit-code)
  "Return a description of the curl failure that resulted in EXIT-CODE."
  (let ((stderr (get-buffer whisper--stderr-buffer-name)))
    ;; Stderr is read through a separate pipe, so its output may still be pending
    (when-let* ((proc (and stderr (get-buffer-process stderr))))
      (accept-process-output proc 0.2))
    (or (when stderr
          (with-current-buffer stderr
            (goto-char (point-min))
            (when (re-search-forward "^curl: .+$" nil t)
              (match-string-no-properties 0))))
        (format "curl exited with code %d" exit-code))))

(defun whisper--start-curl (arguments headers &rest options)
  "Start curl with ARGUMENTS and HEADERS, and return the process.
OPTIONS are for `make-process'."
  (let ((process (apply #'make-process
                        ;; Other users can see arguments, and one of the headers
                        ;; can have an API key
                        :command `("curl" "-H" "@-" ,@arguments)
                        :connection-type 'pipe
                        :coding 'utf-8
                        options)))
    ;; Unless it has already failed, which its sentinel handles
    (ignore-errors
      (process-send-string process (mapconcat (lambda (header) (concat header "\n")) headers ""))
      (process-send-eof process))
    process))

(defun whisper--process-curl-request (url headers params)
  "Make curl request to URL with HEADERS and PARAMS and process response."
  (whisper--start-curl
   `("-sS" ,url ,@(mapcan (lambda (p) (list "-F" p)) params))
   headers
   :name "whisper-curl"
   :buffer (get-buffer-create whisper--stdout-buffer-name)
   :stderr (get-buffer-create whisper--stderr-buffer-name)
   :sentinel (lambda (process event)
               (unwind-protect
                   (cond
                    ;; Status is `signal' rather than `exit' when user cancels, which isn't an error
                    ((and (eq (process-status process) 'exit)
                          (/= (process-exit-status process) 0))
                     (error "Whisper request failed: %s"
                            (whisper--curl-error-message (process-exit-status process))))
                    ((and (get-buffer whisper--stdout-buffer-name)
                          (string-equal "finished\n" event))
                     (whisper--handle-transcription-output #'whisper--pre-process-json-output)))
                 (whisper--cleanup-transcription)))))

(defun whisper--request (file timestamps)
  "Return the URL, headers and parameters of a request to transcribe FILE.
If TIMESTAMPS is non-nil, ask for the times of segments and words."
  (if (eq whisper-server-mode 'openai)
      (list (file-name-concat whisper-openai-api-baseurl
                              "v1/audio/"
                              (if whisper-translate
                                  "translations"
                                "transcriptions"))
            (list (concat "Authorization: Bearer " whisper-openai-api-key)
                  "Content-Type: multipart/form-data")
            `(,(concat "file=@" file)
              ,(concat "model=" whisper-openai-model)
              ,@(when timestamps '("response_format=verbose_json"))
              ,@(unless whisper-translate (list (concat "language=" whisper-language)))))
    (list (file-name-concat (whisper--server-base-url) "inference")
          (list "Content-Type: multipart/form-data")
          (list (concat "file=@" file)
                "temperature=0.0"
                "temperature_inc=0.2"
                (if timestamps
                    "response_format=verbose_json"
                  "response_format=json")
                ;; Also when false, as a local server may have been started with it
                (concat "translate=" (if whisper-translate "true" "false"))
                (concat "language=" whisper-language)))))

(defun whisper--transcribe-via-openai ()
  "Transcribe audio using OpenAI's Whisper API."
  (unless whisper-openai-api-key
    (error "OpenAI API key not set.  Please set whisper-openai-api-key"))
  (when (and whisper-translate (string= whisper-openai-model "gpt-4o-transcribe"))
    (error "\"gpt-4o-transcribe\" can't translate; please use \"whisper-1\" in `whisper-openai-model'"))
  (message "[-] Transcribing/Translating via OpenAI Whisper API")
  (whisper--setup-mode-line :show 'transcribing)
  (setq whisper--transcribing-process
        (apply #'whisper--process-curl-request
               (whisper--request whisper--temp-file whisper-segment-timestamps))))

(defun whisper--transcribe-via-local-server (&optional skip-start)
  "Transcribe audio using a whisper.cpp server.

When SKIP-START is non-nil, do not attempt to start a local server."
  (message "[-] Transcribing via %s server" (if skip-start "remote" "local"))
  (whisper--setup-mode-line :show 'transcribing)
  (unless skip-start
    (whisper--ensure-server))
  (setq whisper--transcribing-process
        (apply #'whisper--process-curl-request
               (whisper--request whisper--temp-file whisper-segment-timestamps))))

(defun whisper--command-error-message (exit-code)
  "Return the last messages of the command that failed with EXIT-CODE."
  (let* ((stderr (get-buffer whisper--stderr-buffer-name))
         (process (and stderr (get-buffer-process stderr))))
    ;; Its last output may still be pending
    (when process
      (while (accept-process-output process 0.1)))
    (let ((lines (when stderr
                   (cl-remove-if (lambda (line)
                                   (or (string-blank-p line)
                                       (string-prefix-p "whisper_print_progress" line)
                                       (string-match-p "\\`Process .* finished\\'" line)))
                                 (split-string (with-current-buffer stderr (buffer-string)) "\n")))))
      (if lines
          (string-join (last lines 3) "\n")
        (format "exited with code %d" exit-code)))))

(defun whisper--transcribe-via-subprocess ()
  "Transcribe audio using local subprocess."
  (message "[-] Transcribing/Translating audio")
  (setq whisper--using-whispercpp (whisper--using-whispercpp-p))
  (whisper--setup-mode-line :show 'transcribing)
  (setq whisper--transcribing-process
        (make-process
         :name "whisper-transcribing"
         :command (whisper-command whisper--temp-file)
         :connection-type nil
         :buffer (get-buffer-create whisper--stdout-buffer-name)
         :stderr (if (and whisper-show-progress-in-mode-line whisper--using-whispercpp)
                     (make-pipe-process
                      :name "whisper-stderr"
                      :buffer (get-buffer-create whisper--stderr-buffer-name)
                      :noquery t
                      :filter #'whisper--get-whispercpp-progress)
                   (get-buffer-create whisper--stderr-buffer-name))
         :coding 'utf-8
         :sentinel (lambda (process event)
                     (unwind-protect
                         (cond
                          ;; Status is `signal' when user cancels, which isn't an error
                          ((and (eq (process-status process) 'exit)
                                (/= (process-exit-status process) 0))
                           (error "Transcribing failed: %s"
                                  (whisper--command-error-message (process-exit-status process))))
                          ((and (get-buffer whisper--stdout-buffer-name)
                                (string-equal "finished\n" event))
                           (whisper--handle-transcription-output #'whisper--pre-process-text-output)))
                       (whisper--cleanup-transcription))))))

(defun whisper--transcribe-audio ()
  "Start audio transcribing process in the background."
  (let (started)
    (unwind-protect
        (progn
          (pcase whisper-server-mode
            ('local (whisper--transcribe-via-local-server))
            ('remote (whisper--transcribe-via-local-server t))
            ('openai (whisper--transcribe-via-openai))
            ('nil (whisper--transcribe-via-subprocess)))
          (setq started t))
      (unless started
        (whisper--cleanup-transcription)))))

(defun whisper--check-model-consistency ()
  "Check if chosen language and model are consistent."
  (when (and (not (string-equal "en" whisper-language))
             (string-suffix-p ".en" whisper-model))
    (error "Use generic model (non .en version) for non-English languages"))

  (unless (or (= 2 (length whisper-language))
              (rassoc whisper-language whisper--languages))
    (error (concat "Unknown language shortcode. If unsure use 'auto'. For full list, see: "
                   "https://github.com/ggerganov/whisper.cpp/blob/master/whisper.cpp")))

  (let ((model-pattern (rx (seq bol
                                (or "tiny" "base" "small" "medium"
                                    (seq "large" (opt (seq "-v" (any "1-3") (opt "-turbo")))))
                                (opt (seq "." (= 2 (any "a-z"))))
                                eol)))
        (quantization-pattern (rx (or "q4_0" "q4_1" "q4_k" "q5_0" "q5_1" "q5_k" "q6_k" "q8_0"))))
    (unless (string-match-p model-pattern whisper-model)
      (error (concat "Speech recognition model " whisper-model " not recognised. For the list, see: "
                     "https://github.com/ggerganov/whisper.cpp/tree/master/models")))
    (when whisper-quantize
      (unless (string-match-p quantization-pattern whisper-quantize)
        (error "Quantization format not recognized")))))

(defun whisper--model-file (quantized)
  "Return path of QUANTIZED model file relative to `whisper-install-directory'."
  (let ((base (concat
               (expand-file-name (file-name-as-directory whisper-install-directory))
               "whisper.cpp/"))
        (name (if quantized (concat whisper-model "-" whisper-quantize) whisper-model)))
    (concat base "models/ggml-" name ".bin")))

(defun whisper--clean-up-install (base)
  "Delete what `whisper--install-step' left unfinished in BASE, but nothing else."
  (pcase whisper--install-step
    ('build
     (when (and (not (eq whisper-install-whispercpp 'manual))
                ;; double check to be sure before cleaning up
                (file-directory-p base)
                (string-suffix-p "/whisper.cpp/" base))
       (delete-directory base t)))
    ;; Partial files would be taken for models
    ('download (delete-file (whisper--model-file nil)))
    ('quantize (delete-file (whisper--model-file t)))))

(defun whisper--check-install-and-run (buffer status)
  "Run whisper after ensuring installation correctness.

This is a horrible function, and in time due a rewrite.  But for now I find this
amusing and a little bit instructive as to how it became a mess.

To conduct and display installation progress, `compilation-mode' is used because
it's asynchronous and most importantly capable of handling progress output
of programs like wget.  However the asynchronicity comes with some complexity
cost when more than one tasks are run (but only one after another), as there is
no built-in async/await support, so need to use callbacks instead.

That is done by adding the callback to `compilation-finish-functions'.  Arguably
it would be simpler to use one function per task and then chain these callbacks.
However personally I preferred to logically group these together and handle
synchronisation and cleaning up in one place, hence this big function.

Conventionally, these callbacks are going to be called by passing current
compilation-buffer in BUFFER and what event triggered the callback in STATUS so
that's the function signature here.  Checking if BUFFER is indeed originating
from this particular compilation buffer and not something the user have running
elsewhere is necessary.  It's possible to make the hook buffer local, but
compilation command starts before the hook could be added so I have some
theoretical concern about possible race condition in that approach.

Small Downside of re-using same function is that we need to differentiate
whether this run is a callback or first normal call, that's what the made up
status \"whisper-start\" does.

The unfortunate price of asynchronicity is that this breaks dynamic binding
because call stack is disrupted, callbacks are executed at a later time outside
of the original dynamic context.  The fault not only lies here, but ultimately
`make-process' itself is async, so it will likely take some insane hacks that
escapes me right now, to get let bindings work like synchronous code."
  (catch 'early-return
    (unless (string-equal "whisper-start" status)
      ;; shouldn't do anything when triggered by compilation buffers from elsewhere
      (unless (eq buffer whisper--compilation-buffer)
        (throw 'early-return nil))

      ;; being here means this compilation job either finished or was interrupted
      (remove-hook 'compilation-finish-functions #'whisper--check-install-and-run)
      (when (string-equal "finished\n" status)
        (kill-buffer whisper--compilation-buffer)))

    (let ((base (concat
                 (expand-file-name (file-name-as-directory whisper-install-directory))
                 "whisper.cpp/"))
          (old-bin-name (if (eq system-type 'windows-nt) "main.exe" "main"))
          (bin-name (if (eq system-type 'windows-nt) "whisper-cli.exe" "whisper-cli"))
          (compilation-buffer-name-function '(lambda (_) whisper--compilation-buffer-name)))

      (setq whisper--install-path base)

      (when (and (not (or (string-equal "interrupt\n" status)
                          (string-prefix-p "exited abnormally with code" status)))
                 (not (or (file-exists-p (concat base old-bin-name)) ;; old location
                          (file-exists-p (concat base "build/bin/" bin-name)))))

        (when (eq whisper-install-whispercpp 'manual)
          (error (format "Couldn't find whisper.cpp install at: %s" base)))

        (if (yes-or-no-p (format "Couldn't find whisper.cpp, install it at: %s ?" base))
            (let ((make-commands
                   (concat
                    "mkdir -p " whisper-install-directory " && "
                    "cd " whisper-install-directory " && "
                    "git clone https://github.com/ggerganov/whisper.cpp && "
                    "cd whisper.cpp && "
                    "CLICOLOR=0 cmake -B build && "
                    "CLICOLOR=0 cmake --build build -j --config Release")))
              (setq whisper--compilation-buffer (get-buffer-create whisper--compilation-buffer-name))
              (add-hook 'compilation-finish-functions #'whisper--check-install-and-run)
              (setq whisper--install-step 'build)
              (compile make-commands)
              (throw 'early-return nil))
          (error "Needs whisper.cpp to be installed")))

      (when (and (not (file-exists-p (whisper--model-file nil)))
                 (not (or (string-equal "interrupt\n" status)
                          (string-prefix-p "exited abnormally with code" status))))
        (if (yes-or-no-p (format "Speech recognition model \"%s\" isn't available, download now?" whisper-model))
            (let ((make-commands
                   (concat
                    "cd " base " && "
                    "models/download-ggml-model.sh " whisper-model)))
              (setq whisper--compilation-buffer (get-buffer-create whisper--compilation-buffer-name))
              (add-hook 'compilation-finish-functions #'whisper--check-install-and-run)
              (setq whisper--install-step 'download)
              (compile make-commands)
              (throw 'early-return nil))
          (error "Needs speech recognition model to run whisper")))

      (when (and whisper-quantize
                 (not (file-exists-p (whisper--model-file t)))
                 (not (or (string-equal "interrupt\n" status)
                          (string-prefix-p "exited abnormally with code" status))))
        (if (not (file-exists-p (concat base "build/bin/quantize")))
            (let ((make-commands
                   (concat
                    "cd " base " && "
                    "make quantize" " && "
                    "echo 'Quantizing the model....'" " && "
                    "./build/bin/quantize " (whisper--model-file nil) " " (whisper--model-file t) " " whisper-quantize)))
              (setq whisper--compilation-buffer (get-buffer-create whisper--compilation-buffer-name))
              (add-hook 'compilation-finish-functions #'whisper--check-install-and-run)
              (setq whisper--install-step 'quantize)
              (compile make-commands)
              (throw 'early-return nil))
          (let ((quantize-command
                 (concat (concat base "build/bin/quantize")
                         " " (whisper--model-file nil) " " (whisper--model-file t) " " whisper-quantize)))
            (message "Running quantize binary...")
            (shell-command quantize-command)
            (throw 'early-return nil))))

      (when (or (string-equal "interrupt\n" status)
                (string-prefix-p "exited abnormally with code" status))
        (whisper--clean-up-install base)
        (if (string-equal "interrupt\n" status)
            (message "Installation interrupted, cleaned up.")
          (message (pcase whisper--install-step
                     ('download "Couldn't download the model.")
                     ('quantize "Couldn't quantize the model.")
                     (_ "Couldn't compile whisper.cpp. Check that you have Git, a C++ compiler and CMake installed.")))
          (display-buffer whisper--compilation-buffer))
        (throw 'early-return nil))

      (when (string-equal "finished\n" status)
        (unless (or whisper--ffmpeg-input-file
                    (yes-or-no-p "Speech recognition model download completed, want to record audio now?"))
          (throw 'early-return nil)))

      ;; finally
      (whisper--record-audio))))

(defun whisper-recording-p ()
  "Predicate function to check if whisper is currently recording."
  (process-live-p whisper--recording-process))

(defun whisper-transcribing-p ()
  "Predicate function to check if whisper is currently transcribing."
  (process-live-p whisper--transcribing-process))

;;;###autoload
(defun whisper-run (&optional arg)
  "Transcribe/translate audio using whisper.

When ARG is given, uses a local file as input.  Otherwise records the audio.

This is a dwim function that does different things depending on current state:

- When inference engine (whisper.cpp) isn't installed, installs it first.
- When speech recognition model isn't available, downloads it.
- When installation/download is already in progress, cancels those.
- When installation is valid, starts recording audio.
- When recording is in progress, stops it and starts transcribing.
- When transcribing is in progress, cancels it."
  (interactive "P")
  (if (process-live-p whisper--transcribing-process)
      (let ((process whisper--transcribing-process))
        (when (and (yes-or-no-p "A transcribing job is already in progress, kill it?")
                   ;; It may have finished in the meantime
                   (process-live-p process))
          (kill-process process)))

    (cond
     ((process-live-p whisper--recording-process)
      (interrupt-process whisper--recording-process))
     ((and (buffer-live-p whisper--compilation-buffer)
           (process-live-p (get-buffer-process whisper--compilation-buffer)))
      (when-let* ((proc (get-buffer-process whisper--compilation-buffer)))
	    (interrupt-process proc)))
     (t
      (setq whisper--point-buffer (current-buffer)
            whisper--text-function whisper-text-function
            whisper--save-recording whisper-save-recordings)
      (run-hooks 'whisper-before-transcription-hook)
      (when (and whisper-install-whispercpp
                 (not (memq whisper-server-mode '(openai remote))))
        (whisper--check-model-consistency))
      (setq-default
       whisper--ffmpeg-input-file
       (pcase arg
         ('nil nil)
         ('(4)
          (when-let* ((file (expand-file-name (read-file-name "Media file: " nil nil t))))
            (unless (file-readable-p file)
              (error "Media file doesn't exist or isn't readable"))
            file))
         ((and (pred file-readable-p) file) file)))
      (setq whisper--using-whispercpp nil)
      (cond
       ;; For remote/API modes, skip whisper.cpp installation check
       ((memq whisper-server-mode '(remote openai))
        (whisper--record-audio))
       ;; For local whisper.cpp mode (both server and direct)
       (whisper-install-whispercpp
        (whisper--check-install-and-run nil "whisper-start"))
       ;; In local server mode, even if whisper-install-whispercpp is nil, we still need the server binary
       ((eq whisper-server-mode 'local)
        (if (file-exists-p (whisper--find-whispercpp-server))
            (whisper--record-audio)
          (error "Couldn't find whisper-server binary at %s" (whisper--find-whispercpp-server))))
       ;; Otherwise: this is not server mode, and user is bringing their own inference engine
       (t
        ;; We still check that their command exists
        (let ((command (car (whisper-command whisper--temp-file))))
          (if (or (file-exists-p command)
                  (executable-find command))
              (whisper--record-audio)
            (error (format "Couldn't find %s in PATH, nor is it a file" command))))))))))

;;;###autoload
(defun whisper-stop ()
  "Stop recording and transcribe it, or cancel transcribing after asking.
Unlike `whisper-run', this never starts a new recording."
  (interactive)
  (if (or (whisper-recording-p) (whisper-transcribing-p))
      (whisper-run)
    (message "Not recording or transcribing")))

;;;###autoload
(defun whisper-file ()
  "Transcribe/translate local file using whisper."
  (interactive)
  (let ((current-prefix-arg '(4)))
    (call-interactively #'whisper-run)))

;;;###autoload
(defun whisper-replay ()
  "Play the last recording, for example to check that the microphone works."
  (interactive)
  (unless (executable-find "ffplay")
    (error "Needs ffplay, which is part of FFmpeg, to play recordings"))
  (unless (file-exists-p whisper--temp-file)
    (error "There is no recording to play"))
  (start-process "whisper-replay" nil "ffplay" "-nodisp" "-autoexit"
                 "-loglevel" "error" whisper--temp-file))

(defun whisper--complete-languages ()
  "Returns completion function for interactive language change."
  (let ((completions (mapcar #'car whisper--languages)))
    (lambda (string pred action)
      (if (eq action 'metadata)
          `(metadata (display-sort-function . ,#'identity))
        (complete-with-action action completions string pred)))))

;;;###autoload
(defun whisper-select-language ()
  "Prompt user to select a language and set `whisper-language'."
  (interactive)
  (when-let* ((lang (completing-read "Language: " (whisper--complete-languages)
                                     nil t nil nil
                                     (car (rassoc "auto" whisper--languages))))
              (code (cdr (assoc lang whisper--languages))))
    (setq whisper-language code)
    (message "whisper-language is now set to %s (%s)" lang code)))

(provide 'whisper)
;;; whisper.el ends here
