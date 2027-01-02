;;; whisper.el --- Dictation and transcription -*- lexical-binding: t; -*-

;; Copyright (C) 2022 Imran Khan.

;; Author: Imran Khan <imran@khan.ovh>
;; Maintainer: Peter Gille
;; URL: https://github.com/petergil/whisper.el
;; Version: 0.5.0
;; Package-Requires: ((emacs "28.1"))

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
;; Dictation and transcription for Emacs, with a live preview, voice commands
;; (whisper-voice.el) and transcription of meetings (whisper-transcribe.el).
;;
;; Speech is recognised by a server with an OpenAI compatible API, which can run
;; on your own computer, or by whisper.cpp, which can be installed automatically.
;; See: https://github.com/ggerganov/whisper.cpp
;;
;; This is a fork of https://github.com/natrys/whisper.el by Imran Khan.
;;
;;; Code:

(require 'ansi-color)
(require 'cl-lib)
(require 'url-parse)
(require 'whisper-languages)
(require 'whisper-live)

;; Defined further down, or in other packages
(defvar whisper--install-path)
(defvar eat-terminal)

;;; User facing options

(defgroup whisper ()
  "Dictation and transcription."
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

(defcustom whisper-paragraph-pause nil
  "Number of seconds of pause that start a new paragraph, or nil for never.
This is only after what looks like the end of a sentence.  It is never done in
terminals and EXWM windows, where a new line could run what has been said.

The server has to say when words or segments were said, as for
`whisper-segment-timestamps', and correctly so.  Some models instead say that
there are no pauses, and then this has no effect."
  :type '(choice (const :tag "Never" nil) number)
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
`whisper--session-end-marker' of `whisper--session' instead of at point.
The property `whisper-preview' can be a function that is called with the text of
a preview, and returns what to show."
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

(cl-defstruct whisper--session
  "State of a recording, from when it starts until its text is inserted."
  (buffer nil :documentation "Buffer where it was started.")
  (settings nil :documentation "Alist from `whisper--special-settings'.")
  (text-function nil :documentation "Value of `whisper-text-function'.")
  (save nil :documentation "Value of `whisper-save-recordings'.")
  (saved-file nil :documentation "Where to save the recording, or nil to not do so.")
  (prefix nil :documentation "What to insert before the text, or nil if nothing remains.")
  (marker (make-marker) :documentation "Where recording was started.")
  (end-marker (make-marker) :documentation "Where to insert text next.")
  (inserted nil :documentation "The last text inserted, or nil if there is none yet.")
  (started nil :documentation "When recording started, as from `float-time'.")
  (marks nil :documentation "Times marked in the recording, for MARKS-FUNCTION.")
  (marks-function nil :documentation "Function to add properties for MARKS to text.
It is called with the text, its segments from the server or nil, and the time
where it starts.  If the text is to be split, it is also called with a cons of
the position and time of that, and returns nil if it must not be split there.
For a preview it is called with `preview', and returns such a cons if the text
should be split at once."))

(defvar whisper--session nil
  "The `whisper--session' of the current recording, or nil if there is none.")
(defvar whisper--compilation-buffer nil)

(defvar whisper--install-step nil
  "What `whisper--compilation-buffer' is for: `build', `download' or `quantize'.")

(defvar whisper--recording-process nil)
(defvar whisper--transcribing-process nil)
(defvar whisper--server-process nil)

;; Kill server process when Emacs exits
(add-hook 'kill-emacs-hook
          (lambda ()
            (when (process-live-p whisper--server-process)
              (delete-process whisper--server-process))))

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
    ;; For the size of the file to tell how much has been recorded so far
    "-flush_packets" "1"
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


(defun whisper--join (before after)
  "Return the texts BEFORE and AFTER with a space between if needed."
  (if (and (string-match-p "[^[:space:]。！？]\\'" before)
           (string-match-p "\\`[^[:space:]]" after))
      (concat before " " after)
    (concat before after)))

(defun whisper--incremental ()
  "Return non-nil if text can be inserted before recording has ended.
If it is a function, it tells if the text can be split after its argument."
  (let ((text-function (whisper--session-text-function whisper--session)))
    (if text-function
        (and (symbolp text-function)
             (get text-function 'whisper-incremental))
      whisper-insert-text-at-point)))

(defun whisper--modification-time ()
  "Return when `whisper--temp-file' was modified, or nil if it does not exist."
  (file-attribute-modification-time (file-attributes whisper--temp-file)))

(defconst whisper--settings
  '(whisper-display-transcription-buffer
    whisper-insert-text-at-point
    whisper-language
    whisper-live-preview
    whisper-live-preview-interval
    whisper-live-preview-split
    whisper-model
    whisper-openai-api-baseurl
    whisper-openai-api-key
    whisper-openai-model
    whisper-paragraph-pause
    whisper-quantize
    whisper-return-cursor
    whisper-segment-timestamps
    whisper-server-baseurl
    whisper-server-host
    whisper-server-mode
    whisper-server-port
    whisper-show-progress-in-mode-line
    whisper-transcription-buffer-name-function
    whisper-translate
    whisper-use-threads)
  "Settings that can be different for one recording.")

(defun whisper--special-settings ()
  "Return an alist of `whisper--settings' that only apply here and now.
These are bound by the caller, or local to the current buffer, and so would be
lost when the recording has ended."
  (cl-loop for setting in whisper--settings
           for value = (symbol-value setting)
           unless (equal value (default-toplevel-value setting))
           collect (cons setting value)))

(defun whisper--call-with-session-settings (function)
  "Call FUNCTION with the settings that are special for this recording."
  (let ((settings (and whisper--session (whisper--session-settings whisper--session))))
    (if (not settings)
        (funcall function)
      ;; Where none of them are local, as binding them would then only affect
      ;; that buffer
      (with-temp-buffer
        (cl-progv (mapcar #'car settings) (mapcar #'cdr settings)
          (funcall function))))))

(defmacro whisper--with-session-settings (&rest body)
  "Evaluate BODY with the settings that are special for this recording.
For what runs later than the command that started it."
  ;; Not t, as BODY becomes a function of its own
  (declare (indent 0) (debug (def-body)))
  `(whisper--call-with-session-settings (lambda () ,@body)))

(defun whisper--add-prefix (text)
  "Return TEXT after the prefix, if there is one and TEXT is not blank."
  (let ((prefix (whisper--session-prefix whisper--session)))
    (if (and prefix (string-match-p "[^[:space:]]" text))
        (concat prefix (string-trim-left text))
      text)))

(defun whisper--prepare-saving (session)
  "Decide where to save the recording for SESSION, if anywhere."
  (when-let* (((whisper--session-save session))
              ((not whisper--ffmpeg-input-file))
              (buffer (whisper--session-buffer session))
              ;; Indirect buffers, as when capturing with Org, have no file
              (file (buffer-file-name (or (buffer-base-buffer buffer) buffer)))
              (time (format-time-string whisper-save-recordings-format)))
    (when (string-search "/" time)
      (user-error "`whisper-save-recordings-format' cannot contain \"/\""))
    (cl-loop for n from 0
             for name = time then (format "%s-%d" time n)
             for path = (expand-file-name (concat name ".wav") (file-name-directory file))
             unless (file-exists-p path)
             return (setf (whisper--session-saved-file session) path
                          (whisper--session-prefix session) (concat name ": ")))))

(defun whisper--save-recording (session)
  "Save the recording for SESSION, which has just ended, if it is to be saved."
  (when-let* ((file (whisper--session-saved-file session)))
    (condition-case err
        (copy-file whisper--temp-file file)
      (error
       ;; Not a message, which would be replaced at once
       (display-warning 'whisper (format "Could not save the recording as %s: %s"
                                         file (error-message-string err)))
       (setf (whisper--session-prefix session) nil)))))

(defun whisper--recording-ended (process event old-time)
  "Transcribe what PROCESS, which has ended with EVENT, has recorded.
OLD-TIME is `whisper--modification-time' from before it was started."
  (whisper--setup-mode-line :hide 'recording)
  (let ((output (whisper--take-ffmpeg-output process))
        (file (whisper--live-stop)))
    (cond
     ((not (member event '("finished\n"
                           ;; this is would be sane
                           "terminated\n"
                           ;; but this is reality
                           "exited abnormally with code 255\n"
                           ;; or this, just after starting
                           "interrupt\n")))
      (whisper--cleanup-transcription)
      (error "FFmpeg failed to %s: %s"
             (if whisper--ffmpeg-input-file "convert given file" "record audio")
             (if (string-prefix-p "exited" event) output (string-trim event))))
     ((equal old-time (whisper--modification-time))
      ;; The file is still the previous recording
      (whisper--cleanup-transcription)
      (message "Stopped before anything was recorded%s"
               (if (equal output "no output") "" (concat ": " output))))
     (t
      (set-file-modes whisper--temp-file #o600 'nofollow)
      (whisper--save-recording whisper--session)
      (if file
          (let ((whisper--temp-file file))
            (whisper--transcribe-audio))
        ;; All that was said is already transcribed
        (get-buffer-create whisper--stdout-buffer-name)
        (unwind-protect
            (whisper--handle-transcription-output #'ignore)
          (whisper--cleanup-transcription)))))))

(defun whisper--record-audio ()
  "Start audio recording process in the background."
  (let ((session whisper--session))
    (when (or whisper-insert-text-at-point (whisper--session-text-function session))
      (with-current-buffer (whisper--session-buffer session)
        (set-marker (whisper--session-marker session) (point))
        (set-marker (whisper--session-end-marker session) (point))))
    (whisper--prepare-saving session)
    (if whisper--ffmpeg-input-file
        (message "[*] Pre-processing media file")
      (message (if (and (whisper--session-save session)
                        (not (whisper--session-saved-file session)))
                   "[*] Recording audio (not to be saved, as this buffer has no file)"
                 "[*] Recording audio"))
      (whisper--setup-mode-line :show 'recording)))
  (if (string-equal whisper--ffmpeg-input-file whisper--temp-file)
      (whisper--transcribe-audio)
    (let ((old-time (whisper--modification-time)))
      (setf (whisper--session-started whisper--session) (float-time))
      (setq whisper--recording-process
            (make-process
             :name "whisper-recording"
             :command (whisper--record-command whisper--temp-file)
             :connection-type nil
             :buffer (generate-new-buffer " *whisper-ffmpeg*")
             :sentinel (lambda (process event)
                         (whisper--with-session-settings
                           (whisper--recording-ended process event old-time)))))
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
                       (memq (buffer-local-value 'major-mode
                                                 (whisper--session-buffer whisper--session))
                             '(ghostel-mode vterm-mode eat-mode exwm-mode)))))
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
      (when (vectorp segments)
        (whisper--find-paragraphs
         text segments (if whisper--live (whisper--live-seconds whisper--live) 0)))
      (when-let* ((function (and whisper--session
                                 (whisper--session-marks-function whisper--session))))
        (funcall function text (and (vectorp segments) segments)
                 (if whisper--live (whisper--live-seconds whisper--live) 0)))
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
  (let ((before (whisper--session-inserted whisper--session)))
    (cond ((not before) text)
          ((string-match-p "[[:space:]]\\'" before) (string-trim-left text))
          (t (substring (whisper--join before text) (length before))))))

(defun whisper--insert-at-marker (text)
  "Insert TEXT after what is already inserted, and place the cursor.
While recording, the cursor follows the text if it was at the end of it.  When
done, it is placed according to `whisper-return-cursor'."
  (with-current-buffer (marker-buffer (whisper--session-end-marker whisper--session))
    (let* ((marker (whisper--session-marker whisper--session))
           (end-marker (whisper--session-end-marker whisper--session))
           (start (marker-position end-marker))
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
      (set-marker end-marker end-pos)
      ;; Unless the buffer has been narrowed to somewhere else
      (when (<= (point-min) start end-pos (point-max))
        (if whisper--live
            (when following
              (goto-char end-pos))
          (pcase whisper-return-cursor
            ((or 'start 't) (goto-char marker))
            ('end (goto-char end-pos))
            ;; Not moved, as seen from before recording
            (_ (when (and following (whisper--session-inserted whisper--session))
                 (goto-char marker))))))
      (when (or (not whisper--live) following)
        (dolist (window windows)
          (set-window-point window (point))))
      (setf (whisper--session-inserted whisper--session) text)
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
  "Call the function for the text of this recording with TEXT."
  (let ((text-function (whisper--session-text-function whisper--session)))
    (with-current-buffer (marker-buffer (whisper--session-end-marker whisper--session))
      (if (whisper--incremental)
          (funcall text-function text)
        (save-excursion
          (save-restriction
            (widen)
            (goto-char (whisper--session-marker whisper--session))
            (funcall text-function text)))))))

(defun whisper--insert-part (text)
  "Run hooks on TEXT, the next part of what is being said, and insert it."
  (let ((text (with-temp-buffer
                (insert (whisper--break-paragraphs text))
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
      (if (whisper--session-text-function whisper--session)
          (whisper--deliver-text text)
        (whisper--insert-at-marker (whisper--separate text)))
      (setf (whisper--session-prefix whisper--session) nil))))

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
    (let ((text (buffer-string)))
      (erase-buffer)
      (insert (whisper--break-paragraphs text)))
    (when (and (= (buffer-size) 0) (not (whisper--session-inserted whisper--session)))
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
  (when (and (or (whisper--session-text-function whisper--session) whisper-insert-text-at-point)
             (not (marker-buffer (whisper--session-end-marker whisper--session))))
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
      (when (whisper--session-prefix whisper--session)
        (let ((text (whisper--add-prefix (buffer-string))))
          (erase-buffer)
          (insert text))
        (setf (whisper--session-prefix whisper--session) nil)))
    ;; If the last part is empty, this still places the cursor
    (when (or (> (buffer-size) 0) (whisper--session-inserted whisper--session))
      (cond
       ((whisper--session-text-function whisper--session)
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
  (when whisper--session
    (set-marker (whisper--session-marker whisper--session) nil)
    (set-marker (whisper--session-end-marker whisper--session) nil)
    (setq whisper--session nil))
  (when (get-buffer whisper--stdout-buffer-name) (kill-buffer whisper--stdout-buffer-name))
  (when-let* ((buffer (get-buffer whisper--stderr-buffer-name)))
    ;; Its pipe may still be open, which Emacs would ask about
    (when-let* ((process (get-buffer-process buffer)))
      (set-process-query-on-exit-flag process nil))
    (kill-buffer buffer))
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
               (whisper--with-session-settings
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
                 (whisper--cleanup-transcription))))))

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

(defun whisper--timestamps-p ()
  "Return non-nil if the times of words are needed for the current recording."
  (or whisper-segment-timestamps
      whisper-paragraph-pause
      (and whisper--session (whisper--session-marks whisper--session))))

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
               (whisper--request whisper--temp-file (whisper--timestamps-p)))))

(defun whisper--transcribe-via-local-server (&optional skip-start)
  "Transcribe audio using a whisper.cpp server.

When SKIP-START is non-nil, do not attempt to start a local server."
  (message "[-] Transcribing via %s server" (if skip-start "remote" "local"))
  (whisper--setup-mode-line :show 'transcribing)
  (unless skip-start
    (whisper--ensure-server))
  (setq whisper--transcribing-process
        (apply #'whisper--process-curl-request
               (whisper--request whisper--temp-file (whisper--timestamps-p)))))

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
                     (whisper--with-session-settings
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
                       (whisper--cleanup-transcription)))))))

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
      (whisper--with-session-settings
        (whisper--record-audio)))))

(defun whisper-recording-p ()
  "Predicate function to check if whisper is currently recording."
  (process-live-p whisper--recording-process))

(defun whisper--recorded-seconds ()
  "Return the length of the recording so far."
  ;; The file is the previous recording until FFmpeg opens it.  The size of its
  ;; header does not matter.
  (min (/ (or (file-attribute-size (file-attributes whisper--temp-file)) 0)
          (float whisper--bytes-per-second))
       (- (float-time) (whisper--session-started whisper--session))))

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
- When transcribing is in progress, cancels it.

Settings that are bound around the call to this, or local to the current
buffer, are used for all of the recording.  Those that are set as usual can
still be changed while recording."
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
      (run-hooks 'whisper-before-transcription-hook)
      (setq whisper--session (make-whisper--session
                              :buffer (current-buffer)
                              :settings (whisper--special-settings)
                              :text-function whisper-text-function
                              :save whisper-save-recordings))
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
