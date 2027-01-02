;;; whisper-cpp.el --- Install and run whisper.cpp  -*- lexical-binding: t; -*-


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

;; Part of whisper.el, which loads this.  It installs whisper.cpp, downloads
;; models for it, and starts its server.  This is not used with other servers.

;;; Code:

(require 'url-parse)
(require 'whisper-languages)

;; From whisper.el, which cannot be required here as it requires this
(declare-function whisper--call-with-session-settings "whisper" (function))
(declare-function whisper--record-audio "whisper" ())
(defvar whisper--ffmpeg-input-file)
(defvar whisper--install-path)
(defvar whisper-install-directory)
(defvar whisper-install-whispercpp)
(defvar whisper-language)
(defvar whisper-model)
(defvar whisper-quantize)
(defvar whisper-server-baseurl)
(defvar whisper-server-host)
(defvar whisper-server-port)
(defvar whisper-translate)
(defvar whisper-use-threads)

;;;; Installation

(defvar whisper--compilation-buffer-name "*whisper-compilation*")
(defvar whisper--compilation-buffer nil)

(defvar whisper--install-step nil
  "What `whisper--compilation-buffer' is for: `build', `download' or `quantize'.")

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
      (whisper--call-with-session-settings #'whisper--record-audio))))

;;;; Server

(defvar whisper--server-process nil)

;; Kill server process when Emacs exits
(add-hook 'kill-emacs-hook
          (lambda ()
            (when (process-live-p whisper--server-process)
              (delete-process whisper--server-process))))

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

(provide 'whisper-cpp)
;;; whisper-cpp.el ends here
