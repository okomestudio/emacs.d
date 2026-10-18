;;; optimizations.el --- Optimizations  -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Set up optimizations for Emacs.
;;
;;; Code:

(require 'ok)

(use-package emacs
  :custom ((byte-compile-warnings '(cl-functions))
           (jit-lock-defer-time 0.05)
           (package-native-compile t)

           (read-process-output-max (* 4 1024 1024)) ; 4 mb
           (process-adaptive-read-buffering nil)

           (fast-but-imprecise-scrolling t)
           (redisplay-skip-fontification-on-input t)
           (inhibit-compacting-font-caches t)

           (idle-update-delay 1.0))
  :init
  ;; Suppress bidirectional parentheses algorithm for LTR only sessions:
  (setq-default bidi-display-reordering t
                bidi-paragraph-direction 'left-to-right
                bidi-inhibit-bpa t))

(use-package emacs
  ;; Garbage collection.
  :custom (garbage-collection-messages ok-debug)
  :config
  (defun gc-cons-threshold--set-high ()
    (setopt gc-cons-threshold most-positive-fixnum))

  (defun gc-cons-threshold--set-default ()
    (setopt gc-cons-threshold (* 64 1024 1024)))

  :hook ((after-init . (lambda () (run-with-idle-timer 15 t #'garbage-collect)))
         (focus-out . garbage-collect)
         (minibuffer-setup . gc-cons-threshold--set-high)
         (minibuffer-exit . gc-cons-threshold--set-default)))

(use-package on
  ;; Hooks for faster Emacs startup.
  ;;
  ;; The following hooks are made available to tune the timing of
  ;; feature activation:
  ;;
  ;;   - `on-first-input-hook'
  ;;   - `on-first-file-hook'
  ;;   - `on-first-buffer-hook'
  ;;   - `on-switch-buffer-hook'
  ;;   - `on-switch-window-hook'
  ;;   - `on-switch-frame-hook'
  ;;
  :demand t)

(provide 'optimization)
;;; optimizations.el ends here
