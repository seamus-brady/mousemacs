;;; -*- lexical-binding: t -*-
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Mousemacs as your whole Emacs setup (~/.emacs.d/init.el).
;;; To use Mousemacs inside another config, see mousemacs/mousemacs.el.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; settings from Options > Save Options and Customize go in custom.el
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))

;; load mousemacs
(add-to-list 'load-path (expand-file-name "mousemacs" user-emacs-directory))
(require 'mousemacs)

;; only one frame - start the server so files opened from outside
;; Emacs go to this one
(require 'server)
(unless (server-running-p)
  (server-start))
(setq ns-pop-up-frames nil)

;; load settings saved with Options > Save Options (or Customize) last,
;; so they override the Mousemacs defaults above
(load custom-file 'noerror)
