;;; mousemacs.el --- A mouse-friendly Emacs  -*- lexical-binding: t -*-

;;; Commentary:
;;
;; Loads all of Mousemacs.  The init.el in the repository does this
;; when Mousemacs is your whole Emacs setup.  To build on Mousemacs in
;; another config instead, put this directory on `load-path' and:
;;
;;   (setq mousemacs-keybindings nil) ; optional, see mousemacs-custom.el
;;   (require 'mousemacs)
;;
;; Loading it doesn't set `custom-file' or start an Emacs server; the
;; config that loads it decides those.

;;; Code:

(require 'mousemacs-custom)
(require 'mousemacs-core)
(require 'mousemacs-theme)
(when mousemacs-keybindings
  (require 'mousemacs-keybinding))
(require 'mousemacs-etc)
(require 'mousemacs-reopen)
(require 'mousemacs-code)
(require 'mousemacs-spelling)
(require 'mousemacs-welcome)

(provide 'mousemacs)

;;; mousemacs.el ends here
