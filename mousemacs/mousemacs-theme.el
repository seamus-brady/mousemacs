;;; -*- lexical-binding: t -*-

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Define mousemacs fonts, colors and theme here.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package spaceline :ensure t)

;; Spaceline - nice powerline theme!
(require 'spaceline-config)
(spaceline-emacs-theme)

;; add your own theme here if you wish for instance...
;;(use-package color-theme-modern :ensure t)
;;(package-initialize)
;;(load-theme 'scintilla t)

(add-to-list 'load-path (expand-file-name "theme" mousemacs-path))
(add-to-list 'custom-theme-load-path (expand-file-name "theme" mousemacs-path))
;;(load-theme 'mousemacs-yellow t)
(load-theme 'mousemacs-default t)

;; set default font - use Droid Sans Mono if it is installed,
;; otherwise keep the system's default monospace font
(set-face-attribute 'default nil :height 105 :weight 'normal)
(when (find-font (font-spec :family "Droid Sans Mono"))
  (set-face-attribute 'default nil :family "Droid Sans Mono"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; mousemacs tab colors
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; the tab bar itself - the same look tabbar had: the proportional
;; system font, about the size of the text (tabbar used 0.8 x 1.3)
(set-face-attribute
 'tab-line nil
 :inherit 'variable-pitch
 :height 1.04
 :slant 'normal
 :weight 'normal
 :background "Gray80"
 :box nil)

;; don't restyle tabs for unsaved or non-file buffers (the built-in
;; styles make them italic); unsaved files are marked with " + "
(setq tab-line-tab-face-functions nil)

;; tabs that are not selected
(set-face-attribute
 'tab-line-tab-inactive nil
 :background "Grey56"
 :foreground "white"
 :box '(:line-width 1 :color "Grey56" :style nil))

;; the selected tab, using the theme background
(dolist (face '(tab-line-tab tab-line-tab-current))
  (set-face-attribute
   face nil
   :background (face-attribute 'default :background)
   :foreground "black"
   :box '(:line-width 1 :color "white" :style nil)))
