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

;; Default text font: SF Mono or Menlo, 13pt on macOS. A font chosen
;; with Options > Set Default Font and saved with Options > Save Options
;; replaces this, because the saved options are loaded last (init.el).
(set-face-attribute 'default nil
                    :height (if (eq system-type 'darwin) 130 110)
                    :weight 'normal)
(let ((family (seq-find (lambda (f) (find-font (font-spec :family f)))
                        '("SF Mono" "Menlo" "DejaVu Sans Mono" "Consolas"))))
  (when family
    (set-face-attribute 'default nil :family family)))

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
