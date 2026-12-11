;;; mousemacs-custom.el --- Mousemacs settings  -*- lexical-binding: t -*-

;;; Commentary:
;;
;; Settings that change what Mousemacs sets up.  They can be changed
;; with M-x customize-group RET mousemacs, or set with `setq' before
;; (require 'mousemacs) in a config that uses Mousemacs as a base.

;;; Code:

(defgroup mousemacs nil
  "A mouse-friendly Emacs."
  :group 'convenience
  :prefix "mousemacs-")

(defvar mousemacs-path
  (file-name-directory (or load-file-name buffer-file-name))
  "The directory the Mousemacs files are in.")

(defcustom mousemacs-package-archives
  '(("gnu"    . "https://elpa.gnu.org/packages/")
    ("nongnu" . "https://elpa.nongnu.org/nongnu/")
    ("melpa"  . "https://melpa.org/packages/"))
  "Package archives Mousemacs adds to `package-archives'.
An archive whose name is already in `package-archives' is left as
it is.  Set to nil to leave `package-archives' alone."
  :type '(alist :key-type string :value-type string))

(defcustom mousemacs-keybindings t
  "Non-nil means set up the Mousemacs keys (Ctrl-S save, Ctrl-O open...)."
  :type 'boolean)

(defcustom mousemacs-theme 'mousemacs-default
  "The theme Mousemacs loads, or nil to load no theme."
  :type '(choice (const :tag "None" nil) symbol))

(defcustom mousemacs-font-families
  '("SF Mono" "Menlo" "DejaVu Sans Mono" "Consolas")
  "Fonts for text; the first one that is installed is used.
Set to nil to leave the default font alone."
  :type '(repeat string))

(defcustom mousemacs-font-height (if (eq system-type 'darwin) 140 110)
  "Height of the text font in 1/10 pt, or nil to leave it alone."
  :type '(choice (const :tag "Unchanged" nil) integer))

(defcustom mousemacs-dock-side 'bottom
  "Where the dock goes: `bottom' or `right'.
The dock holds terminals and output (warnings, logs, search results)
as tabs, apart from the files in the editor."
  :type '(choice (const bottom) (const right))
  :group 'mousemacs)

(defcustom mousemacs-dock-size 0.3
  "The dock's share of the frame's height when it first opens at the
bottom.  Drag its edge to resize it; it keeps that size."
  :type 'number
  :group 'mousemacs)

(defcustom mousemacs-dock-width 0.4
  "The dock's share of the frame's width when it first opens on the
right.  Drag its edge to resize it; it keeps that size."
  :type 'number
  :group 'mousemacs)

(provide 'mousemacs-custom)

;;; mousemacs-custom.el ends here
