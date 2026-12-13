;;; mousemacs-reopen.el --- Reopen files at start-up  -*- lexical-binding: t -*-

;;; Commentary:
;;
;; The files open in the editor when Emacs closes are opened again at
;; the next start, in their tab order, with the same one on screen,
;; and each file opens where you left off in it (`save-place-mode').
;;
;; The list is saved when Emacs closes and whenever a file is opened
;; or closed, so a crash or a force-quit loses little.  Files that have
;; gone, remote files and very large files are skipped.  Files named on
;; the command line open as usual, and stay on screen.
;;
;; File > Reopen Files at Start-up turns it off (`mousemacs-reopen-files').

;;; Code:

(require 'mousemacs-custom)
(require 'saveplace)

(defcustom mousemacs-reopen-files t
  "Non-nil to reopen, at start-up, the files that were open when Emacs
last closed, each where you left off."
  :type 'boolean
  :group 'mousemacs)

(defvar mousemacs-open-files-file
  (if (fboundp 'no-littering-expand-var-file-name)
      (no-littering-expand-var-file-name "mousemacs-open-files.eld")
    (locate-user-emacs-file "mousemacs-open-files.eld"))
  "Where the open files are remembered.")

;; where you left off in each file
(save-place-mode 1)

(defun mousemacs--reopenable-p (buffer)
  "Non-nil if BUFFER is a file in the editor worth reopening."
  (let ((file (buffer-file-name buffer)))
    (and file
         (not (file-remote-p file))
         (eq (mousemacs-buffer-area buffer) 'editor))))

(defun mousemacs--open-files ()
  "The files open in the editor, in tab order."
  (let ((buffers (seq-filter #'mousemacs--reopenable-p (buffer-list))))
    (mapcar #'buffer-file-name
            (append (seq-filter (lambda (b) (memq b buffers)) mousemacs-tab-order)
                    (seq-remove (lambda (b) (memq b mousemacs-tab-order)) buffers)))))

(defvar mousemacs--restoring nil
  "Non-nil while reopening files, so the list isn't saved half-way.")

(defun mousemacs-save-open-files ()
  "Remember the files open in the editor, to reopen at start-up."
  (when (and mousemacs-reopen-files (not mousemacs--restoring))
    (let* ((window (and (fboundp 'mousemacs-editor-window) (mousemacs-editor-window)))
           (current (and window (buffer-file-name (window-buffer window)))))
      (ignore-errors
        (make-directory (file-name-directory mousemacs-open-files-file) t)
        (with-temp-file mousemacs-open-files-file
          (let ((print-length nil) (print-level nil))
            (prin1 (list :files (mousemacs--open-files) :current current)
                   (current-buffer))))))))

(defvar mousemacs--save-timer nil)

(defun mousemacs--save-open-files-soon ()
  "Save the list once the current command is over (a file buffer was
opened or closed)."
  (when (and buffer-file-name (not mousemacs--restoring)
             (not (timerp mousemacs--save-timer)))
    (setq mousemacs--save-timer
          (run-at-time 1 nil (lambda ()
                               (setq mousemacs--save-timer nil)
                               (mousemacs-save-open-files))))))

(add-hook 'find-file-hook #'mousemacs--save-open-files-soon)
(add-hook 'kill-buffer-hook #'mousemacs--save-open-files-soon)
(add-hook 'kill-emacs-hook #'mousemacs-save-open-files)

(defun mousemacs--saved-open-files ()
  "The saved list: a plist of :files and :current, or nil."
  (when (file-readable-p mousemacs-open-files-file)
    (ignore-errors
      (with-temp-buffer
        (insert-file-contents mousemacs-open-files-file)
        (let ((saved (read (current-buffer))))
          (and (listp saved) (listp (plist-get saved :files)) saved))))))

(defun mousemacs--file-ok-to-reopen-p (file)
  "Non-nil if FILE can be reopened without a question: it is a local
file that is there, not a folder, and not large enough to ask about."
  (and (stringp file)
       (not (file-remote-p file))
       (file-readable-p file)
       (not (file-directory-p file))
       (let ((size (file-attribute-size (file-attributes file))))
         (or (null large-file-warning-threshold)
             (and size (< size large-file-warning-threshold))))))

(defun mousemacs-reopen-files ()
  "Open the files that were open when Emacs last closed, in their tab
order, and show the one that was on screen.  If files are already
open (named on the command line), they stay on screen."
  (interactive)
  (let* ((saved (mousemacs--saved-open-files))
         (already (seq-find #'buffer-file-name (buffer-list)))
         (current nil))
    (let ((mousemacs--restoring t))
      (dolist (file (plist-get saved :files))
        (when (mousemacs--file-ok-to-reopen-p file)
          (let ((buffer (ignore-errors (find-file-noselect file))))
            (when (and buffer (equal file (plist-get saved :current)))
              (setq current buffer))))))
    (when (and current (not already))
      (let ((window (or (mousemacs-editor-window) (selected-window))))
        (set-window-buffer window current)))
    (when (fboundp 'mousemacs-tabs-refresh)
      (mousemacs-tabs-refresh))))

(defun mousemacs--reopen-at-startup ()
  (when mousemacs-reopen-files
    (mousemacs-reopen-files)))
;; before the start-up hook that adds an Untitled tab when no file is open
(add-hook 'emacs-startup-hook #'mousemacs--reopen-at-startup -50)

(defun mousemacs-toggle-reopen-files ()
  "Turn reopening files at start-up on or off (saved)."
  (interactive)
  (customize-save-variable 'mousemacs-reopen-files (not mousemacs-reopen-files))
  (when mousemacs-reopen-files (mousemacs-save-open-files))
  (message "Open files %s reopen at start-up"
           (if mousemacs-reopen-files "will" "won't")))

;; File > Reopen Files at Start-up
(define-key-after menu-bar-file-menu [mousemacs-reopen-files]
  '(menu-item "Reopen Files at Start-up" mousemacs-toggle-reopen-files
              :button (:toggle . mousemacs-reopen-files)
              :help "Open the files that were open when Emacs last closed")
  'recover-session)

(provide 'mousemacs-reopen)

;;; mousemacs-reopen.el ends here
