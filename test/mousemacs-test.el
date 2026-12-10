;;; mousemacs-test.el --- ERT tests for Mousemacs  -*- lexical-binding: t -*-

;;; Commentary:
;;
;; Loaded by run-tests.el after the full config has been loaded.

;;; Code:

(require 'ert)
(require 'cl-lib)

(defmacro mousemacs-test-with-answer (answer &rest body)
  "Run BODY with `yes-or-no-p' and `y-or-n-p' returning ANSWER.
Return the list of prompts that were asked, most recent first."
  (declare (indent 1))
  (let ((prompts (make-symbol "prompts")))
    `(let ((,prompts nil))
       (cl-letf (((symbol-function 'yes-or-no-p)
                  (lambda (p) (push p ,prompts) ,answer))
                 ((symbol-function 'y-or-n-p)
                  (lambda (p) (push p ,prompts) ,answer)))
         ,@body)
       ,prompts)))

(defun mousemacs-test-dirty-untitled ()
  "Return a new modified Untitled buffer that offers to save."
  (let ((buf (generate-new-buffer "Untitled")))
    (with-current-buffer buf
      (setq buffer-offer-save t)
      (insert "unsaved text"))
    buf))

;;;; Startup and paths

(ert-deftest mousemacs-test-theme-loaded ()
  "The default theme loads from the config directory (issue #9)."
  (should (memq 'mousemacs-default custom-enabled-themes))
  (should (member (expand-file-name "theme" mousemacs-path)
                  custom-theme-load-path)))

(ert-deftest mousemacs-test-no-littering-dirs ()
  "no-littering uses config/ and data/ under the Emacs directory."
  (should (equal no-littering-etc-directory
                 (expand-file-name "config/" user-emacs-directory)))
  (should (equal no-littering-var-directory
                 (expand-file-name "data/" user-emacs-directory)))
  (should (string-prefix-p no-littering-var-directory
                           (no-littering-expand-var-file-name "x"))))

(ert-deftest mousemacs-test-package-archives ()
  "Package archives are fetched over https."
  (should package-archives)
  (dolist (archive package-archives)
    (should (string-prefix-p "https://" (cdr archive)))))

(ert-deftest mousemacs-test-fill-column ()
  (should (= (default-value 'fill-column) 80)))

;;;; Buffers

(ert-deftest mousemacs-test-new-empty-buffer ()
  (let ((buf (save-window-excursion
               (new-empty-buffer)
               (current-buffer))))
    (unwind-protect
        (with-current-buffer buf
          (should (string-prefix-p "Untitled" (buffer-name)))
          (should buffer-offer-save))
      (kill-buffer buf))))

(ert-deftest mousemacs-test-kill-unsaved-buffer-asks ()
  "Killing an unsaved Untitled buffer asks, even when another buffer is
current, and keeps it when the answer is no."
  (let ((dirty (mousemacs-test-dirty-untitled)))
    (unwind-protect
        (with-temp-buffer
          (let ((prompts (mousemacs-test-with-answer nil
                           (kill-buffer dirty))))
            (should (= (length prompts) 1))
            (should (buffer-live-p dirty)))
          (mousemacs-test-with-answer t
            (kill-buffer dirty))
          (should-not (buffer-live-p dirty)))
      (when (buffer-live-p dirty)
        (with-current-buffer dirty (set-buffer-modified-p nil))
        (kill-buffer dirty)))))

(ert-deftest mousemacs-test-kill-saved-buffer-does-not-ask ()
  (let ((buf (generate-new-buffer "Untitled")))
    (with-current-buffer buf (setq buffer-offer-save t))
    (should-not (mousemacs-test-with-answer nil (kill-buffer buf)))
    (should-not (buffer-live-p buf))))

(ert-deftest mousemacs-test-kill-other-buffers-keeps-unsaved ()
  "\"Close All Other Tabs\" must not silently drop unsaved buffers."
  (let ((dirty (mousemacs-test-dirty-untitled))
        (other (generate-new-buffer "other")))
    (unwind-protect
        (progn
          (with-current-buffer other
            (mousemacs-test-with-answer nil
              ;; only offer kill-other-buffers our two test buffers
              (cl-letf (((symbol-function 'buffer-list)
                         (lambda (&rest _) (list dirty other))))
                (kill-other-buffers))))
          (should (buffer-live-p dirty))
          (should (buffer-live-p other)))
      (dolist (b (list dirty other))
        (when (buffer-live-p b)
          (with-current-buffer b (set-buffer-modified-p nil))
          (kill-buffer b))))))

;;;; Key bindings (see the table in README.md)

(ert-deftest mousemacs-test-key-bindings ()
  (dolist (binding '(("C-s"   . save-buffer)
                     ("C-a"   . mark-whole-buffer)
                     ("C-n"   . new-empty-buffer)
                     ("C-o"   . counsel-find-file)
                     ("C-S-b" . buffer-menu)
                     ("C-S-r" . recentf-open-files)
                     ("C-q"   . save-buffers-kill-terminal)
                     ("C-w"   . switch-window)
                     ("C-f"   . swiper)
                     ("C-S-p" . counsel-M-x)
                     ("C-r"   . imenu-anywhere)
                     ("C-e"   . neotree-toggle)
                     ("<f8>"  . neotree-toggle)
                     ("C-b"   . ivy-switch-buffer)))
    (ert-info ((format "key %s" (car binding)))
      (should (eq (key-binding (kbd (car binding))) (cdr binding))))))

(ert-deftest mousemacs-test-ivy-immediate-done ()
  "C-RET accepts exactly what was typed in ivy prompts (issue #8)."
  (should (eq (lookup-key ivy-minibuffer-map (kbd "C-<return>"))
              'ivy-immediate-done)))

;;;; Tabs

(defun mousemacs-test-tab-label (buffer)
  "Return the tab bar label for BUFFER."
  (let ((tabbar-auto-scroll-flag t))
    (tabbar-buffer-tab-label (cons buffer 'mousemacs-test-tabset))))

(ert-deftest mousemacs-test-tab-label ()
  (let* ((file (make-temp-file "mousemacs-test" nil ".txt"))
         (buf (find-file-noselect file))
         (name (buffer-name buf)))
    (unwind-protect
        (progn
          (should (equal (mousemacs-test-tab-label buf)
                         (format "   %s   " name)))
          (with-current-buffer buf (insert "x"))
          (should (equal (mousemacs-test-tab-label buf)
                         (format " +   %s   " name))))
      (with-current-buffer buf (set-buffer-modified-p nil))
      (kill-buffer buf)
      (delete-file file))))

(defvar mousemacs-test-tabset nil)

(ert-deftest mousemacs-test-drag-tab ()
  "Dragging a tab onto another moves it next to that tab."
  (let* ((a (cons 'a 'mousemacs-test-tabset))
         (b (cons 'b 'mousemacs-test-tabset))
         (c (cons 'c 'mousemacs-test-tabset)))
    (setq mousemacs-test-tabset (list a b c))
    (cl-letf (((symbol-function 'tabbar-set-template) #'ignore)
              ((symbol-function 'tabbar-display-update) #'ignore)
              ((symbol-function 'tabbar-make-mouse-event) #'ignore))
      (let ((tabbar-select-tab-function #'ignore))
        (tabbar-drag-tab a c nil)
        (should (equal (mapcar #'car mousemacs-test-tabset) '(b c a)))
        (tabbar-drag-tab a b nil)
        (should (equal (mapcar #'car mousemacs-test-tabset) '(a b c)))))))

;;;; Byte compilation

(ert-deftest mousemacs-test-byte-compile ()
  "All Mousemacs files byte-compile without errors."
  (let ((byte-compile-dest-file-function
         (lambda (_) (make-temp-file "mousemacs-test" nil ".elc")))
        (byte-compile-log-warning-function #'ignore))
    (dolist (file (directory-files-recursively mousemacs-path "\\.el\\'"))
      (ert-info ((format "compiling %s" (file-relative-name file mousemacs-path)))
        (should (byte-compile-file file))))))

;;; mousemacs-test.el ends here
