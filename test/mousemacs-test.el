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

;; Options > Save Options writes custom.el. It must be loaded after the
;; Mousemacs files, or Mousemacs settings (such as the font) override it.
(ert-deftest mousemacs-test-saved-options-load-last ()
  (should (equal custom-file (expand-file-name "custom.el" user-emacs-directory)))
  (let ((forms (with-temp-buffer
                 (insert-file-contents (expand-file-name "init.el" user-emacs-directory))
                 (let (forms form)
                   (condition-case nil
                       (while (setq form (read (current-buffer))) (push form forms))
                     (end-of-file nil))
                   forms))))
    (should (equal (car forms) '(load custom-file 'noerror)))))

;;;; Mousemacs as a base for other configs

(ert-deftest mousemacs-test-features ()
  "Every module can be loaded with `require'."
  (dolist (feature '(mousemacs mousemacs-custom mousemacs-core
                     mousemacs-theme mousemacs-keybinding mousemacs-etc))
    (should (featurep feature))))

(defun mousemacs-test-load-in-host (settings)
  "Load Mousemacs from a separate config in a child Emacs.
SETTINGS is a list of forms the host config runs first.  Return a
plist describing the host Emacs after (require \\='mousemacs)."
  (let* ((host (file-name-as-directory (make-temp-file "mousemacs-host" t)))
         (script (expand-file-name "host-init.el" host))
         (result (expand-file-name "result.eld" host))
         (log (get-buffer-create " *mousemacs-host*")))
    (unwind-protect
        (progn
          (with-temp-file script
            (prin1
             `(progn
                (setq user-emacs-directory ,host
                      package-user-dir ,package-user-dir
                      custom-file ,(expand-file-name "host-custom.el" host)
                      server-name ,(format "mousemacs-host-%d" (emacs-pid)))
                ,@settings
                (package-initialize)
                (add-to-list 'load-path ,mousemacs-path)
                (require 'mousemacs)
                (with-temp-file ,result
                  (prin1
                   (list :custom-file custom-file
                         :archives (mapcar #'car package-archives)
                         :server (and (boundp 'server-process) server-process t)
                         :keybindings (featurep 'mousemacs-keybinding)
                         :C-o (key-binding (kbd "C-o"))
                         :tabs global-tab-line-mode
                         :theme custom-enabled-themes)
                   (current-buffer))))
             (current-buffer)))
          (with-current-buffer log (erase-buffer))
          (let ((status (call-process
                         (expand-file-name invocation-name invocation-directory)
                         nil log nil "--batch" "-Q" "-l" script)))
            (ert-info ((with-current-buffer log (buffer-string)) :prefix "host output: ")
              (should (eq status 0))))
          (with-temp-buffer
            (insert-file-contents result)
            (read (current-buffer))))
      (delete-directory host t))))

(ert-deftest mousemacs-test-loads-as-library ()
  "Another config can (require \\='mousemacs) and keep its own settings."
  (let ((r (mousemacs-test-load-in-host
            '((setq package-archives
                    '(("gnu" . "https://example.invalid/gnu/")))
              (setq mousemacs-keybindings nil
                    mousemacs-theme nil)))))
    ;; the host's custom-file is kept and no server is started
    (should (string-suffix-p "host-custom.el" (plist-get r :custom-file)))
    (should-not (plist-get r :server))
    ;; the host's archive is kept, Mousemacs's others are added
    (should (equal (plist-get r :archives) '("gnu" "nongnu" "melpa")))
    ;; settings turn off the keys and the theme
    (should-not (plist-get r :keybindings))
    (should (eq (plist-get r :C-o) 'open-line))
    (should-not (plist-get r :theme))
    ;; the rest of Mousemacs is there
    (should (plist-get r :tabs))))

(ert-deftest mousemacs-test-loads-as-library-defaults ()
  "With no settings, a host config gets the Mousemacs keys and theme."
  (let ((r (mousemacs-test-load-in-host nil)))
    (should (plist-get r :keybindings))
    (should (memq 'mousemacs-default (plist-get r :theme)))
    (should-not (plist-get r :server))))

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

(defmacro mousemacs-test-with-buffers (names &rest body)
  "Bind each symbol in NAMES to a new buffer named after it, run BODY,
then kill the buffers."
  (declare (indent 1))
  `(let ,(mapcar (lambda (n) `(,n (generate-new-buffer ,(format "mm-test-%s" n))))
                 names)
     (unwind-protect (progn ,@body)
       (dolist (b (list ,@names))
         (when (buffer-live-p b)
           (with-current-buffer b (set-buffer-modified-p nil))
           (kill-buffer b))))))

(defun mousemacs-test-tab-posn (buffer &optional window)
  "A mouse position on the tab for BUFFER in WINDOW, as tab-line produces."
  (let ((str (propertize " tab " 'tab buffer)))
    (list (or window (selected-window)) 'tab-line '(0 . 0) 0 (cons str 1)
          nil '(0 . 0) nil '(0 . 0) '(0 . 0))))

(defun mousemacs-test-only-tabs (buffers)
  "Return a replacement for `mousemacs-tabs' that only knows BUFFERS."
  (lambda () (seq-filter #'buffer-live-p buffers)))

(ert-deftest mousemacs-test-tab-line-enabled ()
  (should global-tab-line-mode)
  (should (eq tab-line-tabs-function #'mousemacs-tabs))
  (should (eq tab-line-close-tab-function 'kill-buffer))
  (should (memq 'neotree-mode tab-line-exclude-modes))
  (should-not (featurep 'tabbar)))

(ert-deftest mousemacs-test-tab-line-renders-tabs ()
  "The real tab line shows our tab names, tagged with their buffers.
The mouse handlers rely on that `tab' text property."
  (mousemacs-test-with-buffers (a)
    (save-window-excursion
      (switch-to-buffer a)
      (set-window-parameter nil 'tab-line-cache nil)
      (let* ((strings (seq-filter #'stringp (flatten-tree (tab-line-format))))
             (tab (seq-find (lambda (s)
                              (text-property-any 0 (length s) 'tab a s))
                            strings)))
        (should tab)
        (should (string-match-p (regexp-quote (buffer-name a)) tab))))))

(ert-deftest mousemacs-test-tab-mouse-bindings ()
  (should (eq (lookup-key tab-line-tab-map [tab-line down-mouse-3])
              #'mousemacs-tab-context-menu))
  (should (eq (lookup-key tab-line-tab-map [tab-line drag-mouse-1])
              #'mousemacs-tab-drag)))

(ert-deftest mousemacs-test-tab-font ()
  "Tabs look like the old tabbar ones: proportional font at about text
size, never italic."
  (should (eq (face-attribute 'tab-line :inherit) 'variable-pitch))
  (should (equal (face-attribute 'tab-line :height) 1.04))
  (should-not tab-line-tab-face-functions)
  (dolist (face '(tab-line tab-line-tab tab-line-tab-current tab-line-tab-inactive))
    (should-not (eq (face-attribute face :slant nil t) 'italic))))

(ert-deftest mousemacs-test-tab-buffer-p ()
  (mousemacs-test-with-buffers (normal)
    (let ((hidden (get-buffer-create " mm-test-hidden"))
          (special (get-buffer-create "*mm-test-special*")))
      (unwind-protect
          (progn
            (should (mousemacs-tab-buffer-p normal))
            (should-not (mousemacs-tab-buffer-p hidden))
            (should-not (mousemacs-tab-buffer-p special))
            ;; special buffers get a tab while they are current
            (with-current-buffer special
              (should (mousemacs-tab-buffer-p special))))
        (kill-buffer hidden)
        (kill-buffer special)))))

(ert-deftest mousemacs-test-tab-order-is-stable ()
  "Tabs keep the order they were opened in, whatever buffer is current."
  (mousemacs-test-with-buffers (a b c)
    (let ((order (lambda () (seq-filter (lambda (x) (memq x (list a b c)))
                                        (mousemacs-tabs)))))
      (should (equal (funcall order) (list a b c)))
      (switch-to-buffer c)
      (switch-to-buffer a)
      (should (equal (funcall order) (list a b c)))
      (kill-buffer b)
      (should (equal (funcall order) (list a c))))))

(ert-deftest mousemacs-test-tab-name ()
  (let* ((file (make-temp-file "mousemacs-test" nil ".txt"))
         (buf (find-file-noselect file))
         (name (buffer-name buf)))
    (unwind-protect
        (progn
          (should (equal (mousemacs-tab-name buf) (format " %s " name)))
          (with-current-buffer buf (insert "x"))
          (should (equal (mousemacs-tab-name buf) (format " + %s " name))))
      (with-current-buffer buf (set-buffer-modified-p nil))
      (kill-buffer buf)
      (delete-file file))))

(ert-deftest mousemacs-test-unsaved-buffers-have-no-marker ()
  "Untitled buffers are not files, so they do not get the + marker."
  (mousemacs-test-with-buffers (a)
    (with-current-buffer a (insert "x"))
    (should (equal (mousemacs-tab-name a) (format " %s " (buffer-name a))))))

(ert-deftest mousemacs-test-tab-move ()
  (mousemacs-test-with-buffers (a b c)
    (cl-letf (((symbol-function 'mousemacs-tabs)
               (lambda () (or (seq-filter (lambda (x) (memq x (list a b c)))
                                          mousemacs-tab-order)
                              (list a b c)))))
      (setq mousemacs-tab-order (list a b c))
      (mousemacs-tab-move a c)
      (should (equal mousemacs-tab-order (list b c a)))
      (mousemacs-tab-move a b)
      (should (equal mousemacs-tab-order (list a b c))))))

(ert-deftest mousemacs-test-tab-drag ()
  "Dragging a tab onto another moves it there and selects it."
  (mousemacs-test-with-buffers (a b c)
    (let ((tab-order-before mousemacs-tab-order))
      (unwind-protect
          (cl-letf (((symbol-function 'mousemacs-tabs)
                     (lambda () (or mousemacs-tab-order (list a b c)))))
            (setq mousemacs-tab-order (list a b c))
            (mousemacs-tab-drag (list 'drag-mouse-1
                                      (mousemacs-test-tab-posn a)
                                      (mousemacs-test-tab-posn c)))
            (should (equal mousemacs-tab-order (list b c a)))
            (should (eq (current-buffer) a)))
        (setq mousemacs-tab-order tab-order-before)))))

(ert-deftest mousemacs-test-tab-switching ()
  "Ctrl-Tab and Ctrl-Shift-Tab step through the tabs in tab order."
  (should (eq (key-binding [C-tab]) 'tab-line-switch-to-next-tab))
  (should (eq (key-binding [C-S-tab]) 'tab-line-switch-to-prev-tab))
  (mousemacs-test-with-buffers (a b c)
    (let ((tab-line-tabs-function (mousemacs-test-only-tabs (list a b c))))
      (switch-to-buffer a)
      (tab-line-switch-to-next-tab)
      (should (eq (window-buffer) b))
      (tab-line-switch-to-prev-tab)
      (should (eq (window-buffer) a)))))

(ert-deftest mousemacs-test-tab-context-menu ()
  (mousemacs-test-with-buffers (a)
    (let ((mousemacs-tab-menu-buffer a))
      (let ((items (mapcar (lambda (i) (and (vectorp i) (aref i 0)))
                           (cdr (mousemacs-tab-menu)))))
        (dolist (item '("Close Tab" "Close All Other Tabs" "Rename Tab..." "Save" "Save As"
                        "New Empty Tab" "Open File" "Copy Full Path to Clipboard"
                        "Toggle File Explorer" "Open Buffer List"))
          (should (member item items))))
      ;; copy items are only available for buffers saved to disk
      (should-not (mousemacs-tab-menu-file)))
    ;; right-clicking a tab remembers which tab it was
    (cl-letf (((symbol-function 'popup-menu) #'ignore))
      (mousemacs-tab-context-menu
       (list 'down-mouse-3 (mousemacs-test-tab-posn a)))
      (should (eq mousemacs-tab-menu-buffer a)))))

(ert-deftest mousemacs-test-tab-copy-path ()
  (let* ((file (make-temp-file "mousemacs-test" nil ".txt"))
         (mousemacs-tab-menu-buffer (find-file-noselect file))
         (kill-ring nil))
    (unwind-protect
        (progn
          (mousemacs-tab-copy-path)
          (should (equal (current-kill 0) (buffer-file-name mousemacs-tab-menu-buffer)))
          (mousemacs-tab-copy-file-name)
          (should (equal (current-kill 0) (file-name-nondirectory file))))
      (kill-buffer mousemacs-tab-menu-buffer)
      (delete-file file))))

(ert-deftest mousemacs-test-tab-close-others ()
  "Close All Other Tabs closes only tabs, and still asks about unsaved ones."
  (mousemacs-test-with-buffers (a b)
    (let ((dirty (mousemacs-test-dirty-untitled))
          (mousemacs-tab-menu-buffer a))
      (unwind-protect
          (cl-letf (((symbol-function 'mousemacs-tabs)
                     (mousemacs-test-only-tabs (list a b dirty))))
            (mousemacs-test-with-answer nil
              (mousemacs-tab-close-others))
            (should (buffer-live-p a))
            (should-not (buffer-live-p b))
            (should (buffer-live-p dirty)))
        (when (buffer-live-p dirty)
          (with-current-buffer dirty (set-buffer-modified-p nil))
          (kill-buffer dirty))))))

(ert-deftest mousemacs-test-tab-menu-selects-tab-window ()
  "Window items on a tab's menu act on that tab's window."
  (mousemacs-test-with-buffers (a b)
    (save-window-excursion
      (delete-other-windows)
      (switch-to-buffer a)
      (let ((a-window (selected-window))
            (b-window (split-window-right)))
        (set-window-buffer b-window b)
        (select-window a-window)
        (cl-letf (((symbol-function 'popup-menu) #'ignore))
          (mousemacs-tab-context-menu
           (list 'down-mouse-3 (mousemacs-test-tab-posn b b-window))))
        (should (eq (selected-window) b-window))))))

(ert-deftest mousemacs-test-window-commands-with-explorer-selected ()
  "Split Window and View Only Current Window work when the file
explorer (a side window) is selected."
  (save-window-excursion
    (delete-other-windows)
    (let* ((main (selected-window))
           (explorer (display-buffer-in-side-window
                      (get-buffer-create " *mousemacs-test-explorer*")
                      '((side . left)))))
      (unwind-protect
          (progn
            (select-window explorer)
            ;; Emacs's own File menu item uses them too
            (should (eq (key-binding [menu-bar file one-window]) 'mousemacs-only-window))
            (should (eq (command-remapping 'split-window-below) 'mousemacs-split-window-below))
            (call-interactively (command-remapping 'split-window-below))
            (should (eq (window-parent (selected-window)) (window-parent main)))
            (should (= (length (window-list)) 3))
            (select-window explorer)
            (call-interactively (command-remapping 'delete-other-windows))
            (should (= (length (window-list)) 1))
            (should-not (window-parameter (selected-window) 'window-side)))
        (kill-buffer " *mousemacs-test-explorer*")))))

(ert-deftest mousemacs-test-explorer-resizable ()
  "The file explorer's edge can be dragged to resize it."
  (save-window-excursion
    (delete-other-windows)
    (unwind-protect
        (progn
          (neotree-show)
          (let ((explorer (neo-global--get-window)))
            (should explorer)
            (with-current-buffer (window-buffer explorer)
              (should-not window-size-fixed))
            (should (> (window-resizable explorer 5 t) 0))
            (should (< (window-resizable explorer -5 t) 0))))
      (neotree-hide))))

(ert-deftest mousemacs-test-tab-rename ()
  "Tabs that aren't files can be renamed; file tabs keep the file's name."
  (let ((buffer (generate-new-buffer "mousemacs-test-rename"))
        (file (make-temp-file "mousemacs-test" nil ".txt")))
    (unwind-protect
        (let ((mousemacs-tab-menu-buffer buffer))
          (should (mousemacs-tab-renamable-p))
          (mousemacs-tab-rename "  My Tab ")
          (should (equal (buffer-name buffer) "My Tab"))
          ;; an empty name changes nothing
          (mousemacs-tab-rename "")
          (should (equal (buffer-name buffer) "My Tab"))
          (let ((mousemacs-tab-menu-buffer (find-file-noselect file)))
            (unwind-protect
                (should-not (mousemacs-tab-renamable-p))
              (kill-buffer mousemacs-tab-menu-buffer))))
      (kill-buffer buffer)
      (delete-file file))))

(ert-deftest mousemacs-test-changed-lines ()
  "Lines changed since the last commit get a bar in the left margin,
including when another program (such as Claude) changes the file."
  (should global-diff-hl-mode)
  (should diff-hl-flydiff-mode)
  (should global-diff-hl-show-hunk-mouse-mode)
  (should (eq diff-hl-side 'left))
  (should (eq flycheck-indication-mode 'right-fringe))
  (let* ((dir (file-name-as-directory (make-temp-file "mousemacs-git" t)))
         (file (expand-file-name "a.txt" dir))
         (default-directory dir))
    (unwind-protect
        (progn
          (with-temp-file file (insert "one\ntwo\nthree\n"))
          (dolist (args '(("init" "-q") ("add" "a.txt")
                          ("-c" "user.name=t" "-c" "user.email=t@t" "commit" "-qm" "x")))
            (should (zerop (apply #'call-process "git" nil nil nil args))))
          (let ((buffer (find-file-noselect file)))
            (unwind-protect
                (with-current-buffer buffer
                  (should diff-hl-mode)
                  (should diff-hl-show-hunk-mouse-mode)
                  ;; changed on disk, then reloaded, as auto-revert does
                  (with-temp-file file (insert "one\nTWO\nthree\nfour\n"))
                  (revert-buffer t t)
                  (diff-hl-update)
                  (let ((deadline (+ (float-time) 5)))
                    (while (and (< (float-time) deadline)
                                (not (seq-find (lambda (o) (overlay-get o 'diff-hl))
                                               (overlays-in (point-min) (point-max)))))
                      (accept-process-output nil 0.1)))
                  (should (seq-find (lambda (o) (overlay-get o 'diff-hl))
                                    (overlays-in (point-min) (point-max)))))
              (kill-buffer buffer))))
      (delete-directory dir t))))

;;;; Areas: the editor and the dock

(defmacro mousemacs-test-with-areas (&rest body)
  "Run BODY in a one-window frame; afterwards close the dock and kill
buffers whose names start with \"mm-test\"."
  `(save-window-excursion
     (delete-other-windows)
     (let ((mousemacs-dock-side 'bottom))
       (set-frame-parameter nil 'mousemacs-dock-size nil)
       (unwind-protect (progn ,@body)
         (dolist (b (buffer-list))
           (when (string-prefix-p "mm-test" (buffer-name b))
             (with-current-buffer b (set-buffer-modified-p nil))
             (kill-buffer b)))
         (when (mousemacs-dock-window) (mousemacs-dock-hide))))))

(defun mousemacs-test-output (name)
  "A buffer like a build log, which goes in the dock."
  (with-current-buffer (get-buffer-create name)
    (compilation-mode)
    (current-buffer)))

(ert-deftest mousemacs-test-areas ()
  "Files go in the editor and output in the dock, each in its place."
  (mousemacs-test-with-areas
   (let ((file-window (selected-window))
         (file (get-buffer-create "mm-test-file"))
         (log (mousemacs-test-output "mm-test-log")))
     (should (eq (mousemacs-buffer-area file) 'editor))
     (should (eq (mousemacs-buffer-area log) 'dock))
     (should (eq (mousemacs-buffer-area (get-buffer-create "*Warnings*")) 'dock))
     ;; other *special* buffers have a home too: the editor
     (should (eq (mousemacs-buffer-area (get-buffer-create "*mm-test-special*")) 'editor))
     ;; hidden buffers and completion lists are left to Emacs
     (should (eq (mousemacs-buffer-area (get-buffer-create " *mm-test-hidden*")) nil))
     (with-current-buffer (get-buffer-create "*mm-test-completions*")
       (completion-list-mode)
       (should (eq (mousemacs-buffer-area (current-buffer)) nil)))
     ;; output opens the dock below the editor
     (let ((dock (display-buffer log)))
       (should (eq dock (mousemacs-dock-window)))
       (should (eq (window-in-direction 'below file-window) dock))
       ;; a file shown from the dock goes in the editor, not the dock
       (with-selected-window dock
         (switch-to-buffer file))
       (should (eq (window-buffer file-window) file))
       (should (eq (window-buffer dock) log))
       ;; more output goes in the same dock, as another tab
       (let ((log2 (mousemacs-test-output "mm-test-log2")))
         (should (eq (display-buffer log2) dock))
         (should (= (length (window-list)) 2))
         (with-selected-window dock
           (should (memq log (mousemacs-tabs)))
           (should (memq log2 (mousemacs-tabs)))
           (should-not (memq file (mousemacs-tabs))))
         (with-selected-window file-window
           (should (memq file (mousemacs-tabs)))
           (should-not (memq log (mousemacs-tabs)))))))))

(ert-deftest mousemacs-test-dock-closes-when-empty ()
  (mousemacs-test-with-areas
   (let ((log (mousemacs-test-output "mm-test-log"))
         (log2 (mousemacs-test-output "mm-test-log2")))
     (display-buffer log)
     (display-buffer log2)
     (let ((dock (mousemacs-dock-window)))
       (kill-buffer log2)
       (should (eq (window-buffer dock) log)) ; the other dock tab
       (kill-buffer log)
       (should-not (window-live-p dock))
       (should (= (length (window-list)) 1))))))

(ert-deftest mousemacs-test-editor-never-shows-dock-buffers ()
  "Closing a file shows another file, not something from the dock."
  (mousemacs-test-with-areas
   (let ((a (get-buffer-create "mm-test-a"))
         (b (get-buffer-create "mm-test-b"))
         (log (mousemacs-test-output "mm-test-log")))
     (switch-to-buffer a)
     (display-buffer log)
     (switch-to-buffer b)
     (with-selected-window (mousemacs-dock-window) (switch-to-buffer log))
     (kill-buffer b)
     (should-not (eq (mousemacs-buffer-area (window-buffer)) 'dock)))))

(ert-deftest mousemacs-test-dock-toggle-keeps-size ()
  "The dock can be resized, and opens again at that size."
  (mousemacs-test-with-areas
   (let ((log (mousemacs-test-output "mm-test-log")))
     (display-buffer log)
     (let ((dock (mousemacs-dock-window)))
       (should (> (window-resizable dock 2) 0))
       (window-resize dock 2)
       (let ((height (window-total-height dock)))
         (mousemacs-dock-toggle)
         (should-not (mousemacs-dock-window))
         (mousemacs-dock-toggle)
         (should (eq (window-buffer (mousemacs-dock-window)) log))
         (should (<= (abs (- (window-total-height (mousemacs-dock-window)) height)) 1)))))))

(ert-deftest mousemacs-test-dock-on-the-right ()
  (mousemacs-test-with-areas
   (let ((file-window (selected-window))
         (log (mousemacs-test-output "mm-test-log")))
     (display-buffer log)
     (mousemacs-set-dock-side 'right)
     (should (eq (window-in-direction 'right file-window) (mousemacs-dock-window)))
     ;; wide enough for a terminal
     (should (>= (window-total-width (mousemacs-dock-window))
                 (floor (* 0.35 (frame-width)))))
     (should (eq (window-buffer (mousemacs-dock-window)) log))
     (should (= (length (window-list)) 2)))))

(ert-deftest mousemacs-test-move-tab-between-areas ()
  "Move to Dock and Move to Editor, from the tab menu."
  (mousemacs-test-with-areas
   (let ((file-window (selected-window))
         (notes (get-buffer-create "mm-test-notes"))
         (log (mousemacs-test-output "mm-test-log")))
     (switch-to-buffer notes)
     (display-buffer log)
     (let ((mousemacs-tab-menu-buffer notes))
       (mousemacs-tab-move-to-dock))
     (should (eq (window-buffer (mousemacs-dock-window)) notes))
     (should-not (eq (window-buffer file-window) notes))
     (let ((mousemacs-tab-menu-buffer log))
       (mousemacs-tab-move-to-editor))
     (should (eq (window-buffer file-window) log))
     (should (eq (window-buffer (mousemacs-dock-window)) notes)))))

(ert-deftest mousemacs-test-tab-order-with-the-dock ()
  "Each area keeps its tab order when the other area's tabs are drawn:
a clicked tab stays put, and a dragged one stays where it was dropped."
  (mousemacs-test-with-areas
   (let* ((file-window (selected-window))
          (a (get-buffer-create "mm-test-a"))
          (b (get-buffer-create "mm-test-b"))
          (c (get-buffer-create "mm-test-c"))
          (log (mousemacs-test-output "mm-test-log"))
          (editor-tabs (lambda ()
                         (with-selected-window file-window
                           (seq-filter (lambda (x) (memq x (list a b c)))
                                       (mousemacs-tabs)))))
          (draw-dock (lambda ()
                       (with-selected-window (mousemacs-dock-window)
                         (mousemacs-tabs)))))
     ;; opened in turn, with the tabs drawn after each, as Emacs does
     (dolist (x (list a b c)) (switch-to-buffer x) (funcall editor-tabs))
     (display-buffer log)
     (should (equal (funcall editor-tabs) (list a b c)))
     (funcall draw-dock)
     ;; clicking a tab selects its buffer: it doesn't move to the front
     (switch-to-buffer b)
     (should (equal (funcall editor-tabs) (list a b c)))
     (funcall draw-dock)
     (should (equal (funcall editor-tabs) (list a b c)))
     ;; dragging c onto a moves it, and the move survives a dock redraw
     (mousemacs-tab-drag (list 'drag-mouse-1
                               (mousemacs-test-tab-posn c file-window)
                               (mousemacs-test-tab-posn a file-window)))
     (funcall draw-dock)
     (should (equal (funcall editor-tabs) (list c a b))))))

(ert-deftest mousemacs-test-only-window-means-only ()
  "View Only Current Window shows just that window, from the editor or
the dock; the dock comes back with its tabs."
  (mousemacs-test-with-areas
   (let ((file-window (selected-window))
         (log (mousemacs-test-output "mm-test-log")))
     (display-buffer log)
     (split-window-right)
     (mousemacs-only-window)
     (should (equal (window-list) (list file-window)))
     (mousemacs-dock-toggle)
     (should (eq (window-buffer (mousemacs-dock-window)) log))
     ;; from the dock
     (select-window (mousemacs-dock-window))
     (mousemacs-only-window)
     (should (= (length (window-list)) 1)))))

(ert-deftest mousemacs-test-open-in-other-window ()
  "\"Open in other window\" uses another editor window, splitting the
editor if needed, never the dock."
  (mousemacs-test-with-areas
   (let ((file-window (selected-window))
         (a (get-buffer-create "mm-test-a"))
         (b (get-buffer-create "mm-test-b"))
         (log (mousemacs-test-output "mm-test-log")))
     (switch-to-buffer a)
     (display-buffer log)
     (switch-to-buffer-other-window b)
     (should (eq (window-buffer file-window) a))      ; not replaced
     (should (eq (window-buffer (selected-window)) b))
     (should (eq (mousemacs-window-area (selected-window)) 'editor))
     (should (eq (window-buffer (mousemacs-dock-window)) log))
     ;; with two editor windows, the other one is reused, no new split
     (select-window file-window)
     (let ((count (length (window-list))))
       (pop-to-buffer (get-buffer-create "mm-test-c") '(nil (inhibit-same-window . t)))
       (should (= (length (window-list)) count))
       (should (eq (window-buffer file-window) a))))))

(ert-deftest mousemacs-test-special-buffers-dont-split ()
  "A *special* buffer opens as an editor tab, not a new split."
  (mousemacs-test-with-areas
   (let ((special (get-buffer-create "*mm-test-special*")))
     (unwind-protect
         (progn
           (display-buffer special)
           (should (= (length (window-list)) 1))
           (should (eq (window-buffer) special)))
       (kill-buffer special)))))

(ert-deftest mousemacs-test-dock-not-borrowed ()
  "Emacs's own placement never puts other buffers in the dock."
  (mousemacs-test-with-areas
   (let ((log (mousemacs-test-output "mm-test-log"))
         (hidden (get-buffer-create " mm-test-hidden")))
     (unwind-protect
         (progn
           (display-buffer log)
           (let ((dock (mousemacs-dock-window)))
             (display-buffer hidden '(display-buffer-use-some-window))
             (should (eq (window-buffer dock) log))))
       (kill-buffer hidden)))))

(ert-deftest mousemacs-test-auto-save ()
  "Unsaved changes are auto-saved (for recovery after a crash), away
from the file itself."
  (should auto-save-default)
  (let* ((file (make-temp-file "mm-test-autosave" nil ".txt"))
         (buffer (find-file-noselect file)))
    (unwind-protect
        (with-current-buffer buffer
          ;; (batch Emacs doesn't auto-save, so check where it would)
          (should-not (equal (file-name-directory (make-auto-save-file-name))
                             (file-name-directory file))))
      (with-current-buffer buffer (set-buffer-modified-p nil))
      (kill-buffer buffer)
      (delete-file file)))
  (should (lookup-key menu-bar-file-menu [mousemacs-recover])))

(ert-deftest mousemacs-test-no-popwin ()
  (should-not (bound-and-true-p popwin-mode)))

;;;; Byte compilation

(ert-deftest mousemacs-test-byte-compile ()
  "All Mousemacs files byte-compile without errors."
  (let ((byte-compile-dest-file-function
         (lambda (_) (make-temp-file "mousemacs-test" nil ".elc")))
        (byte-compile-log-warning-function #'ignore))
    (dolist (file (directory-files-recursively mousemacs-path "\\.el\\'"))
      (ert-info ((format "compiling %s" (file-relative-name file mousemacs-path)))
        (should (byte-compile-file file))))))

;;;; Reopening files at start-up

(ert-deftest mousemacs-test-reopen-files ()
  "The files open in the editor are remembered in tab order, and
reopened with the same one on screen; gone and large files are skipped."
  (let* ((dir (make-temp-file "mm-reopen" t))
         (mousemacs-open-files-file (expand-file-name "open.eld" dir))
         (mousemacs-reopen-files t)
         (a (expand-file-name "a.txt" dir))
         (b (expand-file-name "b.txt" dir))
         (big (expand-file-name "big.txt" dir))
         (gone (expand-file-name "gone.txt" dir)))
    (unwind-protect
        (save-window-excursion
          (dolist (f (list a b big)) (with-temp-file f (insert "x\n")))
          (let ((ba (find-file-noselect a)) (bb (find-file-noselect b)))
            (switch-to-buffer bb)
            (mousemacs-save-open-files)
            (let ((saved (mousemacs--saved-open-files)))
              (should (equal (seq-filter (lambda (f) (member f (list a b))) (plist-get saved :files))
                             (seq-filter (lambda (f) (member f (list a b))) (mousemacs--open-files))))
              (should (equal (plist-get saved :current) b)))
            (kill-buffer ba) (kill-buffer bb))
          ;; Emacs restarts
          (with-temp-file mousemacs-open-files-file
            (prin1 (list :files (list a gone big b) :current b) (current-buffer)))
          (switch-to-buffer (get-buffer-create "*mm-start*"))
          (let ((large-file-warning-threshold 5))
            (with-temp-file big (insert "more than one byte\n"))
            (with-temp-file a (insert "x"))
            (with-temp-file b (insert "y"))
            (mousemacs-reopen-files))
          (should (get-file-buffer a))
          (should (get-file-buffer b))
          (should-not (get-file-buffer big))
          (should-not (get-file-buffer gone))
          (should (eq (window-buffer) (get-file-buffer b))))
      (dolist (f (list a b big))
        (when (get-file-buffer f) (kill-buffer (get-file-buffer f))))
      (when (get-buffer "*mm-start*") (kill-buffer "*mm-start*"))
      (delete-directory dir t))))

(ert-deftest mousemacs-test-reopen-keeps-command-line-file ()
  "A file opened from the command line stays on screen."
  (let* ((dir (make-temp-file "mm-reopen" t))
         (mousemacs-open-files-file (expand-file-name "open.eld" dir))
         (a (expand-file-name "a.txt" dir))
         (cli (expand-file-name "cli.txt" dir)))
    (unwind-protect
        (save-window-excursion
          (dolist (f (list a cli)) (with-temp-file f (insert "x")))
          (with-temp-file mousemacs-open-files-file
            (prin1 (list :files (list a) :current a) (current-buffer)))
          (switch-to-buffer (find-file-noselect cli))
          (mousemacs-reopen-files)
          (should (get-file-buffer a))
          (should (eq (window-buffer) (get-file-buffer cli))))
      (dolist (f (list a cli))
        (when (get-file-buffer f) (kill-buffer (get-file-buffer f))))
      (delete-directory dir t))))

(ert-deftest mousemacs-test-reopen-menu ()
  "File > Reopen Files at Start-up is a toggle, and the hooks are set."
  (should (eq (lookup-key menu-bar-file-menu [mousemacs-reopen-files])
              'mousemacs-toggle-reopen-files))
  (should save-place-mode)
  (should (memq #'mousemacs--reopen-at-startup emacs-startup-hook))
  (should (memq #'mousemacs-save-open-files kill-emacs-hook)))

;;;; Go to Definition

(ert-deftest mousemacs-test-go-to-definition-menu ()
  "Right-click has Go to Definition, Find References and Go Back first,
in code only."
  (let ((items (seq-filter #'symbolp (mapcar #'car-safe (cdr menu-bar-edit-menu)))))
    ;; in this order, before Emacs's own first item
    (should (equal (seq-filter (lambda (k) (memq k '(mousemacs-go-to-definition mousemacs-find-references
                                                     mousemacs-go-back mousemacs-code-separator undo)))
                               items)
                   '(mousemacs-go-to-definition mousemacs-find-references
                     mousemacs-go-back mousemacs-code-separator undo))))
  (with-temp-buffer
    (emacs-lisp-mode)
    (should (mousemacs--code-buffer-p)))
  (with-temp-buffer
    (text-mode)
    (should-not (mousemacs--code-buffer-p))))

(ert-deftest mousemacs-test-go-to-definition-at-click ()
  "Go to Definition goes to the definition of the name clicked, and
Go Back comes back."
  (let* ((dir (make-temp-file "mm-def" t))
         (file (expand-file-name "defs.el" dir)))
    (unwind-protect
        (save-window-excursion
          (with-temp-file file
            (insert "(defun mm-test-target () 1)\n\n(mm-test-target)\n"))
          (switch-to-buffer (find-file-noselect file))
          (eval-buffer)
          (goto-char (point-min))
          (let* ((use (save-excursion (goto-char (point-max))
                                      (search-backward "mm-test-target") (1+ (point))))
                 ;; a right-click on the use, at the end of the file
                 (last-nonmenu-event
                  (list 'mouse-3 (list (selected-window) use '(0 . 0) 0))))
            (cl-letf (((symbol-function 'posn-area) #'ignore))
              (mousemacs-go-to-definition))
            (should (looking-at "(defun mm-test-target\\|mm-test-target ()"))
            (mousemacs-go-back)
            (should (= (point) use))))
      (when (get-file-buffer file) (kill-buffer (get-file-buffer file)))
      (fmakunbound 'mm-test-target)
      (delete-directory dir t))))

(ert-deftest mousemacs-test-dumb-jump-fallback ()
  "Languages with no backend of their own use dumb-jump, which
searches the file's folder outside a project, never the home folder."
  (should (memq #'dumb-jump-xref-activate (default-value 'xref-backend-functions)))
  (should (equal dumb-jump-default-project "."))
  (let* ((dir (make-temp-file "mm-dj" t))
         (default-directory (file-name-as-directory dir)))
    (unwind-protect
        (with-temp-buffer
          (python-mode)
          (should (eq (xref-find-backend) 'dumb-jump)))
      (delete-directory dir t))))

(ert-deftest mousemacs-test-find-references-in-project ()
  "Find References with dumb-jump lists every use in the project, not
only those in the file."
  (let* ((dir (file-name-as-directory (make-temp-file "mm-refs" t)))
         (default-directory dir)
         shown)
    (unwind-protect
        (progn
          (call-process "git" nil nil nil "init" "-q")
          (with-temp-file "util.py" (insert "def total(items):\n    return sum(items)\n"))
          (with-temp-file "main.py" (insert "from util import total\nprint(total([1]))\n"))
          (with-current-buffer (find-file-noselect (expand-file-name "main.py" dir))
            (goto-char (point-max)) (search-backward "total(")
            (cl-letf (((symbol-function 'xref-show-xrefs)
                       (lambda (fetcher _display) (setq shown (funcall fetcher)))))
              (let ((last-nonmenu-event nil))
                (mousemacs-find-references)))
            (kill-buffer))
          (should (equal (sort (mapcar (lambda (x)
                                         (format "%s:%d"
                                                 (file-name-nondirectory (xref-location-group (xref-item-location x)))
                                                 (xref-location-line (xref-item-location x))))
                                       shown)
                               #'string<)
                         '("main.py:1" "main.py:2" "util.py:1"))))
      (delete-directory dir t))))

;;;; Spelling

(ert-deftest mousemacs-test-spelling-menu ()
  "Fix Spelling... is on the right-click menu, and Check Spelling is a
toggle in the Edit menu."
  (should (eq (lookup-key menu-bar-edit-menu [mousemacs-fix-spelling]) 'mousemacs-fix-spelling))
  (should (eq (lookup-key menu-bar-edit-menu [mousemacs-toggle-spelling]) 'mousemacs-toggle-spelling))
  (should (memq #'mousemacs--spelling-hook text-mode-hook))
  (should (memq #'mousemacs--spelling-hook prog-mode-hook)))

(ert-deftest mousemacs-test-spelling-needs-a-program ()
  "With no spelling program, nothing is checked, and turning spelling
on says how to get one."
  (let ((mousemacs-spelling-programs '("no-such-speller"))
        (mousemacs-spelling nil)
        said)
    (with-temp-buffer
      (text-mode)
      (should-not (bound-and-true-p flyspell-mode)))
    (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (setq said (apply #'format fmt args))))
              ((symbol-function 'customize-save-variable) (lambda (&rest _) (error "Not saved"))))
      (mousemacs-toggle-spelling))
    (should (string-match-p "needs a spelling program" said))
    (should-not mousemacs-spelling)))

(ert-deftest mousemacs-test-spelling-underlines-and-fixes ()
  "Misspelt words are underlined in text, and in code only in comments;
Fix Spelling... offers suggestions for the word clicked."
  (skip-unless (executable-find "aspell"))
  (let ((mousemacs-spelling t)
        (mousemacs-spelling-programs '("aspell")))
    (with-temp-buffer
      (text-mode)
      (should flyspell-mode)
      (insert "I recieve mail")
      (flyspell-buffer)
      (goto-char (point-min)) (search-forward "recieve")
      (let ((pos (- (point) 3)))
        (should (mousemacs--misspelt-at pos))
        (should-not (mousemacs--misspelt-at (point-min)))
        (let ((last-nonmenu-event (list 'mouse-3 (list (selected-window) pos '(0 . 0) 0)))
              offered)
          (set-window-buffer (selected-window) (current-buffer))
          (cl-letf (((symbol-function 'flyspell-emacs-popup)
                     (lambda (_event poss _word) (setq offered (nth 2 poss)) nil)))
            (should (mousemacs--misspelt-at-click-p))
            (mousemacs-fix-spelling))
          (should (member "receive" offered)))))
    (with-temp-buffer
      (emacs-lisp-mode)
      (should flyspell-mode)
      (should (eq flyspell-generic-check-word-predicate #'flyspell-generic-progmode-verify)))))

;;;; The welcome page

(ert-deftest mousemacs-test-welcome-page ()
  "The welcome page has the start buttons, recent files, sections added
by other configs, tips and the start-up box; Help > Welcome shows it."
  (let* ((dir (make-temp-file "mm-welcome" t))
         (file (expand-file-name "notes.txt" dir))
         (recentf-list (list file (expand-file-name "gone.txt" dir)))
         (mousemacs-welcome t)
         (mousemacs-welcome-title "Testmacs")
         (mousemacs-welcome-sections
          (list (lambda ()
                  (mousemacs-welcome-heading "Extra")
                  (insert "  ")
                  (mousemacs-welcome-button "Do It" #'ignore)
                  (insert "\n"))
                (lambda () (error "Broken section")))))
    (unwind-protect
        (save-window-excursion
          (with-temp-file file (insert "x"))
          (mousemacs-welcome)
          (should (eq major-mode 'mousemacs-welcome-mode))
          (should (eq (mousemacs-buffer-area (current-buffer)) 'editor))
          (let ((text (buffer-string)))
            (should (string-match-p "Testmacs" text))
            (dolist (label '("New File" "Open File..." "Open Folder..." "notes.txt"
                             "Extra" "Do It" "Tips" "[x] Show this at start-up"))
              (should (string-match-p (regexp-quote label) text)))
            ;; files that have gone aren't listed; a broken section doesn't stop the page
            (should-not (string-match-p "gone.txt" text))
            (should (string-match-p "Broken section" text)))
          ;; a recent file opens with a click
          (goto-char (point-min)) (search-forward "notes.txt")
          (push-button (1- (point)))
          (should (equal (buffer-file-name) file)))
      (when (get-file-buffer file) (kill-buffer (get-file-buffer file)))
      (when (get-buffer "Welcome") (kill-buffer "Welcome"))
      (delete-directory dir t)))
  (should (eq (lookup-key menu-bar-help-menu [mousemacs-welcome]) 'mousemacs-welcome)))

(ert-deftest mousemacs-test-welcome-at-start-up ()
  "With no file open at start-up, the welcome page shows, or an Untitled
tab if it is turned off; its box turns it off."
  (should (eq mousemacs-start-page-function #'mousemacs--start-page))
  (save-window-excursion
    (let ((mousemacs-welcome t))
      (mousemacs--start-page)
      (should (equal (buffer-name) "Welcome"))
      (cl-letf (((symbol-function 'customize-save-variable)
                 (lambda (var value) (set var value))))
        (mousemacs-welcome-toggle))
      (should-not mousemacs-welcome)
      (should (string-match-p (regexp-quote "[ ] Show this at start-up")
                              (with-current-buffer "Welcome" (buffer-string))))
      (kill-buffer "Welcome")
      (mousemacs--start-page)
      (should (string-prefix-p "Untitled" (buffer-name)))
      (let ((kill-buffer-query-functions nil)) (kill-buffer)))))

;;; mousemacs-test.el ends here

(ert-deftest mousemacs-test-text-size-menu ()
  "Text Size is a submenu of the Edit (right-click) menu, and its
items change and reset the buffer's text size."
  (should (lookup-key global-map [menu-bar edit Text\ Size Bigger\ Text]))
  (with-temp-buffer
    (mousemacs-text-bigger)
    (mousemacs-text-bigger)
    (should (= text-scale-mode-amount 2))
    (mousemacs-text-smaller)
    (should (= text-scale-mode-amount 1))
    (mousemacs-text-normal)
    (should (= text-scale-mode-amount 0))))

(ert-deftest mousemacs-test-reveal ()
  "Reveal in Finder (or its namesake elsewhere) is on a tab's right-click
menu and the File menu, for files and folders on disk, and asks the
system's file manager to show them."
  (should (lookup-key menu-bar-file-menu [mousemacs-reveal]))
  (let* ((dir (file-name-as-directory (make-temp-file "mousemacs-reveal" t)))
         (file (expand-file-name "a.txt" dir))
         calls)
    (write-region "x" nil file)
    (let ((buffer (find-file-noselect file)))
      (unwind-protect
          (cl-letf (((symbol-function 'call-process)
                     (lambda (program &rest args) (push (cons program args) calls) 0))
                    ((symbol-function 'executable-find) #'identity))
            (let ((mousemacs-tab-menu-buffer buffer))
              (should (seq-find (lambda (item)
                                  (and (vectorp item)
                                       (equal (aref item 0) mousemacs-reveal-label)))
                                (mousemacs-tab-menu)))
              (mousemacs-tab-reveal))
            (let ((call (car calls)))
              (pcase system-type
                ('darwin (should (equal call (list "open" nil 0 nil "-R" file))))
                ('windows-nt (should (equal (car call) "explorer")))
                (_ (should (equal call (list "xdg-open" nil 0 nil dir))))))
            ;; a folder tab reveals the folder
            (let ((folder (dired-noselect dir)))
              (unwind-protect
                  (should (equal (mousemacs--reveal-target folder) dir))
                (kill-buffer folder)))
            ;; an unsaved buffer has nothing to reveal
            (with-temp-buffer
              (should-not (mousemacs--reveal-target (current-buffer)))
              (should-error (mousemacs-reveal-this-file) :type 'user-error)))
        (kill-buffer buffer)
        (delete-directory dir t)))))
