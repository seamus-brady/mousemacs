;;; run-tests.el --- Load Mousemacs in a sandbox and run its ERT tests  -*- lexical-binding: t -*-

;;; Commentary:
;;
;; Usage:  emacs --batch -l test/run-tests.el      (or: make test)
;;
;; The config is copied into a sandbox Emacs home so the tests never
;; touch ~/.emacs.d or write into the repository.  The sandbox defaults
;; to .test-home/ in the repo and can be moved with MOUSEMACS_TEST_HOME.
;; Packages are installed into it on the first run and reused after.
;;
;; Set MOUSEMACS_TEST_SELECTOR to an ERT selector regexp to run a
;; subset of the tests.

;;; Code:

(require 'ert)
(require 'package)

(defconst mousemacs-test-repo
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "The root of the Mousemacs repository.")

(defconst mousemacs-test-home
  (file-name-as-directory
   (expand-file-name (or (getenv "MOUSEMACS_TEST_HOME") ".test-home")
                     mousemacs-test-repo))
  "Sandbox Emacs home the config is loaded from.")

;; Refresh the sandbox copy of the config, keeping installed packages.
(make-directory mousemacs-test-home t)
(copy-file (expand-file-name "init.el" mousemacs-test-repo)
           (expand-file-name "init.el" mousemacs-test-home) t)
(let ((dest (expand-file-name "mousemacs" mousemacs-test-home)))
  (when (file-directory-p dest)
    (delete-directory dest t))
  (copy-directory (expand-file-name "mousemacs" mousemacs-test-repo)
                  dest nil t t))

;; Point Emacs at the sandbox and activate already-installed packages,
;; as normal (non-batch) startup does before reading init.el.
(setq user-emacs-directory mousemacs-test-home
      package-user-dir (expand-file-name "elpa" mousemacs-test-home)
      ;; keep the test run from talking to a real Emacs server
      server-name (format "mousemacs-test-%d" (emacs-pid)))
(package-initialize)

(load (expand-file-name "init.el" mousemacs-test-home) nil t)

(load (expand-file-name "test/mousemacs-test.el" mousemacs-test-repo) nil t)

(ert-run-tests-batch-and-exit
 (let ((selector (getenv "MOUSEMACS_TEST_SELECTOR")))
   (if (and selector (not (string-empty-p selector))) selector t)))

;;; run-tests.el ends here
