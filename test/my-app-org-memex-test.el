;;; my-app-org-memex-test.el --- memex's changes are committed  -*- lexical-binding: t; -*-

;;; Commentary:

;; What changed in memex is committed, all of it, with the files named in
;; the message, where the repository has `memex.autocommit' turned on; not
;; where it is off or unset, nor where nothing changed.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'my-test)

(defvar my-app-org-memex-test--loaded
  (my-test-load (my-test-module "my-app-org")
                "\\`(def[a-z]+ my/memex-")
  "How many of the definitions under test the module gave up.")

(defun my-app-org-memex-test--git (dir &rest args)
  "Output of git with ARGS in DIR, which must succeed."
  (let ((default-directory dir))
    (with-temp-buffer
      (unless (zerop (apply #'call-process "git" nil t nil args))
        (error "git %s: %s" args (buffer-string)))
      (string-trim (buffer-string)))))

(defmacro my-app-org-memex-test--in-repo (&rest body)
  "Run BODY with `dir' a new repository, its history kept elsewhere.
`memex.autocommit' is turned on in it."
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory (make-temp-file "memex" t)))
          (git-dir (make-temp-file "memex-git" t)))
     (unwind-protect
         (progn
           (my-app-org-memex-test--git
            dir "init" "--quiet" "--separate-git-dir" git-dir ".")
           (my-app-org-memex-test--git dir "config" "user.name" "Test")
           (my-app-org-memex-test--git dir "config" "user.email" "test@example.com")
           (my-app-org-memex-test--git dir "config" "memex.autocommit" "true")
           ,@body)
       (delete-directory dir t)
       (delete-directory git-dir t))))

(defun my-app-org-memex-test--write (dir name text)
  "Write TEXT to the file NAME in DIR."
  (let ((file (expand-file-name name dir)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file (insert text))))

(defun my-app-org-memex-test--commit (dir)
  "Run `my/memex-commit' on DIR and wait for it to finish."
  (let ((done nil))
    (my/memex-commit dir (lambda () (setq done t)))
    (with-timeout (10 (error "my/memex-commit did not finish"))
      (while (not done) (accept-process-output nil 0.05)))))

(defun my-app-org-memex-test--count (dir)
  "How many commits DIR has."
  (string-to-number
   (my-app-org-memex-test--git dir "rev-list" "--count" "--all")))

(ert-deftest my-app-org-memex-test-definitions-are-there ()
  (should (>= my-app-org-memex-test--loaded 5)))

(ert-deftest my-app-org-memex-test-off-nothing-committed ()
  (my-app-org-memex-test--in-repo
    (my-app-org-memex-test--write dir "note.org" "* A\n")
    (dolist (off '("false" nil))
      (if off
          (my-app-org-memex-test--git dir "config" "memex.autocommit" off)
        (my-app-org-memex-test--git dir "config" "--unset" "memex.autocommit"))
      (my-app-org-memex-test--commit dir)
      (should (= 0 (my-app-org-memex-test--count dir)))
      (should-not (string-empty-p
                   (my-app-org-memex-test--git dir "status" "--porcelain"))))))

(ert-deftest my-app-org-memex-test-the-first-commit-when-turned-on ()
  (my-app-org-memex-test--in-repo
    (my-app-org-memex-test--write dir "note.org" "* A\n")
    (my-app-org-memex-test--commit dir)
    (should (= 1 (my-app-org-memex-test--count dir)))))

(ert-deftest my-app-org-memex-test-every-change-is-committed ()
  (my-app-org-memex-test--in-repo
    (my-app-org-memex-test--write dir "note.org" "* A\n")
    (my-app-org-memex-test--write dir "gone.org" "* B\n")
    (my-app-org-memex-test--git dir "add" "--all")
    (my-app-org-memex-test--git dir "commit" "--quiet" "-m" "First")
    (my-app-org-memex-test--write dir "note.org" "* A rewritten\n")
    (delete-file (expand-file-name "gone.org" dir))
    (my-app-org-memex-test--write dir "health/new.org" "* C\n")
    (my-app-org-memex-test--commit dir)
    (should (= 2 (my-app-org-memex-test--count dir)))
    (should (string-empty-p
             (my-app-org-memex-test--git dir "status" "--porcelain")))
    (should (equal "Update gone.org, health/new.org, note.org"
                   (my-app-org-memex-test--git
                    dir "log" "-1" "--format=%s")))))

(ert-deftest my-app-org-memex-test-nothing-changed-no-commit ()
  (my-app-org-memex-test--in-repo
    (my-app-org-memex-test--write dir "note.org" "* A\n")
    (my-app-org-memex-test--git dir "add" "--all")
    (my-app-org-memex-test--git dir "commit" "--quiet" "-m" "First")
    (my-app-org-memex-test--commit dir)
    (should (= 1 (my-app-org-memex-test--count dir)))))

(ert-deftest my-app-org-memex-test-no-repository-nothing-done ()
  (let ((dir (file-name-as-directory (make-temp-file "memex" t))))
    (unwind-protect
        (progn
          (my-app-org-memex-test--write dir "note.org" "* A\n")
          (my-app-org-memex-test--commit dir)
          (should-not (file-exists-p (expand-file-name ".git" dir))))
      (delete-directory dir t))))

(ert-deftest my-app-org-memex-test-many-files-are-counted ()
  (should (equal "Update a, b, c and 2 more"
                 (my/memex-commit-message '("a" "b" "c" "d" "e")))))

(provide 'my-app-org-memex-test)

;;; my-app-org-memex-test.el ends here
