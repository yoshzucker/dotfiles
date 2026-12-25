;;; my-app-org-unlisted-test.el --- What is not notes stays out of the lists  -*- lexical-binding: t; -*-

;;; Commentary:

;; archive/, sources/ and claude/ directly under memex hold Org files that
;; are not notes.  Every listing of the notes leaves them out, and only them:
;; a directory of the same name further down holds notes like any other.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'org)
(require 'org-agenda)
(require 'my-test)

(defvar my-app-org-unlisted-test--loaded
  (my-test-load (my-test-module "my-app-org")
                (concat "\\`(def[a-z]+ \\(?:my/org-unlisted-[a-z-]+"
                        "\\|my/org-file-p\\|my/org-files-under"
                        "\\|my/org-agenda-exclude-regexps"
                        "\\|my/org-agenda-file-excluded-p"
                        "\\|my/org-moor-files\\|my/org-moor-take-files"
                        "\\|my/find-org-recursive\\|my/find-todo-files"
                        "\\|my/consult-org-headings-all\\) "))
  "How many of the definitions under test the module gave up.")

(defconst my-app-org-unlisted-test--files
  '("note.org"
    "archive/old.org"
    "Archive/older.org"
    "sources/s1/record.org"
    "claude/steps.txt"
    "topic/claude/kept.org"
    "topic/sources/kept-too.org"))

(defmacro my-app-org-unlisted-test--with-notes (&rest body)
  "Run BODY with `org-directory' holding `my-app-org-unlisted-test--files'."
  (declare (indent 0))
  `(let* ((org-directory (file-name-as-directory (make-temp-file "memex" t)))
          (org-agenda-files nil))
     (unwind-protect
         (progn
           (dolist (name my-app-org-unlisted-test--files)
             (let ((file (expand-file-name name org-directory)))
               (make-directory (file-name-directory file) t)
               (write-region "# -*- mode: org -*-\n* NEXT x\n" nil file
                             nil 'silent)))
           ,@body)
       (delete-directory org-directory t))))

(defun my-app-org-unlisted-test--names (files)
  "Return FILES relative to `org-directory', sorted."
  (sort (mapcar (lambda (f) (file-relative-name f org-directory)) files)
        #'string<))

(defconst my-app-org-unlisted-test--notes
  '("note.org" "topic/claude/kept.org" "topic/sources/kept-too.org"))

(ert-deftest my-app-org-unlisted-test-the-definitions-were-read ()
  (should (>= my-app-org-unlisted-test--loaded 12)))

(ert-deftest my-app-org-unlisted-test-only-the-top-directory-is-unlisted ()
  (let ((org-directory "~/Documents/memex/"))
    (should (my/org-unlisted-file-p "~/Documents/memex/claude/a.txt"))
    (should (my/org-unlisted-file-p
             (expand-file-name "~/Documents/memex/claude/")))
    (should (my/org-unlisted-file-p "~/Documents/memex/Archive/a.org"))
    (should-not (my/org-unlisted-file-p "~/Documents/memex/claude"))
    (should-not (my/org-unlisted-file-p "~/Documents/memex/claude.org"))
    (should-not (my/org-unlisted-file-p "~/Documents/memex/claudes/a.org"))
    (should-not (my/org-unlisted-file-p "~/Documents/memex/x/claude/a.org"))
    (should-not (my/org-unlisted-file-p nil))))

(ert-deftest my-app-org-unlisted-test-the-agenda-leaves-them-out ()
  (my-app-org-unlisted-test--with-notes
    (should (equal my-app-org-unlisted-test--notes
                   (my-app-org-unlisted-test--names
                    (my/find-todo-files org-directory))))
    (cl-letf (((symbol-function 'executable-find) #'ignore))
      (should (equal my-app-org-unlisted-test--notes
                     (my-app-org-unlisted-test--names
                      (my/find-todo-files org-directory)))))))

(ert-deftest my-app-org-unlisted-test-heading-search-and-moor-leave-them-out ()
  (my-app-org-unlisted-test--with-notes
    (let (offered)
      (cl-letf (((symbol-function 'consult-org-heading)
                 (lambda (_match files) (setq offered files))))
        (my/consult-org-headings-all))
      (dolist (files (list offered (my/org-moor-files) (my/org-moor-take-files)))
        (should (equal my-app-org-unlisted-test--notes
                       (my-app-org-unlisted-test--names files)))))))

(provide 'my-app-org-unlisted-test)

;;; my-app-org-unlisted-test.el ends here
