;;; my-app-org-txt-test.el --- A .txt that says it is Org is Org  -*- lexical-binding: t; -*-

;;; Commentary:

;; On Windows some notes are kept as .txt, with Org named on the first line,
;; for the sake of a program that does not read .org.  Whatever lists the
;; notes has to list those and leave plain .txt files alone.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'org)
(require 'org-agenda)
(require 'my-test)

(defvar my-app-org-txt-test--loaded
  (my-test-load (my-test-module "my-app-org")
                (concat "\\`(def[a-z]+ \\(?:my/org-unlisted-[a-z-]+"
                        "\\|my/org-file-p\\|my/org-files-under"
                        "\\|my/org-agenda-exclude-regexps"
                        "\\|my/org-agenda-file-excluded-p\\|my/org-moor-files"
                        "\\|my/find-org-recursive\\|my/find-todo-files"
                        "\\|my/org-roam-file-org-p"
                        "\\|my/consult-org-headings-all\\) "))
  "How many of the definitions under test the module gave up.")

(defconst my-app-org-txt-test--files
  '(("a.org" . "* NEXT a\n")
    ("noted.txt" . "# -*- mode: org -*-\n* NEXT noted\n")
    ("plain.txt" . "* NEXT not a heading\n")
    ("late.txt" . "text\n# -*- mode: org -*-\n* NEXT too late\n")
    ("x-fixture.txt" . "# -*- mode: org -*-\n* NEXT fixture\n")
    ("daily/kept.txt" . "# -*- mode: org -*-\n* NEXT kept\n")
    ("archive/old.txt" . "# -*- mode: org -*-\n* NEXT old\n")))

(defmacro my-app-org-txt-test--with-notes (&rest body)
  "Run BODY with `org-directory' holding `my-app-org-txt-test--files'."
  (declare (indent 0))
  `(let* ((org-directory (file-name-as-directory (make-temp-file "memex" t)))
          (org-agenda-files nil))
     (unwind-protect
         (progn
           (pcase-dolist (`(,name . ,text) my-app-org-txt-test--files)
             (let ((file (expand-file-name name org-directory)))
               (make-directory (file-name-directory file) t)
               (write-region text nil file nil 'silent)))
           ,@body)
       (delete-directory org-directory t))))

(defun my-app-org-txt-test--names (files)
  "Return the names of FILES, sorted."
  (sort (mapcar #'file-name-nondirectory files) #'string<))

(ert-deftest my-app-org-txt-test-the-definitions-were-read ()
  (should (>= my-app-org-txt-test--loaded 12)))

(ert-deftest my-app-org-txt-test-the-first-line-decides-as-it-does-for-emacs ()
  "The answer is the mode Emacs opens the file in."
  (dolist (case '(("# -*- mode: org -*-\n" . t)
                  ("-*- org -*-\n" . t)
                  ("# -*- coding: utf-8; mode: org -*-\r\n" . t)
                  ("# -*- Mode: Org; coding: utf-8 -*-\n" . t)
                  ("\ufeff# -*- mode: org -*-\n" . t)
                  ("# -*- mode: outline -*-\n" . nil)
                  ("mode: org\n" . nil)
                  ("" . nil)))
    (let ((file (make-temp-file "my-app-org-txt-test" nil ".txt")))
      (unwind-protect
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region (car case) nil file nil 'silent)
            (should (eq (cdr case) (and (my/org-file-p file) t)))
            (let ((buffer (find-file-noselect file)))
              (unwind-protect
                  (should (eq (cdr case)
                              (with-current-buffer buffer
                                (and (derived-mode-p 'org-mode) t))))
                (kill-buffer buffer))))
        (delete-file file)))))

(ert-deftest my-app-org-txt-test-the-agenda-has-it-with-and-without-rg ()
  (my-app-org-txt-test--with-notes
    (when (executable-find "rg")
      (should (equal '("a.org" "kept.txt" "noted.txt")
                     (my-app-org-txt-test--names
                      (my/find-todo-files org-directory)))))
    (cl-letf (((symbol-function 'executable-find) #'ignore))
      (should (equal '("a.org" "kept.txt" "noted.txt")
                     (my-app-org-txt-test--names
                      (my/find-todo-files org-directory)))))))

(ert-deftest my-app-org-txt-test-the-agenda-shows-its-tasks ()
  "From the file on disk to a line in the listing."
  (my-app-org-txt-test--with-notes
    (let ((org-todo-keywords '((sequence "NEXT" "|" "DONE")))
          (org-agenda-files (my/find-todo-files org-directory)))
      (unwind-protect
          (save-window-excursion
            (org-todo-list)
            (should (string-match-p "NEXT noted" (buffer-string)))
            (should-not (string-match-p "not a heading" (buffer-string))))
        (dolist (file org-agenda-files)
          (when-let* ((buffer (find-buffer-visiting file)))
            (kill-buffer buffer)))))))

(ert-deftest my-app-org-txt-test-the-heading-search-and-moor-have-it ()
  (my-app-org-txt-test--with-notes
    (let (offered)
      (cl-letf (((symbol-function 'consult-org-heading)
                 (lambda (_match files) (setq offered files))))
        (my/consult-org-headings-all))
      (dolist (files (list offered (my/org-moor-files)))
        (should (equal '("a.org" "kept.txt" "noted.txt" "x-fixture.txt")
                       (my-app-org-txt-test--names files)))))))

(ert-deftest my-app-org-txt-test-org-roam-is-refused-plain-text-only ()
  (my-app-org-txt-test--with-notes
    (cl-flet ((asked (name)
                (my/org-roam-file-org-p (expand-file-name name org-directory))))
      (should (asked "a.org"))
      (should (asked "noted.txt"))
      (should-not (asked "plain.txt"))
      ;; the old name of a renamed file, to be taken out of the database
      (should (asked "gone.txt")))))

(provide 'my-app-org-txt-test)

;;; my-app-org-txt-test.el ends here
