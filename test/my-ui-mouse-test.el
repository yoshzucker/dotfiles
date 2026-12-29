;;; my-ui-mouse-test.el --- The lists in the context menu  -*- lexical-binding: t; -*-

;;; Commentary:

;; The File and Buffer submenus are built anew at each click.  These tests
;; build them and choose from them, as a click would.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'easymenu)
(require 'my-test)
(require 'dired)

(defvar recentf-list)

(defvar my-ui-mouse-test--loaded
  (my-test-load (my-test-module "my-ui-mouse")
                "\\`(def[a-z]+ my/\\(?:context-menu-\\|open-file-by-dialog\\|dired-trash-at\\)")
  "How many of the definitions under test the module gave up.")

(defun my-ui-mouse-test--entries (function)
  "The (LABEL . COMMAND) pairs of the submenu FUNCTION adds."
  (let ((menu (make-sparse-keymap)) entries)
    (funcall function menu nil)
    (map-keymap
     (lambda (_ item)
       (let ((submenu (seq-find #'keymapp (cdr item))))
         (map-keymap (lambda (_ entry)
                       (push (cons (nth 1 entry) (nth 2 entry)) entries))
                     (indirect-function submenu))))
     menu)
    (nreverse entries)))

(defmacro my-ui-mouse-test--with-files (names &rest body)
  "Run BODY in a directory `dir' holding files NAMES."
  (declare (indent 1))
  `(let* ((dir (file-name-as-directory
                (file-truename (make-temp-file "mouse" t))))
          (find-file-hook nil))
     (unwind-protect
         (save-window-excursion
           (dolist (name ,names)
             (write-region "" nil (expand-file-name name dir) nil 'silent))
           ,@body)
       (dolist (buffer (buffer-list))
         (when (string-prefix-p dir (or (buffer-file-name buffer) ""))
           (kill-buffer buffer)))
       (delete-directory dir t))))

(ert-deftest my-ui-mouse-test-the-definitions-were-read ()
  (should (>= my-ui-mouse-test--loaded 10)))

(ert-deftest my-ui-mouse-test-an-open-file-is-a-click-away ()
  (my-ui-mouse-test--with-files '("one" "two")
    (find-file (expand-file-name "one" dir))
    (find-file (expand-file-name "two" dir))
    (let ((entries (my-ui-mouse-test--entries #'my/context-menu-buffer)))
      (should-not (assoc "two" entries))
      (call-interactively (cdr (assoc "one" entries)))
      (should (equal "one" (buffer-name (window-buffer)))))))

(ert-deftest my-ui-mouse-test-a-recent-file-is-listed-until-it-is-open ()
  (my-ui-mouse-test--with-files '("one" "two")
    (find-file (expand-file-name "two" dir))
    (let* ((recentf-list (list (expand-file-name "two" dir)
                               dir
                               (expand-file-name "one" dir)))
           (entries (my-ui-mouse-test--entries #'my/context-menu-file))
           (files (seq-filter (lambda (e) (string-match-p "  (" (or (car e) "")))
                              entries)))
      (should (assoc "Open File..." entries))
      (should (= 1 (length files)))
      (should (string-prefix-p "one  (" (caar files)))
      (call-interactively (cdar files))
      (should (equal "one" (buffer-name (window-buffer)))))))

(ert-deftest my-ui-mouse-test-the-lists-stop-somewhere ()
  (let ((recentf-list (mapcar (lambda (n) (format "/none/%d" n))
                              (number-sequence 1 100))))
    (should (= my/context-menu-list-length
               (length (my/context-menu-recent-files))))))

;; The Trash in these tests is a directory of their own.  The system's own
;; Trash, where there is one, is put in its place: `move-file-to-trash' asks
;; it before `trash-directory'.
(defmacro my-ui-mouse-test--in-dired (names &rest body)
  "Run BODY in Dired on a directory `dir' holding files NAMES.
Files moved to the Trash land in `trash-directory'."
  (declare (indent 1))
  `(my-ui-mouse-test--with-files ,names
     (let* ((trash-directory (make-temp-file "trash" t))
            (dired-deletion-confirmer #'always)
            (dired-buffer (dired-noselect dir)))
       (unwind-protect
           (cl-letf (((symbol-function 'system-move-file-to-trash)
                      (lambda (file)
                        (rename-file file (file-name-as-directory
                                           trash-directory)))))
             (with-current-buffer dired-buffer ,@body))
         (kill-buffer dired-buffer)
         (delete-directory trash-directory t)))))

(defun my-ui-mouse-test--pos-of (name)
  "Where the file NAME is listed in this Dired buffer."
  (save-excursion
    (dired-goto-file (expand-file-name name default-directory))
    (point)))

(ert-deftest my-ui-mouse-test-the-file-clicked-on-goes-to-the-trash ()
  (my-ui-mouse-test--in-dired '("one" "two")
    (goto-char (my-ui-mouse-test--pos-of "two"))
    (let ((item (my/dired-trash-at (current-buffer)
                                   (my-ui-mouse-test--pos-of "one"))))
      (should (equal "Move to Trash" (car item)))
      (funcall (cdr item)))
    (should-not (file-exists-p (expand-file-name "one" dir)))
    (should (file-exists-p (expand-file-name "two" dir)))
    (should (directory-files trash-directory nil "one"))))

(ert-deftest my-ui-mouse-test-the-marked-files-go-when-one-of-them-is-clicked ()
  (my-ui-mouse-test--in-dired '("one" "two" "three")
    (dolist (name '("one" "two"))
      (goto-char (my-ui-mouse-test--pos-of name))
      (dired-mark 1))
    (let ((item (my/dired-trash-at (current-buffer)
                                   (my-ui-mouse-test--pos-of "two"))))
      (should (equal "Move Marked Files to Trash" (car item)))
      (funcall (cdr item)))
    (should-not (file-exists-p (expand-file-name "one" dir)))
    (should-not (file-exists-p (expand-file-name "two" dir)))
    (should (file-exists-p (expand-file-name "three" dir)))
    (should (equal '("one" "two")
                   (directory-files trash-directory nil "\\`[^.]")))))

(ert-deftest my-ui-mouse-test-an-unmarked-file-goes-alone ()
  (my-ui-mouse-test--in-dired '("one" "two")
    (goto-char (my-ui-mouse-test--pos-of "one"))
    (dired-mark 1)
    (funcall (cdr (my/dired-trash-at (current-buffer)
                                     (my-ui-mouse-test--pos-of "two"))))
    (should (file-exists-p (expand-file-name "one" dir)))
    (should-not (file-exists-p (expand-file-name "two" dir)))
    (should (directory-files trash-directory nil "two"))))

(ert-deftest my-ui-mouse-test-no-trash-item-off-a-file ()
  (my-ui-mouse-test--in-dired '("one")
    (should-not (my/dired-trash-at (current-buffer) (point-min)))))

(provide 'my-ui-mouse-test)

;;; my-ui-mouse-test.el ends here
