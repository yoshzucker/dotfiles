;;; my-ui-mouse-test.el --- The lists in the context menu  -*- lexical-binding: t; -*-

;;; Commentary:

;; The File and Buffer submenus are built anew at each click.  These tests
;; build them and choose from them, as a click would.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'easymenu)
(require 'my-test)

(defvar recentf-list)

(defvar my-ui-mouse-test--loaded
  (my-test-load (my-test-module "my-ui-mouse")
                "\\`(def[a-z]+ my/\\(?:context-menu-\\|open-file-by-dialog\\)")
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

(provide 'my-ui-mouse-test)

;;; my-ui-mouse-test.el ends here
