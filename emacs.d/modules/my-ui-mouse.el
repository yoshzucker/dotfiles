;;; my-ui-mouse.el --- Mouse support and context menu -*- lexical-binding: t; -*-

;;; Commentary:
;; Mouse wheel / pixel-scroll setup, plus the global
;; right-click context menu and its helpers.

;;; Code:

;; Mouse support
(when (fboundp 'mouse-wheel-mode)
  (mouse-wheel-mode 1))

(pixel-scroll-precision-mode 1)
(setq pixel-scroll-precision-use-momentum t
      pixel-scroll-precision-interpolate-page t
      mouse-wheel-progressive-speed nil
      mouse-wheel-follow-mouse t)

;; Context menu for mouse
(context-menu-mode 1)

(defun my/context-menu-frame (menu _click)
  "Add a \"Frame\" submenu to MENU."
  (easy-menu-add-item
   menu nil
   (easy-menu-create-menu
    "Frame"
    '(["New Frame"         make-frame-command       t]
      ["Delete Frame"      delete-frame             t]
      "---"
      ["Toggle Fullscreen" toggle-frame-fullscreen  t]
      ["Toggle Maximized"  toggle-frame-maximized   t])))
  menu)

(defun my/context-menu-window (menu _click)
  "Add a \"Window\" submenu to MENU."
  (easy-menu-add-item
   menu nil
   (easy-menu-create-menu
    "Window"
    '(["Split Below"          split-window-below    t]
      ["Split Right"          split-window-right    t]
      "---"
      ["Balance Windows"      balance-windows       t]
      "---"
      ["Quit Window"          quit-window           t]
      ["Delete Window"        delete-window         t]
      ["Delete Other Windows" delete-other-windows  t])))
  menu)

;; What is open and what was open lately are listed by name, so that going
;; to one is a click and not a prompt.  The window clicked on is the one
;; that shows it: the context menu selects that window before it opens.
(defconst my/context-menu-list-length 15
  "How many buffers, and how many recent files, the context menu lists.")

(defvar recentf-list)

(defun my/context-menu-buffers ()
  "Buffers worth going to with the mouse, last used first.
Those with a file and the Dired ones; the buffer shown here is left out."
  (seq-take
   (seq-filter (lambda (buffer)
                 (and (not (eq buffer (current-buffer)))
                      (or (buffer-file-name buffer)
                          (eq (buffer-local-value 'major-mode buffer)
                              'dired-mode))))
               (buffer-list))
   my/context-menu-list-length))

(defun my/context-menu-recent-files ()
  "Files lately seen and not open now, last seen first.
Whether each still exists is not asked: a file in the cloud or on another
machine would hold the menu up."
  (seq-take
   (seq-remove #'get-file-buffer
               (seq-remove #'directory-name-p
                           (bound-and-true-p recentf-list)))
   my/context-menu-list-length))

(defun my/context-menu-file-label (file)
  "FILE as a menu names it: its own name first, then where it is."
  (format "%s  (%s)"
          (file-name-nondirectory file)
          (abbreviate-file-name
           (directory-file-name (or (file-name-directory file) "/")))))

(defun my/open-file-by-dialog ()
  "Choose a file and open it.
Picked from a menu, this asks with the system's own file dialog."
  (interactive)
  (find-file (read-file-name "Open file: " nil nil t)))

(defun my/context-menu-file (menu _click)
  "Add a \"File\" submenu to MENU, with the files lately seen."
  (easy-menu-add-item
   menu nil
   (easy-menu-create-menu
    "File"
    `(["Open File..." my/open-file-by-dialog t]
      "---"
      ,@(mapcar (lambda (file)
                  (vector (my/context-menu-file-label file)
                          (lambda () (interactive) (find-file file))
                          t))
                (my/context-menu-recent-files)))))
  menu)

(defun my/context-menu-buffer (menu _click)
  "Add a \"Buffer\" submenu to MENU, with the buffers that are open."
  (easy-menu-add-item
   menu nil
   (easy-menu-create-menu
    "Buffer"
    `(,@(mapcar (lambda (buffer)
                  (vector (concat (buffer-name buffer)
                                  (and (buffer-file-name buffer)
                                       (buffer-modified-p buffer)
                                       " *"))
                          (lambda () (interactive) (switch-to-buffer buffer))
                          t))
                (my/context-menu-buffers))
      "---"
      ["Previous Buffer" previous-buffer   t]
      ["Next Buffer"     next-buffer       t]
      "---"
      ["Kill Buffer"     kill-this-buffer  t])))
  menu)

(defun my/context-menu-dired (menu _click)
  "Add a \"Dired\" submenu to MENU outside of Dired buffers."
  (unless (derived-mode-p 'dired-mode)
    (easy-menu-add-item
     menu nil
     (easy-menu-create-menu
      "Dired"
      '(["Open"                 dired-jump              t]
        ["Open in Other Window" dired-jump-other-window t]))))
  menu)

;; A file clicked on in Dired can be moved to the Trash.  The click does not
;; move point, so the command goes to the file clicked on itself.  The marked
;; files go together only when the one clicked on is among them; otherwise
;; just that one goes.  Always the Trash, so a slip of the mouse can be
;; undone; D keeps to `delete-by-moving-to-trash'.
(defvar dired-marker-char)
(declare-function dired-get-filename "dired")
(declare-function dired-do-delete "dired")

(defun my/dired-trash-at (buffer pos)
  "Menu label and command that move the file at POS in BUFFER to the Trash.
Nil when there is no file at POS."
  (with-current-buffer buffer
    (save-excursion
      (goto-char pos)
      (when (dired-get-filename nil t)
        (let ((marked (eq (char-after (line-beginning-position))
                          dired-marker-char)))
          (cons (if marked "Move Marked Files to Trash" "Move to Trash")
                (lambda ()
                  (interactive)
                  (with-current-buffer buffer
                    (goto-char pos)
                    (let ((delete-by-moving-to-trash t))
                      (dired-do-delete (unless marked 1)))))))))))

(defun my/context-menu-dired-trash (menu click)
  "Add an item to MENU that moves the file at CLICK in Dired to the Trash."
  (let* ((posn (and click (event-start click)))
         (window (and posn (posn-window posn)))
         (pos (and posn (posn-point posn)))
         (buffer (and (windowp window) (window-buffer window)))
         (item (and buffer (integerp pos)
                    (eq (buffer-local-value 'major-mode buffer) 'dired-mode)
                    (my/dired-trash-at buffer pos))))
    (when item
      (define-key-after menu [my-dired-trash-separator] menu-bar-separator)
      (define-key-after menu [my-dired-trash]
        `(menu-item ,(car item) ,(cdr item)))))
  menu)

;; Register so the visual order top-to-bottom is Frame, Window, File, Buffer,
;; Dired, and Move to Trash last.
;; `add-hook' prepends by default and hooks run in list order; each function
;; appends its submenu, so registering in reverse gives the desired order.
(dolist (fn '(my/context-menu-dired-trash
              my/context-menu-dired
              my/context-menu-buffer
              my/context-menu-file
              my/context-menu-window
              my/context-menu-frame))
  (add-hook 'context-menu-functions fn))

(provide 'my-ui-mouse)
;;; my-ui-mouse.el ends here
