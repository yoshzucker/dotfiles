;;; my-ui-panels.el --- Side panels from the ends of the tab bar -*- lexical-binding: t -*-
;;; Commentary:
;; A button at each end of the tab bar, as most applications have one in
;; the corners of their window: files on the left, on the right Claude or
;; a terminal.  The files are looked into by resting the mouse on the
;; button, and go back once a file is chosen or the mouse goes away; a
;; click keeps them out.  The right one opens and closes on a click only,
;; since it is typed into and the mouse has no business closing it.
;;
;; Where the buttons stand is `tab-bar-format', in my-ui-tabs.el.  How
;; the frame makes room for a panel kept out is my-ui-frame.el's.

;;; Code:

(use-package jamb
  :straight (jamb :host github :repo "yoshzucker/jamb" :files ("*.el"))
  :after tab-bar
  :init
  ;; `C-c t' for the panels from the keyboard: kept out and selected.
  (my/define-key
   (:map global-map :key "C-c t" #'jamb-toggle))
  :config
  (defvar my/jamb-right 'claude
    "What the button at the right end of the tab bar opens.
`claude' for this project's Claude, `terminal' for its ghostel.")

  ;;;; The buttons

  (defconst my/jamb-icon-raise 0.10
    "How far the panel buttons' icons are raised, as a part of the font's height.
The codicons sit low in PlemolJP NF: unraised, an icon's middle is
about three pixels under the middle of the tab bar at a height of 140.
Chosen by eye on the screen, between 0.05, still low, and 0.15, which
centres the icon in the row but sets it above the text beside it.")

  (defconst my/jamb-icon-overhang 0.654
    "How far past its advance a panel button's icon is drawn, in columns.
The four codicons advance 500 units in PlemolJP NF, half its em of
1000, and are drawn from 0 to 827: 327 units, 0.654 of a column, go
over to the right.  Read from the glyph's bounding box in the TTF.")

  (defun my/jamb-label (icon &optional side)
    "A panel button showing ICON, raised to the middle of the row.
With SIDE `right', space as wide as what the icon draws over the space
after it is added, so the button stands as far from the frame's right
edge as the left one stands from its left: the left one's gap is the
space before its icon, which nothing draws over.  It is added after
that space, not in its place: a space made by a `display' spec has its
background painted over the part of the icon on it, and only the icon's
left half is seen until the mouse is on the button.  A space character
lets the icon be drawn over it."
    (concat " " (propertize icon 'display `(raise ,my/jamb-icon-raise)) " "
            (when (eq side 'right)
              (propertize " " 'display
                          `(space :width ,my/jamb-icon-overhang)))))

  ;;;; Files, on the left

  (defun my/files-panel-root ()
    "The directory the files panel lists: the project's root, or this one."
    (expand-file-name (if-let* ((project (project-current)))
                          (project-root project)
                        default-directory)))

  (defun my/files-panel-buffer ()
    "A Dired listing of the project's root, of the files panel's own.
Its own buffer, not the one `dired' would show for the same directory:
the panel's keys are bound in it, and a listing visited the usual way
should not have them.  `dired-buffers' is let-bound around its making,
so `dired' never finds it to reuse; Dired is loaded first, so that the
binding is of its variable."
    (require 'dired)
    (let* ((root (my/files-panel-root))
           (name (format "*Files: %s*" (abbreviate-file-name root))))
      (or (get-buffer name)
          (let ((buffer (let ((dired-buffers nil))
                          (dired-noselect root))))
            (with-current-buffer buffer
              (rename-buffer name)
              (my/files-panel-mode 1)
              ;; A narrow panel cuts its lines rather than folding them, and
              ;; is scrolled sideways for the rest: by the trackpad or a
              ;; tilted wheel, which Emacs leaves alone unless told.
              ;; Flipped on the Mac, where the content follows the fingers.
              (setq-local truncate-lines t
                          mouse-wheel-tilt-scroll t
                          mouse-wheel-flip-direction (eq system-type 'darwin)))
            buffer))))

  (defun my/files-panel-open ()
    "Open what is on this line of the files panel.
A directory is opened in place, below its line, by dired-subtree; a file
in the main area, the way RET opens it in Dired -- see `my/open-file'."
    (interactive)
    (when-let* ((file (dired-get-filename nil t))
                ((not (member (file-name-nondirectory file) '("." "..")))))
      (if (file-directory-p file)
          (dired-subtree-toggle)
        (jamb-in-main (lambda () (my/open-file file 'auto))))))

  (defun my/files-panel-click (event)
    "Open what was clicked on in the files panel, as EVENT says."
    (interactive "e")
    (mouse-set-point event)
    (my/files-panel-open))

  (defvar-keymap my/files-panel-mode-map
    "<mouse-1>" #'my/files-panel-click
    "<mouse-2>" #'my/files-panel-click
    "RET" #'my/files-panel-open)

  (define-minor-mode my/files-panel-mode
    "The keys of the files panel: a click opens, as in a sidebar.
mouse-2 as well as mouse-1, because Dired makes a click on a file name
follow it as a link, and a link followed is mouse-2."
    :keymap my/files-panel-mode-map)

  (with-eval-after-load 'evil
    ;; Over the state maps Dired's own keys are bound in: a minor mode's
    ;; state map comes before the major mode's.
    (evil-define-key* '(normal motion) my/files-panel-mode-map
      [mouse-1] #'my/files-panel-click
      [mouse-2] #'my/files-panel-click
      (kbd "RET") #'my/files-panel-open))

  ;;;; Claude or a terminal, on the right

  (defun my/claude-panel-toggle ()
    "Show or hide this project's Claude, starting one when there is none."
    (interactive)
    (require 'claude-code-ide)
    (condition-case nil
        (claude-code-ide-toggle)
      ;; The one refusal of `claude-code-ide-toggle': no session to show.
      (user-error (claude-code-ide))))

  (defun my/claude-panel-shown-p ()
    "Non-nil while a Claude window is shown on this frame.
A Claude buffer is the one with a session of its own."
    (and (boundp 'claude-code-ide--session)
         (seq-find (lambda (window)
                     (buffer-local-value 'claude-code-ide--session
                                         (window-buffer window)))
                   (window-list nil 'nomini))))

  (defun my/terminal-panel-buffer ()
    "This project's ghostel, or the one outside any project.
Both commands show the terminal where they are called, so they are
called in a `save-window-excursion' and the panel shows what they return."
    (save-window-excursion
      (if (project-current) (ghostel-project) (ghostel))))

  (defun my/jamb-right-panel ()
    "The panel `my/jamb-right' names, as an entry of `jamb-panels'."
    (let ((closed (my/jamb-label "\uEC00" 'right))
          (open (my/jamb-label "\uEBF4" 'right)))
      (pcase my/jamb-right
        ('claude
         (list :name 'claude :side 'right :label closed :label-shown open
               :help "Claude"
               :toggle #'my/claude-panel-toggle
               :shown-p #'my/claude-panel-shown-p))
        ('terminal
         (list :name 'terminal :side 'right :label closed :label-shown open
               :help "Terminal" :width 81 :buffer #'my/terminal-panel-buffer)))))

  ;;;; The panels

  ;; The buttons are codicons from the Nerd Font the tab bar is drawn in
  ;; (PlemolJP NF): layout-sidebar-left-off while the panel is closed and
  ;; layout-sidebar-left while it is open, and the same for the right.
  ;; Each has its space, as Nerd Font icons are drawn wider than they
  ;; advance.  The icon says whether the panel is open, so the button
  ;; keeps the bar's own background either way.
  (setq jamb-panels
        (delq nil (list (list :name 'files :side 'left
                              :label (my/jamb-label "\uEC02")
                              :label-shown (my/jamb-label "\uEBF3")
                              :help "Files" :peek t
                              :buffer #'my/files-panel-buffer)
                        (my/jamb-right-panel))))
  (set-face-attribute 'jamb-button-shown nil :inherit 'jamb-button)

  ;; The frame makes room for a panel kept out, and for none looked into:
  ;; one is gone again in a moment.  A panel kept out after being looked
  ;; into changes no window, so it is told of that as well.
  (add-hook 'my/frame-docking-ignore-functions #'jamb-peeking-p)
  (add-hook 'jamb-change-hook #'my/frame-adjust-for-docking)

  (jamb-mode 1))

(provide 'my-ui-panels)
;;; my-ui-panels.el ends here
