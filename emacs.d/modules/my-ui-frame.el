;;; my-WI-frame.el --- Frame configuration and resizing utilities -*- lexical-binding: t; -*-
;;; Commentary:
;; This module defines frame appearance, title, and dynamic resizing behavior.

;;; Code:
(require 'cl-lib)

(defgroup my/frame nil
  "Custom frame configuration."
  :group 'appearance
  :prefix "my/frame-")

(defcustom my/frame-size-list
  '((81 . 24)
    (81 . 34)
    (163 . 34))
  "List of (WIDTH . HEIGHT) frame sizes to cycle through.
Each element is a cons cell (WIDTH . HEIGHT)."
  :type '(repeat (cons (integer :tag "Width")
                       (integer :tag "Height")))
  :group 'my/frame)

(defcustom my/frame-default-alist
  '((top . 100) (left . 400)
    (left-fringe . nil) (right-fringe . nil)
    (menu-bar-lines . nil) (tool-bar-lines . nil)
    (vertical-scroll-bars . nil)
    (alpha . (1.00 1.00))
    (ns-transparent-titlebar . t)
    (ns-appearance . dark))
  "Default frame parameters applied to new frames.
Used by `my/frame-apply-default-alist`."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'my/frame)

(defcustom my/frame-base-side 'center
  "Which side to base when adjusting frame position after resizing.
Used by `my/cycle-frame-size`."
  :type '(choice (const left) (const center) (const right))
  :group 'my/frame)

(defvar my/frame-current-size-index 0
  "Current index in `my/frame-size-list`.")

(defun my/frame-apply-default-alist ()
  "Apply `my/frame-default-alist` to `default-frame-alist`."
  (let ((size (car my/frame-size-list)))
    (setq default-frame-alist
          (append (list (cons 'width (car size))
                        (cons 'height (cdr size)))
                  my/frame-default-alist))))

(defun my/frame-set-title ()
  "Set the frame title and disable menu and tool bars."
  (setq frame-title-format "Emacs %f")
  (menu-bar-mode -1)
  (tool-bar-mode -1))

(defun my/cycle-frame-size (&optional index)
  "Cycle to the next frame size, or jump to INDEX if given.
INDEX is 1-based (1 = first entry in `my/frame-size-list`)."
  (interactive
   (list (when current-prefix-arg
           (prefix-numeric-value current-prefix-arg))))
  (let* ((next-size
          (cond
           (index
            (setq my/frame-current-size-index (1- index))
            (nth my/frame-current-size-index my/frame-size-list))
           (t
            (setq my/frame-current-size-index
                  (mod (1+ my/frame-current-size-index)
                       (length my/frame-size-list)))
            (nth my/frame-current-size-index my/frame-size-list))))
         (new-pos (my/frame-new-position next-size)))
    (my/frame-apply-size-and-position next-size new-pos)))

(defun my/frame--chrome-width ()
  "Pixels of this frame that are not text: borders, fringes, scroll bars."
  (- (frame-pixel-width) (frame-text-width)))

(defun my/frame--on-screen (x width)
  "Return X moved as little as needed to keep a frame WIDTH pixels wide on screen.

`set-frame-position\=' reads a negative coordinate as a distance from the
*right* edge of the display, not as a position left of the origin.  So a
frame asked to move further left than the origin does not edge left: it
appears at the other side of the screen.  Nothing here ever means that,
and whether a position goes negative depends on the width of a character
-- which is why the same arithmetic is quiet on one machine and throws
the frame across the screen on another.

Measured against the monitor this frame is on rather than against zero,
because a display to the left of the primary one has a negative origin
of its own and a frame there is where it belongs."
  (let* ((area (frame-monitor-workarea))
         (left (nth 0 area))
         (right (+ left (nth 2 area))))
    (max left (min x (- right width)))))

(defun my/frame-new-position (next-size)
  "Where a frame of NEXT-SIZE goes, keeping `my/frame-base-side\=' still.
On the monitor, whatever the arithmetic comes to -- see
`my/frame--on-screen\='."
  (let* ((prev-width (frame-width))
         (next-width (car next-size))
         (prev-pos (frame-position))
         (delta-x (* (frame-char-width)
                     (pcase my/frame-base-side
                       ('left 0)
                       ('center (/ (- prev-width next-width) 2))
                       ('right (- prev-width next-width))
                       (_ 0)))))
    (cons (my/frame--on-screen
           (+ (car prev-pos) delta-x)
           (+ (* next-width (frame-char-width)) (my/frame--chrome-width)))
          (cdr prev-pos))))

(defun my/frame-apply-size-and-position (size pos)
  "Apply SIZE and POS to the current frame."
  (set-frame-size (selected-frame) (car size) (cdr size))
  (set-frame-position (selected-frame) (car pos) (cdr pos)))

;; A window docked to the left or right takes its width out of the text, and
;; on a frame that is one column of text wide there is not enough to take.
;; So the frame grows while one is there, and goes back to the shape it
;; left when the last one goes.  The two sides grow it differently, because
;; what is docked on each is different.
;;
;; On the right is a second column of work -- a terminal, Claude -- and it
;; takes a shape rather than its own width: the widest shape in
;; `my/frame-size-list' the monitor has room for.  Growing by the width of
;; whatever appeared puts the frame anywhere at all -- past the edge of the
;; screen, for a terminal that asks for a hundred columns beside an
;; eighty-column frame.  The list is the set of sizes this frame is meant to
;; have, and one of them is the two-column shape, which is what a docked
;; window wants.  A frame already at that shape, or wider, stays as it is,
;; and its windows divide what is there.
;;
;; On the left is a panel of a fixed, narrow width -- the files panel of
;; my-ui-tabs.el -- and it is added on, its own width more, to the left, so
;; the columns of text stay as wide as they were and where they were on the
;; screen.  Only as far as the monitor has room: past that, the panel takes
;; its width out of the text after all.
;;
;; A maximized frame has nowhere to grow, and its windows divide what is
;; there.

(defconst my/frame--restore-parameter 'my/frame-shape-before-docking
  "Frame parameter holding the geometry to return to, or nil for none.

Both halves of it: `((WIDTH . HEIGHT) LEFT . TOP)\='.  Where the frame was
has to be remembered rather than worked out again on the way back,
because `set-frame-position\=' asks the window manager and does not wait
for it.  Read the position a moment later -- which is what the return
trip would do -- and the answer may still be where the frame was before
it moved, so the return moves it by the width of the sidebar all over
again, in the same direction.  Twice around and the frame is off the
side of the screen.

Every shape taken while something is docked is worked out from this one,
not from the frame as it is, for the same reason.")

(defconst my/frame--applied-parameter 'my/frame-shape-for-docking
  "Frame parameter holding the geometry last taken for docked windows.
The window configuration changes far more often than what is docked
does, and the frame is only asked to move when the answer is new.")

(defvar my/frame--in-adjust nil
  "Reentrancy guard: resizing a frame changes its window configuration.")

(defun my/frame--text-columns-available ()
  "Columns of text this frame's monitor has room for, its borders counted out."
  (/ (- (nth 2 (frame-monitor-workarea)) (my/frame--chrome-width))
     (frame-char-width)))

(defun my/frame--widest-size ()
  "The widest shape in `my/frame-size-list' that fits the monitor, or nil."
  (let ((room (my/frame--text-columns-available)))
    (car (last (seq-filter (lambda (size) (<= (car size) room))
                           my/frame-size-list)))))

(defvar my/frame-docking-ignore-functions nil
  "Functions of a window docked at a side, saying whether to leave it out.
One returning non-nil keeps the frame from changing shape for that window:
for one that is gone again in a moment, which would have the frame change
shape twice for a glance.")

(defun my/frame--docked-windows (side)
  "The windows docked on SIDE, `left' or `right', of this frame.

The foot of the frame is not asked about: the row sill draws there and the
menus transient opens take height, and the width of the text is what this
is about."
  (seq-filter (lambda (window)
                (and (eq (window-parameter window 'window-side) side)
                     (not (run-hook-with-args-until-success
                           'my/frame-docking-ignore-functions window))))
              (window-list nil 'nomini)))

(defun my/frame--docked-width (window)
  "The columns WINDOW, docked on the left, takes: what it had when first seen.
Remembered, because opening something on the other side takes width from
every window it can, a panel on the left as well as the text -- read
then, the panel would ask the frame for less than it needs, and be given
more than it had when the frame grows back."
  (or (window-parameter window 'my/frame-docked-width)
      (set-window-parameter window 'my/frame-docked-width
                            (window-total-width window))))

(defun my/frame--forget-docking (&rest _)
  "Let go of the shape to return to.
A size chosen by hand is the choice that wins, and going back to what was
there before a sidebar opened would undo it."
  (set-frame-parameter nil my/frame--restore-parameter nil)
  (set-frame-parameter nil my/frame--applied-parameter nil))

(defun my/frame--docked-shape (base)
  "The geometry for what is docked now, worked out from BASE, or nil for BASE.
BASE and the result are `((WIDTH . HEIGHT) LEFT . TOP)\='."
  (pcase-let* ((`((,width . ,height) ,x . ,y) base)
               (left (apply #'+ (mapcar #'my/frame--docked-width
                                        (my/frame--docked-windows 'left))))
               (wide (and (my/frame--docked-windows 'right)
                          (my/frame--widest-size)))
               (shape (if (and wide (> (car wide) width)) wide (cons width height)))
               (room (my/frame--text-columns-available))
               (grown (max (car shape) (min room (+ (car shape) left))))
               (char (frame-char-width))
               ;; Where the shape alone puts the frame, kept still on the side
               ;; `my/frame-base-side' names, as `my/frame-new-position' does.
               (shape-x (+ x (* char (pcase my/frame-base-side
                                       ('center (/ (- width (car shape)) 2))
                                       ('right (- width (car shape)))
                                       (_ 0)))))
               (grown-x (- shape-x (* char (- grown (car shape))))))
    (unless (and (= grown width) (= (cdr shape) height))
      (cons (cons grown (cdr shape))
            (cons (my/frame--on-screen
                   grown-x (+ (* grown char) (my/frame--chrome-width)))
                  y)))))

(defun my/frame--right-width (base)
  "Columns the windows docked on the right should have, from BASE, or nil.
What the two-column shape added to BASE's width, when it added any: so
the text keeps the width it had, whatever else is docked."
  (when-let* (((my/frame--docked-windows 'right))
              (wide (my/frame--widest-size))
              ((> (car wide) (car (car base)))))
    (- (car wide) (car (car base)))))

(defun my/frame--give-docked-their-widths (target right)
  "Give each docked window its width, once the frame has TARGET's width.
RIGHT is the columns for the right column, or nil to leave it.

A frame that grows hands what it gained to whichever windows will take
it, and a terminal docked on the right takes it as readily as the text:
open Claude beside the files panel and the text is left a sliver.  So
once the window manager has made the frame wide, each panel on the left
is put back to its width, the right column to its own, and the text has
the rest.  Before that, the frame is still the width it was, and there
is nothing to divide yet."
  (when (= (frame-width) (car (car target)))
    (let ((wanted (append
                   (mapcar (lambda (window)
                             (cons window (my/frame--docked-width window)))
                           (my/frame--docked-windows 'left))
                   (when-let* ((right)
                               (window (car (my/frame--docked-windows 'right))))
                     (list (cons window right))))))
      (pcase-dolist (`(,window . ,width) wanted)
        (let ((delta (- width (window-total-width window))))
          (unless (zerop delta)
            (ignore-errors (window-resize window delta t 'preserved))))))))

(defun my/frame-adjust-for-docking (&rest _)
  "Take the shape for what is docked beside the text, or give it back."
  (unless (or my/frame--in-adjust (frame-parameter nil 'fullscreen))
    (let* ((my/frame--in-adjust t)
           (saved (frame-parameter nil my/frame--restore-parameter))
           (base (or saved (cons (cons (frame-width) (frame-height))
                                 (frame-position))))
           (target (my/frame--docked-shape base)))
      (cond
       (target
        (unless (equal target (frame-parameter nil my/frame--applied-parameter))
          (unless saved
            (set-frame-parameter nil my/frame--restore-parameter base))
          (set-frame-parameter nil my/frame--applied-parameter target)
          (my/frame-apply-size-and-position (car target) (cdr target)))
        (my/frame--give-docked-their-widths target (my/frame--right-width base)))
       (saved
        (my/frame--forget-docking)
        (my/frame-apply-size-and-position (car saved) (cdr saved)))))))

(add-hook 'window-configuration-change-hook #'my/frame-adjust-for-docking)
;; The frame growing is reported as a change of size, not of configuration,
;; and only then is there width to give the right column.
(add-hook 'window-size-change-functions #'my/frame-adjust-for-docking)
(advice-add 'my/cycle-frame-size :before #'my/frame--forget-docking)

(defun my/frame-setup ()
  "Initialize frame configuration and title."
  (my/frame-apply-default-alist)
  (my/frame-set-title))

(my/frame-setup)

(my/define-key
 (:map evil-window-map
       :after evil
       :key
       "m" #'toggle-frame-maximized
       "RET" #'iconify-frame))

(provide 'my-ui-frame)
;;; my-ui-frame.el ends here
