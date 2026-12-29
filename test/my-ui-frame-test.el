;;; my-ui-frame-test.el --- Tests for the docking sidecar  -*- lexical-binding: t; -*-

;;; Commentary:

;; `my/frame-adjust-for-docking' widens the frame while a sidebar is open
;; and puts it back afterwards: to the two-column shape for a window docked
;; on the right, and by its own width, to the left, for a panel docked on
;; the left.  What these test is the putting back, which
;; is where it went wrong: the frame drifted sideways a little further every
;; time a sidebar opened and closed.
;;
;; `set-frame-position' hands the move to the window manager and returns;
;; the frame is where it was until the manager gets to it.  So a return trip
;; that works out where to go from `frame-position' can read the position
;; from before the outward move and apply the same offset twice.  The stub
;; below is that machine: a size that takes effect immediately, a position
;; that has not caught up.

;;; Code:

(require 'ert)
(require 'my-test)
(require 'cl-lib)

(defvar my-ui-frame-test--loaded
  (my-test-load (my-test-module "my-ui-frame") "my/frame")
  "How many definitions were taken out of the module.")

(ert-deftest my-ui-frame-test-definitions-are-there ()
  "The names these tests are about still exist under those names."
  (should (> my-ui-frame-test--loaded 0))
  (dolist (fn '(my/frame-adjust-for-docking
                my/frame-new-position
                my/frame--forget-docking))
    (should (fboundp fn)))
  (should (boundp 'my/frame--restore-parameter)))

(defmacro my-ui-frame-test--with-frame (&rest body)
  "Run BODY against a frame whose moves the window manager has not made yet.

`applied' collects the (SIZE POSITION) pairs asked for, newest last.
`docked' says whether a window is docked on the right, and `left' how
many thirty-column panels are docked on the left.
Resizing takes effect on `width'/`height' because Emacs knows its own
text dimensions; the position does not, which is the case being tested."
  (declare (indent 0))
  `(let ((applied nil)
         (width 81) (height 24)
         (position '(400 . 100))
         (monitor '(0 0 1920 1080))
         (chrome 20)
         (docked nil)
         (left 0)
         (my/frame-base-side 'center))
     (cl-letf (((symbol-function 'my/frame--docked-windows)
                (lambda (side)
                  (if (eq side 'right)
                      (and docked '(right))
                    (make-list left 'left))))
               ((symbol-function 'window-total-width) (lambda (&rest _) 30))
               ((symbol-function 'my/frame--docked-width) (lambda (&rest _) 30))
               ((symbol-function 'my/frame--widest-size) (lambda () '(163 . 34)))
               ((symbol-function 'frame-width) (lambda (&rest _) width))
               ((symbol-function 'frame-height) (lambda (&rest _) height))
               ((symbol-function 'frame-position) (lambda (&rest _) position))
               ((symbol-function 'frame-char-width) (lambda (&rest _) 10))
               ((symbol-function 'frame-monitor-workarea) (lambda (&rest _) monitor))
               ((symbol-function 'frame-text-width) (lambda (&rest _) (* width 10)))
               ((symbol-function 'frame-pixel-width)
                (lambda (&rest _) (+ (* width 10) chrome)))
               ((symbol-function 'my/frame-apply-size-and-position)
                (lambda (size pos)
                  (push (list size pos) applied)
                  (setq width (car size) height (cdr size)))))
       (my/frame--forget-docking)
       (ignore docked left position monitor chrome)
       ,@body)))

(ert-deftest my-ui-frame-test-widens-when-a-sidebar-opens ()
  "A sidebar takes the frame to the widest shape there is."
  (my-ui-frame-test--with-frame
    (setq docked t)
    (my/frame-adjust-for-docking)
    (should (equal (car (car applied)) '(163 . 34)))))

(ert-deftest my-ui-frame-test-never-asks-for-a-negative-position ()
  "Widening near the left edge does not throw the frame across the screen.

`set-frame-position\=' reads a negative coordinate as a distance from the
right edge of the display, so the arithmetic going one pixel below the
origin does not nudge the frame left -- it teleports it.  From 400, with
a ten-pixel character, centring a frame eighty-two columns wider asks
for -10."
  (my-ui-frame-test--with-frame
    (setq docked t)
    (my/frame-adjust-for-docking)
    (should (equal (car applied) '((163 . 34) (0 . 100))))))

(ert-deftest my-ui-frame-test-keeps-the-frame-on-its-own-monitor ()
  "And the clamp is the monitor's edge, not zero.

A display to the left of the primary one has a negative origin, and a
frame on it is where it belongs; clamping such a frame to zero would be
the same bug pointed the other way."
  (my-ui-frame-test--with-frame
    (setq monitor '(-1920 0 1920 1080)
          position '(-1520 . 100)
          docked t)
    (my/frame-adjust-for-docking)
    (should (equal (car applied) '((163 . 34) (-1920 . 100))))))

(ert-deftest my-ui-frame-test-keeps-the-right-edge-on-screen-too ()
  "A frame near the right edge is brought back rather than hung off it."
  (my-ui-frame-test--with-frame
    (setq position '(1800 . 100) docked t)
    (my/frame-adjust-for-docking)
    ;; 1920 of monitor, less 163 columns of ten pixels and 20 of chrome.
    (should (equal (car applied) '((163 . 34) (270 . 100))))))

(ert-deftest my-ui-frame-test-leaves-a-position-that-fits-alone ()
  "Where the arithmetic lands on screen, it is used as it is.
From 600, centring the wider shape asks for 190, which is on the
monitor and to the left of the 270 the right edge allows."
  (my-ui-frame-test--with-frame
    (setq position '(600 . 100) docked t)
    (my/frame-adjust-for-docking)
    (should (equal (car applied) '((163 . 34) (190 . 100))))))

(ert-deftest my-ui-frame-test-returns-to-where-it-was ()
  "And closing it puts the frame back, at the size and the place it had.

The position is the half that used to be wrong: worked out from
`frame-position' on the way back, it came to 400 + (163-81)/2 columns =
810, because the outward move had not happened yet as far as the window
manager was concerned."
  (my-ui-frame-test--with-frame
    (setq docked t)
    (my/frame-adjust-for-docking)
    (setq docked nil)
    (my/frame-adjust-for-docking)
    (should (equal (car applied) '((81 . 24) (400 . 100))))))

(ert-deftest my-ui-frame-test-does-not-drift-over-several-sidebars ()
  "Which has to hold however many times a sidebar comes and goes."
  (my-ui-frame-test--with-frame
    (dotimes (_ 3)
      (setq docked t)
      (my/frame-adjust-for-docking)
      (setq docked nil)
      (my/frame-adjust-for-docking))
    (should (= (length applied) 6))
    (dolist (call applied)
      (when (equal (car call) '(81 . 24))
        (should (equal (cadr call) '(400 . 100)))))))

(ert-deftest my-ui-frame-test-leaves-a-frame-that-is-wide-enough-alone ()
  "Nothing to widen to, nothing to put back."
  (my-ui-frame-test--with-frame
    (setq width 163 height 34 docked t)
    (my/frame-adjust-for-docking)
    (should-not applied)
    (setq docked nil)
    (my/frame-adjust-for-docking)
    (should-not applied)))

(ert-deftest my-ui-frame-test-a-size-chosen-by-hand-wins ()
  "Cycling the size while a sidebar is open forgets the way back.
Otherwise closing the sidebar would undo the size that was just asked for."
  (my-ui-frame-test--with-frame
    (setq docked t)
    (my/frame-adjust-for-docking)
    (should (frame-parameter nil my/frame--restore-parameter))
    (my/frame--forget-docking)
    (setq applied nil docked nil)
    (my/frame-adjust-for-docking)
    (should-not applied)))

(ert-deftest my-ui-frame-test-a-left-panel-adds-its-width-to-the-left ()
  "A panel on the left grows the frame by its width, and the text stays put.
Thirty columns of ten pixels more, and the frame's left edge three
hundred pixels further left, so the text is where it was."
  (my-ui-frame-test--with-frame
    (setq left 1)
    (my/frame-adjust-for-docking)
    (should (equal (car applied) '((111 . 24) (100 . 100))))
    (setq left 0)
    (my/frame-adjust-for-docking)
    (should (equal (car applied) '((81 . 24) (400 . 100))))))

(ert-deftest my-ui-frame-test-both-sides-take-the-shape-and-the-panel ()
  "With both, the two-column shape and the panel's width beside it."
  (my-ui-frame-test--with-frame
    (setq monitor '(0 0 2560 1440) position '(1000 . 100) docked t left 1)
    (my/frame-adjust-for-docking)
    ;; Centring 163 columns on 81 moves the left edge to 590; the panel
    ;; moves it 300 further.
    (should (equal (car applied) '((193 . 34) (290 . 100))))
    ;; The panel goes, the right window stays: the shape alone.
    (setq left 0)
    (my/frame-adjust-for-docking)
    (should (equal (car applied) '((163 . 34) (590 . 100))))
    (setq docked nil)
    (my/frame-adjust-for-docking)
    (should (equal (car applied) '((81 . 24) (1000 . 100))))))

(ert-deftest my-ui-frame-test-a-left-panel-stops-at-the-monitor ()
  "Past the monitor's width the panel takes from the text instead."
  (my-ui-frame-test--with-frame
    (setq position '(1000 . 100) docked t left 1)
    (my/frame-adjust-for-docking)
    ;; 1920 of monitor less 20 of chrome holds 190 columns, not 193.
    (should (equal (car (car applied)) '(190 . 34)))))

(ert-deftest my-ui-frame-test-asks-once-for-the-same-shape ()
  "The window configuration changes again and again; the frame moves once."
  (my-ui-frame-test--with-frame
    (setq left 1)
    (my/frame-adjust-for-docking)
    (my/frame-adjust-for-docking)
    (my/frame-adjust-for-docking)
    (should (= (length applied) 1))))

(ert-deftest my-ui-frame-test-gives-the-right-column-its-width ()
  "Once the frame is wide, the right column is put back to what it added.
The thirty columns the stub reports for every window are what the frame's
growth left it; the two-column shape added 82 to 81, so it is given 52."
  (my-ui-frame-test--with-frame
    (let ((resized nil))
      (cl-letf (((symbol-function 'window-resize)
                 (lambda (_window delta &rest _) (push delta resized))))
        (setq docked t)
        (my/frame-adjust-for-docking)
        (should (equal resized '(52)))))))

(provide 'my-ui-frame-test)
;;; my-ui-frame-test.el ends here
