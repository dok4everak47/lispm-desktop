;;; lispm-desktop-platinum-edge-test.el --- Tests for Wayland frame edge resize  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'lispm-desktop-platinum-frames)

(ert-deftest lispm-desktop-platinum-edge-resize-right-bottom ()
  "The default grow box keeps the top left corner fixed."
  (should (equal (lispm-desktop-platinum--edge-resize-rectangle
                  '(100 . 200) 600 400 '(30 . 50) '(-400 . -300)
                  '(right bottom))
                 '(100 200 630 450))))

(ert-deftest lispm-desktop-platinum-edge-resize-left-anchors-right ()
  "Dragging the left edge keeps the right edge at its place."
  (pcase-let ((`(,x ,y ,w ,h)
               (lispm-desktop-platinum--edge-resize-rectangle
                '(100 . 200) 600 400 '(-30 . 0) '(-400 . -300) '(left))))
    (should (= x 70))
    (should (= y 200))
    (should (= w 630))
    (should (= h 400))
    (should (= (+ x w) (+ 100 600)))))

(ert-deftest lispm-desktop-platinum-edge-resize-top-anchors-bottom ()
  "Dragging the top edge keeps the bottom edge at its place."
  (pcase-let ((`(,x ,y ,w ,h)
               (lispm-desktop-platinum--edge-resize-rectangle
                '(100 . 200) 600 400 '(0 . -50) '(-400 . -300) '(top))))
    (should (= x 100))
    (should (= y 150))
    (should (= w 600))
    (should (= h 450))
    (should (= (+ y h) (+ 200 400)))))

(ert-deftest lispm-desktop-platinum-edge-resize-top-left-corner ()
  "Dragging the top left corner keeps the bottom right corner fixed."
  (pcase-let ((`(,x ,y ,w ,h)
               (lispm-desktop-platinum--edge-resize-rectangle
                '(100 . 200) 600 400 '(-30 . -50) '(-400 . -300)
                '(top left))))
    (should (= x 70))
    (should (= y 150))
    (should (= w 630))
    (should (= h 450))
    (should (= (+ x w) (+ 100 600)))
    (should (= (+ y h) (+ 200 400)))))

(ert-deftest lispm-desktop-platinum-edge-resize-shrink-clamped ()
  "Shrinking stops at the window's least size and keeps the opposite edge."
  (pcase-let ((`(,x ,y ,w ,h)
               (lispm-desktop-platinum--edge-resize-rectangle
                '(100 . 200) 600 400 '(900 . 900) '(-400 . -300)
                '(left top))))
    (should (= w 200))
    (should (= h 100))
    (should (= (+ x w) 700))
    (should (= (+ y h) 600))))

(ert-deftest lispm-desktop-platinum-edge-keymaps ()
  "Every strip has its own keymap and pointer on non-macOS systems."
  (unless (lispm-desktop-macos-p)
    (dolist (edge '(left right top bottom))
      (let ((map (lispm-desktop-platinum--edge-keymap edge)))
        (should (keymapp map))
        (should (lookup-key map [down-mouse-1]))))))

(defun lispm-desktop-platinum-edge-test--posn (x y object-x)
  "Return a synthetic posn in window `win' at X, Y, over an image
`object-x' pixels into its left edge."
  (list 'win 3 (cons x y) 0 nil 0 '(0 . 1) '(image . 5)
        (cons object-x 0) '(200 . 10)))

(defun lispm-desktop-platinum-edge-test--event (posn)
  "Return a down-mouse-1 event carrying POSN."
  (list 'down-mouse-1 posn))

(defun lispm-desktop-platinum-edge-test--press (edge posn)
  "Return the edges `lispm-desktop-platinum--edge-press-edges' finds for
EDGE pressed at POSN, among fake frames 200 by 100 pixels."
  (cl-letf (((symbol-function 'frame-live-p) (lambda (frame) (memq frame '(win outer))))
            ((symbol-function 'frame-parameter)
             (lambda (frame name)
               (when (and (eq frame 'outer) (eq name 'lispm-desktop-platinum-frames))
                 'win)))
            ((symbol-function 'frame-parent) (lambda (&optional frame) (when (eq frame 'win) 'outer)))
            ((symbol-function 'frame-pixel-width) (lambda (&optional _) 200))
            ((symbol-function 'frame-pixel-height) (lambda (&optional _) 100))
            ((symbol-function 'posn-window) (lambda (posn) (and posn (nth 0 posn))))
            ((symbol-function 'window-frame) (lambda (&optional _) 'outer)))
    (lispm-desktop-platinum--edge-press-edges
     (lispm-desktop-platinum-edge-test--event posn) edge)))

(ert-deftest lispm-desktop-platinum-edge-press-uses-posn-corners ()
  "A press on a strip takes its place from the event's own coordinates:
near either end of a top or bottom strip the side edge joins the drag,
and near either end of a side strip the top or bottom edge does; the
middle of a strip drags that edge alone.  No absolute screen coordinate
is consulted."
  (let ((absolute-called nil))
    (cl-letf (((symbol-function 'mouse-absolute-pixel-position)
               (lambda () (setq absolute-called t) (cons 9999 9999))))
      ;; Top strip, near its left end: the image offset places the press
      ;; there, though the window's x is elsewhere.
      (let ((edges (lispm-desktop-platinum-edge-test--press
                    'top (lispm-desktop-platinum-edge-test--posn 50 0 5))))
        (should (memq 'top edges))
        (should (memq 'left edges))
        (should-not (memq 'right edges)))
      ;; Bottom strip, near its right end.
      (let ((edges (lispm-desktop-platinum-edge-test--press
                    'bottom (lispm-desktop-platinum-edge-test--posn 195 80 195))))
        (should (memq 'bottom edges))
        (should (memq 'right edges))
        (should-not (memq 'left edges)))
      ;; Middle of the top strip: that edge alone.
      (should (equal (lispm-desktop-platinum-edge-test--press
                      'top (lispm-desktop-platinum-edge-test--posn 100 0 100))
                     '(top)))
      ;; Left strip, near the top: posn's y in the window is used.
      (let ((edges (lispm-desktop-platinum-edge-test--press
                    'left (lispm-desktop-platinum-edge-test--posn 0 10 0))))
        (should (memq 'left edges))
        (should (memq 'top edges))
        (should-not (memq 'bottom edges)))
      ;; Right strip, near the bottom.
      (let ((edges (lispm-desktop-platinum-edge-test--press
                    'right (lispm-desktop-platinum-edge-test--posn 190 95 0))))
        (should (memq 'right edges))
        (should (memq 'bottom edges))
        (should-not (memq 'top edges)))
      ;; Middle of a side strip: that edge alone.
      (should (equal (lispm-desktop-platinum-edge-test--press
                      'left (lispm-desktop-platinum-edge-test--posn 0 50 0))
                     '(left)))
      ;; The edge is kept when the event names no window.
      (should (equal (lispm-desktop-platinum-edge-test--press
                      'top (list nil 3 nil 0))
                     '(top)))
      (should-not absolute-called))))

(ert-deftest lispm-desktop-platinum-edge-event-place-clamps ()
  "An event's place is clamped to the frame and falls back to its window
position when no image offset is known."
  (cl-letf (((symbol-function 'frame-pixel-width) (lambda (&optional _) 200))
            ((symbol-function 'frame-pixel-height) (lambda (&optional _) 100)))
    (should (= (lispm-desktop-platinum--edge-event-x
                (lispm-desktop-platinum-edge-test--event
                 (lispm-desktop-platinum-edge-test--posn 500 0 500))
                'outer)
               200))
    (should (= (lispm-desktop-platinum--edge-event-x
                (lispm-desktop-platinum-edge-test--event
                 (list 'win 3 '(150 . 0) 0))
                'outer)
               150))
    (should (= (lispm-desktop-platinum--edge-event-y
                (lispm-desktop-platinum-edge-test--event
                 (lispm-desktop-platinum-edge-test--posn 0 400 0))
                'outer)
               100))
    (should-not (lispm-desktop-platinum--edge-event-x
                 (lispm-desktop-platinum-edge-test--event (list 'win 3 nil 0))
                 'outer))))

(ert-deftest lispm-desktop-platinum-origin-adds-parent-positions ()
  "Outside macOS a child frame's position counts from its parent's inside:
the origin adds the positions of every frame up to the root."
  (cl-letf (((symbol-function 'framep) (lambda (&optional _) 'pgtk))
            ((symbol-function 'frame-position)
             (lambda (&optional frame)
               (pcase frame
                 ('root '(100 . 200))
                 ('child '(5 . 6))
                 ('grandchild '(2 . 3)))))
            ((symbol-function 'frame-parent)
             (lambda (&optional frame)
               (pcase frame
                 ('grandchild 'child)
                 ('child 'root)))))
    (should (equal (lispm-desktop-platinum-origin nil) '(0 . 0)))
    (should (equal (lispm-desktop-platinum-origin 'root) '(100 . 200)))
    (should (equal (lispm-desktop-platinum-origin 'child) '(105 . 206)))
    (should (equal (lispm-desktop-platinum-origin 'grandchild) '(107 . 209)))))

(ert-deftest lispm-desktop-platinum-origin-uses-native-edges-on-macos ()
  "On macOS `frame-edges' places a parent on the screen directly."
  (cl-letf (((symbol-function 'framep) (lambda (&optional _) 'ns))
            ((symbol-function 'frame-edges)
             (lambda (&optional _ type)
               (should (eq type 'native-edges))
               '(100 50 700 550))))
    (should (equal (lispm-desktop-platinum-origin 'parent) '(100 . 50)))))

(ert-deftest lispm-desktop-platinum-pointer-position-adds-frames-on-pgtk ()
  "On pgtk the pointer's frame-local position is carried out to the root
through each frame's position within its parent; with no frame, or
outside pgtk, the absolute position is the answer."
  (cl-letf (((symbol-function 'lispm-desktop-pgtk-p) (lambda (&optional _) t))
            ((symbol-function 'framep) (lambda (frame) (and (memq frame '(child root)) t)))
            ((symbol-function 'frame-live-p) (lambda (frame) (memq frame '(child root))))
            ((symbol-function 'frame-parent)
             (lambda (&optional frame) (when (eq frame 'child) 'root)))
            ((symbol-function 'frame-position)
             (lambda (&optional frame)
               (pcase frame
                 ('child '(5 . 6))
                 ('root '(100 . 200)))))
            ((symbol-function 'mouse-pixel-position) (lambda () '(child 10 . 20)))
            ((symbol-function 'mouse-absolute-pixel-position) (lambda () '(7 . 8))))
    (should (equal (lispm-desktop-platinum-pointer-position) '(115 . 226)))
    (cl-letf (((symbol-function 'mouse-pixel-position) (lambda () '(nil 0 . 0))))
      (should (equal (lispm-desktop-platinum-pointer-position) '(7 . 8))))
    (cl-letf (((symbol-function 'lispm-desktop-pgtk-p) (lambda (&optional _) nil)))
      (should (equal (lispm-desktop-platinum-pointer-position) '(7 . 8))))))

(ert-deftest lispm-desktop-platinum-frame-text-pointer-shapes ()
  "Each frame strip shows a resize pointer pointing across its edge: the
left and right strips a horizontal drag cursor, the top and bottom ones a
vertical drag cursor, both as the image's pointer and as the text's."
  (skip-unless (image-type-available-p 'svg))
  (let* ((palette (lispm-ui-derive-palette "#FFFFFF" "#000000" "#777777" "#6363CE"))
         (svg (lispm-desktop-platinum-draw-window-frame palette 101 81))
         (text (lispm-desktop-platinum--frame-text svg 101 81))
         (seen nil))
    (dotimes (i (length text))
      (let ((display (get-text-property i 'display text)))
        (when (and (consp display) (eq (car display) 'image))
          (push (cons (image-property display :pointer)
                      (get-text-property i 'pointer text))
                seen))))
    (should (equal (reverse seen)
                   '((nhdrag . nhdrag) (hdrag . hdrag)
                     (hdrag . hdrag) (nhdrag . nhdrag))))))

(provide 'lispm-desktop-platinum-edge-test)
;;; lispm-desktop-platinum-edge-test.el ends here
