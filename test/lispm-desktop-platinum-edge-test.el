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

(provide 'lispm-desktop-platinum-edge-test)
;;; lispm-desktop-platinum-edge-test.el ends here
