;;; buffer-ribbon-test.el --- Tests buffer-ribbon with ERT  -*- lexical-binding:t -*-

;;; Commentary:

;; ERT tests for buffer-ribbon.el

;;; Code:

(require 'buffer-ribbon)
(require 'ert)

(ert-deftest buffer-ribbon/test-make-buffer-ribbon ()
  (should-not (equal nil
                     (buffer-ribbon/make-buffer-ribbon))))

(ert-deftest buffer-ribbon/test-e2e-from-existing-scroll-right-scroll-left ()
  "Test that the patch-grid can scroll right then scroll left correctly."
  ;; ASSEMBLE
  ;;; make a frame
  (buffer-ribbon/run-with-test-frame
    (lambda (_test-frame)
      ;;; split into 3x2
      (buffer-ribbon/split-into-3-2)
      ;;; set each of them to distinct buffers
      (dotimes (i 6)
        (set-window-buffer nil (get-buffer-create (int-to-string (+ 1 i))))
        (other-window +1))
      ;;; now init from existing grid
      (buffer-ribbon/init-patch-grid-using-current-windows)
      (let ((old-patch-grid-buffers (buffer-ribbon/patch-grid-buffers)))
        ;; ACT
        ;;; shift to the right
        (buffer-ribbon/scroll-buffer-ribbon-right)
        ;;; set the two 'new' grid buffers
        ;;; (since we shifted 'right' & started in (0,0),
        ;;;  need to replace (0,0) and (0,1)):
        (set-window-buffer nil (get-buffer-create "7"))
        (other-window +1)
        (set-window-buffer nil (get-buffer-create "8"))
        (other-window -1)
        ;;; shift back to the left
        (buffer-ribbon/scroll-buffer-ribbon-left)
        ;; ASSERT
        ;;; check that the buffers are the same as we set them
        (let ((actual-patch-grid-buffers (buffer-ribbon/patch-grid-buffers)))
          (should (equal old-patch-grid-buffers
                         actual-patch-grid-buffers)))))))

(ert-deftest buffer-ribbon/test-e2e-from-existing-scroll-left-scroll-right ()
  "Test that the patch-grid can scroll right then scroll left correctly."
  ;; ASSEMBLE
  ;;; make a frame
  (buffer-ribbon/run-with-test-frame
    (lambda (_test-frame)
      ;;; split into 3x2
      (buffer-ribbon/split-into-3-2)
      ;;; set each of them to distinct buffers
      (dotimes (i 6)
        (set-window-buffer nil (get-buffer-create (int-to-string (+ 1 i))))
        (other-window +1))
      ;;; now init from existing grid
      (buffer-ribbon/init-patch-grid-using-current-windows)
      (let ((old-patch-grid-buffers (buffer-ribbon/patch-grid-buffers)))
        ;; ACT
        ;;; shift to the left
        (buffer-ribbon/scroll-buffer-ribbon-left)
        ;;; set the two 'new' grid buffers
        ;;; (since we shifted 'left' & started in (0,0),
        ;;;  need to replace (2,0) and (2,1)):
        (other-window +4)
        (set-window-buffer nil (get-buffer-create "7"))
        (other-window +1)
        (set-window-buffer nil (get-buffer-create "8"))
        (other-window -5)
        ;;; shift back to the right
        (buffer-ribbon/scroll-buffer-ribbon-right)
        ;; ASSERT
        ;;; check that the buffers are the same as we set them
        (let ((actual-patch-grid-buffers (buffer-ribbon/patch-grid-buffers)))
          (should (equal old-patch-grid-buffers
                         actual-patch-grid-buffers)))))))

;;; zoom in
(ert-deftest buffer-ribbon/test-e2e-from-existing-zoom-in ()
  "Test that the patch-grid can zoom in correctly."
  ;; ASSEMBLE
  ;;; make a frame
  (buffer-ribbon/run-with-test-frame
    (lambda (_test-frame)
      ;;; split into 3x2
      (buffer-ribbon/split-into-3-2)
      ;;; set each of them to distinct buffers
      (dotimes (i 6)
        (set-window-buffer nil (get-buffer-create (int-to-string (+ 1 i))))
        (other-window +1))
      ;;; now init from existing grid
      (buffer-ribbon/init-patch-grid-using-current-windows)
      (let ((old-patch-grid-buffers (buffer-ribbon/patch-grid-buffers)))
        ;; ACT
        ;;; zoom in
        (buffer-ribbon/zoom-selected-window)
        ;; ASSERT
        ;;; check that the buffers are the same as we set them
        (let ((window-live-ps (buffer-ribbon/patch-grid-window-live-ps))
              (selected-buffer (window-buffer)))
          (should (equal '(t nil nil nil nil nil)
                         window-live-ps))
          (should (equal (car old-patch-grid-buffers)
                         selected-buffer)))))))

;;; zoom in, unzoom
(ert-deftest buffer-ribbon/test-e2e-from-existing-zoom-in-unzoom ()
  "Test that the patch-grid can zoom in and unzoom correctly."
  ;; ASSEMBLE
  ;;; make a frame
  (buffer-ribbon/run-with-test-frame
    (lambda (_test-frame)
      ;;; split into 3x2
      (buffer-ribbon/split-into-3-2)
      ;;; set each of them to distinct buffers
      (dotimes (i 6)
        (set-window-buffer nil (get-buffer-create (int-to-string (+ 1 i))))
        (other-window +1))
      ;;; now init from existing grid
      (buffer-ribbon/init-patch-grid-using-current-windows)
      (let ((old-patch-grid-buffers (buffer-ribbon/patch-grid-buffers)))
        ;; ACT
        ;;; zoom in
        (buffer-ribbon/zoom-selected-window)
        (buffer-ribbon/unzoom)
        ;; ASSERT
        ;;; check that the buffers are the same as we set them
        (let ((window-live-ps (buffer-ribbon/patch-grid-window-live-ps))
              (actual-patch-grid-buffers (buffer-ribbon/patch-grid-buffers)))
          (should (equal '(t t t t t t)
                         window-live-ps))
          (should (equal old-patch-grid-buffers
                         actual-patch-grid-buffers)))))))

(ert-deftest buffer-ribbon/test-e2e-from-existing-zoom-in-zoom-in-unzoom ()
  "Test that the patch-grid can zoom in (twice) and unzoom correctly."
  ;; ASSEMBLE
  ;;; make a frame
  (buffer-ribbon/run-with-test-frame
    (lambda (_test-frame)
      ;;; split into 3x2
      (buffer-ribbon/split-into-3-2)
      ;;; set each of them to distinct buffers
      (dotimes (i 6)
        (set-window-buffer nil (get-buffer-create (int-to-string (+ 1 i))))
        (other-window +1))
      ;;; now init from existing grid
      (buffer-ribbon/init-patch-grid-using-current-windows)
      (let ((old-patch-grid-buffers (buffer-ribbon/patch-grid-buffers)))
        ;; ACT
        ;;; zoom in
        (buffer-ribbon/zoom-selected-window)
        (buffer-ribbon/zoom-selected-window)
        (buffer-ribbon/unzoom)
        ;; ASSERT
        ;;; check that the buffers are the same as we set them
        (let ((window-live-ps (buffer-ribbon/patch-grid-window-live-ps))
              (actual-patch-grid-buffers (buffer-ribbon/patch-grid-buffers)))
          (should (equal '(t t t t t t)
                         window-live-ps))
          (should (equal old-patch-grid-buffers
                         actual-patch-grid-buffers)))))))

(ert-deftest buffer-ribbon/test-e2e-from-existing-zoom-in-scroll ()
  "Test that the patch-grid can zoom in, and that scrolling acts sensibly.

Current behaviour is that 'scrolling' a patch grid which is
zoomed in should have no effect."
  ;; ASSEMBLE
  ;;; make a frame
  (buffer-ribbon/run-with-test-frame
    (lambda (_test-frame)
      ;;; split into 3x2
      (buffer-ribbon/split-into-3-2)
      ;;; set each of them to distinct buffers
      (dotimes (i 6)
        (set-window-buffer nil (get-buffer-create (int-to-string (+ 1 i))))
        (other-window +1))
      ;;; now init from existing grid
      (buffer-ribbon/init-patch-grid-using-current-windows)
      (let ((old-buffer-ribbon-buffers (buffer-ribbon/buffer-ribbon-buffers)))
        ;; ACT
        (buffer-ribbon/zoom-selected-window)
        (buffer-ribbon/scroll-buffer-ribbon-left)
        ;; ASSERT
        ;;; check that the buffers are the same as we set them
        (let ((actual-buffer-ribbon-buffers
               (buffer-ribbon/buffer-ribbon-buffers)))
          (should (equal old-buffer-ribbon-buffers
                         actual-buffer-ribbon-buffers)))))))

(ert-deftest buffer-ribbon/test-set-patch-grid-windows ()
  "Test that the windows setter replaces only the windows."
  ;; ASSEMBLE: a patch-grid as a plain list, without touching live windows.
  (let* ((ribbon (buffer-ribbon/make-buffer-ribbon))
         (patch-grid (list 'patch-grid ribbon 0 (list 'w1 'w2))))
    ;; ACT
    (buffer-ribbon/set-patch-grid-windows patch-grid (list 'w3))
    ;; ASSERT
    (should (equal (list 'w3)
                   (buffer-ribbon/patch-grid-windows patch-grid)))
    (should (eq ribbon
                (buffer-ribbon/patch-grid-buffer-ribbon patch-grid)))
    (should (= 0 (buffer-ribbon/patch-grid-column patch-grid)))))

(ert-deftest buffer-ribbon/test-buffer-ribbon-buffers-uses-ribbon-argument ()
  "Test that an explicit RIBBON wins over the current grid's ribbon."
  ;; ASSEMBLE: two grids with distinct ribbons, as plain lists.
  (let* ((ribbon-a (buffer-ribbon/make-buffer-ribbon
                    (list (get-buffer-create "ribbon-a"))))
         (ribbon-b (buffer-ribbon/make-buffer-ribbon
                    (list (get-buffer-create "ribbon-b"))))
         (grid-a (list 'patch-grid ribbon-a 0 nil))
         (grid-b (list 'patch-grid ribbon-b 0 nil)))
    ;; ASSERT: each grid's ribbon yields its own buffers.
    (should (equal (list (get-buffer "ribbon-a"))
                   (buffer-ribbon/buffer-ribbon-buffers
                    (buffer-ribbon/patch-grid-buffer-ribbon grid-a))))
    (should (equal (list (get-buffer "ribbon-b"))
                   (buffer-ribbon/buffer-ribbon-buffers
                    (buffer-ribbon/patch-grid-buffer-ribbon grid-b))))))

(provide 'buffer-ribbon-tests)

;;; buffer-ribbon-test.el ends here
