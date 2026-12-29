;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests)

(define-test toggle-minimap-panel-command ()
  (assert-true (fboundp 'nyxt/mode/minimap:toggle-minimap-panel))
  (assert-true (subtypep 'nyxt/mode/minimap:minimap-panel 'panel-buffer)))

(define-test minimap-viewport-fractions ()
  (assert-equal (list 0 1/2 0 1 200 100 100 100)
                (nyxt/mode/minimap::minimap-viewport '(0 200 100 0 100 100))))

(define-class minimap-test-buffer (web-buffer)
  ((captures 0)
   (cancels 0)))

(defmethod ffi-buffer-cancel-document-snapshot ((buffer minimap-test-buffer))
  (incf (cancels buffer)))

(defmethod ffi-buffer-capture-snapshot ((buffer minimap-test-buffer) &key &allow-other-keys)
  (incf (captures buffer))
  (setf (nyxt::status buffer) :loading
        (nyxt::status buffer) :finished)
  #(1 2 3))

(define-test minimap-discards-superseded-paints ()
  (let* ((*browser* (make-instance 'browser))
         (page (make-instance 'minimap-test-buffer))
         (window (make-instance 'window))
         (panel (make-instance 'nyxt/mode/minimap:minimap-panel :window window
                                                               :mapped-page page)))
    (nyxt::buffer-set (id page) page)
    (nyxt::buffer-set (id panel) panel)
    (setf (gethash (id window) (nyxt::windows *browser*)) window
          (panel-buffers window) (list panel)
          (nyxt::status page) :finished
          (document-snapshot page) #(4 5 6))
    (let ((generation (nyxt/mode/minimap::generation panel)))
      (assert-false (update-document-snapshot page))
      (assert-false (document-snapshot page))
      (assert-true (> (nyxt/mode/minimap::generation panel) generation))
      (nyxt/mode/minimap::minimap-repaint-loop panel generation)
      (assert-eql 1 (captures page)))))

(define-test minimap-cancels-superseded-paints ()
  (let* ((*browser* (make-instance 'browser))
         (page (make-instance 'minimap-test-buffer))
         (window (make-instance 'window))
         (panel (make-instance 'nyxt/mode/minimap:minimap-panel :window window
                                                               :mapped-page page)))
    (nyxt::buffer-set (id page) page)
    (nyxt::buffer-set (id panel) panel)
    (setf (gethash (id window) (nyxt::windows *browser*)) window
          (panel-buffers window) (list panel))
    (nyxt/mode/minimap::minimap-invalidate panel)
    (assert-eql 0 (cancels page))
    (setf (nyxt/mode/minimap::painting-p panel) t)
    (nyxt/mode/minimap::minimap-invalidate panel)
    (assert-eql 1 (cancels page))
    (setf (nyxt/mode/minimap::painting-p panel) t)
    (nyxt/mode/minimap::minimap-detach-page panel)
    (assert-eql 2 (cancels page))))
