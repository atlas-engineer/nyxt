;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests)

(define-test toggle-hotkeys-panel-command ()
  (assert-true (fboundp 'nyxt/mode/hotkeys:toggle-hotkeys-panel))
  (assert-true (subtypep 'nyxt/mode/hotkeys:hotkeys-panel 'panel-buffer)))

(define-test hotkeys-panel-lists-quickstart-then-the-rest ()
  (let* ((*browser* (make-instance 'browser))
         (page (make-instance 'web-buffer))
         (panel (make-instance 'panel-buffer :title "Hotkeys"))
         (window (make-instance 'window :buffer page)))
    (setf (window panel) window)
    (enable-modes* 'base-mode page)
    (let ((html (nyxt/mode/hotkeys::hotkeys-html panel))
          (page-html (nyxt/mode/hotkeys::hotkeys-html page)))
      (assert-true (search "Quickstart" html))
      (assert-true (search "set-url" html))
      (assert-true (search "execute-command" html))
      (assert-true (search "reload-current-buffer" html))
      (assert-true (search "table" html))
      (assert-true (search "toggle-hotkeys-panel" html))
      (assert-true (search "href=#" html))
      (assert-true (search "open-hotkey" html))
      (assert-true (search "describe-function" page-html))
      (assert-false (search "open-hotkey" page-html)))))
