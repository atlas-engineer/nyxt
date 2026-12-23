;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests)

(define-test toggle-minimap-panel-command ()
  (assert-true (fboundp 'nyxt/mode/minimap:toggle-minimap-panel))
  (assert-true (subtypep 'nyxt/mode/minimap:minimap-panel 'panel-buffer)))

(define-test minimap-viewport-fractions ()
  (assert-equal (list 0 1/2 0 1 200 100 100 100)
                (nyxt/mode/minimap::minimap-viewport '(0 200 100 0 100 100))))
