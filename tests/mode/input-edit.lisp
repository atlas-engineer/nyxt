;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests)

(define-test toggle-input-edit-mode ()
  (let ((buffer (make-instance 'modable-buffer)))
    (assert-true (enable-modes* 'nyxt/mode/input-edit:input-edit-mode buffer))
    (assert-true (disable-modes* 'nyxt/mode/input-edit:input-edit-mode buffer))))

(define-test input-edit-uses-cluffer-buffers ()
  "Editing primitives operate on cluffer buffers and cursors (#1321)."
  (nyxt/mode/input-edit:with-text-buffer (text-buffer cursor "foo bar" 5)
    (assert-true (typep text-buffer 'cluffer:line))
    (assert-true (typep cursor 'cluffer:cursor))
    (assert-string= "bar" (text-buffer::word-at-cursor cursor))
    (text-buffer::replace-word-at-cursor cursor "qux")
    (assert-string=
     "foo qux" (text-buffer::string-representation text-buffer))))
