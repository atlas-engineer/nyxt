;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests)

(define-test toggle-password-mode ()
  (let ((buffer (make-instance 'modable-buffer)))
    (assert-true (enable-modes* 'nyxt/mode/password:password-mode buffer))
    (assert-true (disable-modes* 'nyxt/mode/password:password-mode buffer))))

(define-test password-interface-otp-is-optional ()
  (assert-false (password:clip-otp (make-instance 'password:password-interface)
                                  :password-name "example")))
