;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests)

(define-test terminal-mode-toggles-keys ()
  ;; libghostty-vt is an optional runtime dependency: skip (don't fail)
  ;; when it is absent, otherwise this test is red on every machine
  ;; that hasn't built it.
  (if (ignore-errors (cl-libghostty:load-library) t)
      (let ((buffer (make-instance 'input-and-modable-buffer)))
        (unwind-protect
             (progn
               (enable-modes* 'nyxt/mode/terminal:terminal-mode buffer)
               (assert-true
                (nyxt/mode/terminal::pty
                 (find-mode buffer 'nyxt/mode/terminal:terminal-mode)))
               (assert-true (forward-input-events-p buffer))
               (nyxt/mode/terminal:toggle-terminal-keys buffer)
               (assert-false (forward-input-events-p buffer))
               (assert-false
                (nyxt/mode/terminal:keys-to-terminal-p
                 (find-mode buffer 'nyxt/mode/terminal:terminal-mode)))
               (nyxt/mode/terminal:toggle-terminal-keys buffer)
               (assert-true (forward-input-events-p buffer)))
          (disable-modes* 'nyxt/mode/terminal:terminal-mode buffer)))
      (log:info "Skipping ~a: libghostty-vt is not available."
                'terminal-mode-toggles-keys)))

(define-test terminal-title-uses-the-program-title ()
  (assert-string= "emacs" (nyxt/mode/terminal::terminal-title "emacs"))
  (assert-string= "user@host:~/src" (nyxt/mode/terminal::terminal-title " user@host:~/src "))
  (assert-string= "*Terminal*" (nyxt/mode/terminal::terminal-title "  "))
  (assert-string= "*Terminal*" (nyxt/mode/terminal::terminal-title nil)))

(define-test terminal-open-bindings ()
  (let* ((buffer (make-instance 'input-and-modable-buffer))
         (base (make-instance 'base-mode :buffer buffer)))
    (flet ((binding (keyscheme keyspec)
             (setf (keyscheme buffer) keyscheme)
             (keymaps:lookup-key keyspec (keymap base))))
      (assert-eq 'nyxt/mode/terminal:terminal
                 (binding keyscheme:emacs "C-x t"))
      (assert-eq 'nyxt/mode/terminal:terminal
                 (binding keyscheme:cua "M-t"))
      (assert-eq 'nyxt/mode/terminal:terminal
                 (binding keyscheme:vi-normal "T")))))
