;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests)

(define-test terminal-mode-toggles-keys ()
  (let ((buffer (make-instance 'input-and-modable-buffer)))
    (unwind-protect
         (progn
           (enable-modes* 'nyxt/mode/terminal:terminal-mode buffer)
           (assert-true (nyxt/mode/terminal::pty
                         (find-mode buffer 'nyxt/mode/terminal:terminal-mode)))
           (assert-true (forward-input-events-p buffer))
           (nyxt/mode/terminal:toggle-terminal-keys buffer)
           (assert-false (forward-input-events-p buffer))
           (assert-false (nyxt/mode/terminal:keys-to-terminal-p
                          (find-mode buffer 'nyxt/mode/terminal:terminal-mode)))
           (nyxt/mode/terminal:toggle-terminal-keys buffer)
           (assert-true (forward-input-events-p buffer)))
      (disable-modes* 'nyxt/mode/terminal:terminal-mode buffer))))

(defmacro with-terminal-screen ((mode screen) &body body)
  `(let ((,mode (make-instance 'nyxt/mode/terminal:terminal-mode
                               :buffer (make-instance 'input-and-modable-buffer)
                               :columns 8 :rows 3)))
     (nyxt/mode/terminal::ensure-library)
     (unwind-protect
          (progn
            (nyxt/mode/terminal::open-screen ,mode)
            (let ((,screen (nyxt/mode/terminal::screen ,mode)))
              ,@body))
       (nyxt/mode/terminal::stop-vt ,mode))))

(define-test terminal-selection-uses-cells ()
  (with-terminal-screen (mode screen)
    (bt:with-lock-held ((nyxt/mode/terminal::lock mode))
      (cl-libghostty:terminal-write
       screen (babel:string-to-octets (format nil "banana~C~%界 and more" #\Return)
                                      :encoding :utf-8))
      (cl-libghostty:render-state-update (nyxt/mode/terminal::render-state mode) screen)
      (assert-string= "banana" (nyxt/mode/terminal::selection-text mode 0 5))
      (assert-string= (format nil "na~%界 and more")
                      (nyxt/mode/terminal::selection-text mode 4 18))
      (assert-string= "and" (nyxt/mode/terminal::selection-text mode 11 13)))))

(define-test terminal-reports-mouse-events ()
  (with-terminal-screen (mode screen)
    (nyxt/mode/terminal::resize-screen mode 8 3 9 18)
    (flet ((report (action button x)
             (bt:with-lock-held ((nyxt/mode/terminal::lock mode))
               (let ((bytes (nyxt/mode/terminal::encode-mouse mode action button x 20 0)))
                 (when bytes (babel:octets-to-string bytes :encoding :utf-8))))))
      (assert-false (report 0 1 10))
      (bt:with-lock-held ((nyxt/mode/terminal::lock mode))
        (cl-libghostty:terminal-write
         screen (babel:string-to-octets (format nil "~C[?1002;1006h" #\Escape)))
        (assert-eql 1002 (cl-libghostty:mouse-tracking-mode screen)))
      (assert-string= (format nil "~C[<0;2;2M" #\Escape) (report 0 1 10))
      (assert-false (report 2 1 11))
      (assert-string= (format nil "~C[<32;3;2M" #\Escape) (report 2 1 19))
      (assert-string= (format nil "~C[<0;3;2m" #\Escape) (report 1 1 19))
      (assert-string= (format nil "~C[<64;3;2M" #\Escape) (report 0 4 19))
      (nyxt/mode/terminal::resize-screen mode 8 3 10 21)
      (assert-string= (format nil "~C[<0;2;1M" #\Escape) (report 0 1 19)))))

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
