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
  ;; Attach a terminal without starting a shell that could overwrite the test cells.
  `(let ((,mode (make-instance 'nyxt/mode/terminal:terminal-mode
                               :buffer (make-instance 'input-and-modable-buffer)
                               :enabled-p t
                               :columns 8 :rows 3)))
     (nyxt/mode/terminal::ensure-library)
     (unwind-protect
          (progn
            (push ,mode (modes (buffer ,mode)))
            (setf (forward-input-events-p (buffer ,mode)) t)
            (nyxt/mode/terminal::open-screen ,mode)
            (let ((,screen (nyxt/mode/terminal::screen ,mode)))
              ,@body))
       (disable-modes* 'nyxt/mode/terminal:terminal-mode (buffer ,mode)))))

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
      (assert-string= "界" (nyxt/mode/terminal::selection-text mode 9 9))
      (assert-string= "and" (nyxt/mode/terminal::selection-text mode 11 13)))))

(defun press-terminal-keys (buffer &rest keys)
  "Run the commands bound to KEYS synchronously, with Nyxt's command arguments."
  (dolist (key keys)
    (let ((command (symbol-function (keymaps:lookup-key key (current-keymaps buffer)))))
      (multiple-value-bind (arguments runnable-p) (nyxt::command-arguments command buffer)
        (unless runnable-p
          (error "Cannot run ~a in ~a." command buffer))
        (apply command arguments)))))

(defun terminal-marked-text (mode copy)
  "Read the selection without modifying the system clipboard in unit tests."
  (bt:with-lock-held ((nyxt/mode/terminal::lock mode))
    (nyxt/mode/terminal::marked-text mode copy)))

(define-test terminal-copy-mode ()
  (let ((buffer (make-instance 'input-and-modable-buffer)))
    (enable-modes* 'nyxt/mode/terminal:terminal-copy-mode buffer)
    (assert-false (find-mode buffer 'nyxt/mode/terminal:terminal-copy-mode)))
  (with-terminal-screen (mode screen)
    (let ((buffer (buffer mode)))
      (bt:with-lock-held ((nyxt/mode/terminal::lock mode))
        (cl-libghostty:terminal-write screen (babel:string-to-octets "banana")))
      (dolist (scheme (list keyscheme:default keyscheme:cua keyscheme:emacs
                            keyscheme:vi-normal keyscheme:vi-insert))
        (setf (keyscheme buffer) scheme)
        (press-terminal-keys buffer "C-shift-x")
        (let ((copy (find-mode buffer 'nyxt/mode/terminal:terminal-copy-mode)))
          (assert-true (nyxt/mode/terminal:terminal-copy-mode-p copy))
          (assert-equal (list (keymap copy) (keymap mode)) (current-keymaps buffer))
          (assert-false (keymaps:lookup-key "C-shift-x" (keymap copy)))
          (assert-eq 'nyxt/mode/terminal:terminal-copy-mode
                     (keymaps:lookup-key "C-shift-x" (current-keymaps buffer)))
          (assert-eq 'nyxt/mode/terminal:copy-page-down
                     (keymaps:lookup-key "C-v" (current-keymaps buffer)))
          (assert-false (forward-input-events-p buffer))
          (assert-eql 6 (nyxt/mode/terminal::copy-cursor copy))
          (press-terminal-keys buffer "end")
          (assert-eql 5 (nyxt/mode/terminal::copy-cursor copy))
          (press-terminal-keys buffer "home" "shift-right" "l")
          (assert-eql 0 (nyxt/mode/terminal::copy-anchor copy))
          (assert-string= "ban" (terminal-marked-text mode copy))
          (assert-eql 6 (cl-libghostty:render-cursor (nyxt/mode/terminal::render-state mode)))
          (assert-eq 'nyxt/mode/terminal:copy-marked-text
                     (keymaps:lookup-key "return" (current-keymaps buffer)))
          (press-terminal-keys buffer "escape")
          (assert-equal (list (keymap mode)) (current-keymaps buffer))
          (assert-false (enabled-p copy))
          (assert-false (nyxt/mode/terminal::copy-anchor copy))
          (assert-true (forward-input-events-p buffer))))
      (nyxt/mode/terminal:toggle-terminal-keys buffer)
      (enable-modes* 'nyxt/mode/terminal:terminal-copy-mode buffer)
      (let ((copy (find-mode buffer 'nyxt/mode/terminal:terminal-copy-mode)))
        (define-key (keymap mode) "z" 'nyxt/mode/terminal:reset-font-size)
        (assert-eq 'nyxt/mode/terminal:reset-font-size
                   (keymaps:lookup-key "z" (current-keymaps buffer)))
        (define-key (keymap copy) "z" 'nyxt/mode/terminal:copy-cursor-home)
        (bt:with-lock-held ((nyxt/mode/terminal::lock mode))
          (cl-libghostty:terminal-write
           screen (babel:string-to-octets (format nil "~Ccherry" #\Return))))
        (assert-string= "banana" (terminal-marked-text mode copy))
        (press-terminal-keys buffer "C-shift-x")
        (assert-false (forward-input-events-p buffer))
        (assert-eq 'nyxt/mode/terminal:reset-font-size
                   (keymaps:lookup-key "z" (current-keymaps buffer)))
        (press-terminal-keys buffer "C-shift-x" "z" "v")
        (assert-eql 0 (nyxt/mode/terminal::copy-anchor copy))
        (nyxt/mode/terminal::resize-screen mode 10 3 9 18)
        (assert-eq copy (find-mode buffer 'nyxt/mode/terminal:terminal-copy-mode))
        (assert-false (nyxt/mode/terminal::copy-anchor copy))
        (disable-modes* 'nyxt/mode/terminal:terminal-mode buffer)
        (assert-false (enabled-p copy))
        (assert-false (nyxt/mode/terminal::active-copy-mode mode))))))

(define-test terminal-copy-emacs-bindings ()
  (with-terminal-screen (mode screen)
    (let ((buffer (buffer mode)))
      (setf (keyscheme buffer) keyscheme:emacs)
      (bt:with-lock-held ((nyxt/mode/terminal::lock mode))
        (cl-libghostty:terminal-write
         screen (babel:string-to-octets (format nil "one,two~C~%threefold~C~%last"
                                                #\Return #\Return))))
      (press-terminal-keys buffer "C-shift-x" "M-<")
      (let ((copy (find-mode buffer 'nyxt/mode/terminal:terminal-copy-mode)))
        (assert-eql 0 (nyxt/mode/terminal::copy-cursor copy))
        (press-terminal-keys buffer "M-f")
        (assert-eql 2 (nyxt/mode/terminal::copy-cursor copy))
        (press-terminal-keys buffer "C-e" "C-space" "M-b")
        (assert-string= "two" (terminal-marked-text mode copy))
        (assert-eq 'nyxt/mode/terminal:copy-marked-text
                   (keymaps:lookup-key "M-w" (current-keymaps buffer)))
        (press-terminal-keys buffer "C-g" "C-shift-x" "M-v")
        (assert-eql 0 (nyxt/mode/terminal::copy-top copy))
        (press-terminal-keys buffer "C-v")
        (assert-eql 1 (nyxt/mode/terminal::copy-top copy))
        (press-terminal-keys buffer "M->")
        (assert-eql 27 (nyxt/mode/terminal::copy-cursor copy))
        (press-terminal-keys buffer "C-p" "C-p" "C-a" "C-space" "M-f")
        (assert-string= "threefold" (terminal-marked-text mode copy))
        (press-terminal-keys buffer "C-g" "C-shift-x" "M-<" "C-n" "C-n" "M-f")
        (assert-eql 27 (nyxt/mode/terminal::copy-cursor copy))
        (assert-eql 1 (nyxt/mode/terminal::copy-top copy))
        (press-terminal-keys buffer "C-space" "C-g")
        (assert-false (find-mode buffer 'nyxt/mode/terminal:terminal-copy-mode))))))

(define-test terminal-copy-scrollback ()
  (with-terminal-screen (mode screen)
    (let ((buffer (buffer mode))
          (lines '("first" "second" "longer than eight" "last")))
      (setf (keyscheme buffer) keyscheme:vi-normal)
      (bt:with-lock-held ((nyxt/mode/terminal::lock mode))
        (cl-libghostty:terminal-write
         screen (babel:string-to-octets (str:join (format nil "~C~%" #\Return) lines))))
      (press-terminal-keys buffer "C-shift-x" "$" "v" "pageup")
      (let ((copy (find-mode buffer 'nyxt/mode/terminal:terminal-copy-mode)))
        (assert-eql 0 (nyxt/mode/terminal::copy-top copy))
        (assert-eql 19 (nyxt/mode/terminal::copy-cursor copy))
        (press-terminal-keys buffer "g")
        (assert-eql 0 (nyxt/mode/terminal::copy-cursor copy))
        (assert-string= (str:join (string #\Newline) lines) (terminal-marked-text mode copy))
        (assert-eq 'nyxt/mode/terminal:copy-marked-text
                   (keymaps:lookup-key "y" (current-keymaps buffer)))
        (disable-modes* 'nyxt/mode/terminal:terminal-copy-mode buffer)
        (assert-eql 3 (cl-libghostty:terminal-scrollbar screen))))))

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
