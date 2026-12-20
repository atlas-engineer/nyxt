;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests)

(define-test buffer-table ()
  (let* ((*browser* (make-instance 'browser))
         (first-buffer (make-instance 'buffer :id 1))
         (second-buffer (make-instance 'buffer :id 2)))
    (nyxt::buffer-set 1 first-buffer)
    (nyxt::buffer-set 2 second-buffer)
    (assert-eq first-buffer (nyxt::buffer-get 1))
    (assert-eq second-buffer (nyxt::buffer-get 2))
    ;; Higher ids come first.
    (assert-equal (list second-buffer first-buffer) (buffer-list))
    (nyxt::buffer-delete 1)
    (assert-false (nyxt::buffer-get 1))
    (assert-equal (list second-buffer) (buffer-list))
    (assert-true (nyxt::dead-buffer-p first-buffer))
    (assert-false (nyxt::dead-buffer-p second-buffer))))

(define-test panel-buffer-base-mode ()
  (let* ((*browser* (make-instance 'browser))
         (panel (make-instance 'panel-buffer)))
    (unwind-protect
         (progn
           (assert-equal '(panel-mode) (default-modes panel))
           (assert-true (find-mode panel 'panel-mode))
           (assert-false (find-mode panel 'base-mode))
           (assert-equal "unbound" (nyxt::binding-keys 'set-url :buffer panel))
           (assert-equal "Shift+=" (nyxt::binding-keys 'widen-panel :buffer panel))
           (assert-equal "hyphen" (nyxt::binding-keys 'narrow-panel :buffer panel))
           (assert-equal "Ctrl+w" (nyxt::binding-keys 'delete-panel-buffer :buffer panel))
           (assert-equal "Ctrl+space" (nyxt::binding-keys 'execute-command :buffer panel))
           (assert-eq 'focus-buffer-left
                      (keymaps:lookup-key
                       "shift-left"
                       (keymaps:get-keymap keyscheme:cua
                                           (keyscheme-map (find-mode panel 'panel-mode)))))
           (assert-eq 'flash-focused-buffer
                      (keymaps:lookup-key
                       "C-M-space"
                       (keymaps:get-keymap keyscheme:cua
                                           (keyscheme-map (find-mode panel 'panel-mode)))))
           (assert-eq 'shift-panel-left
                      (keymaps:lookup-key
                       "M-shift-left"
                       (keymaps:get-keymap keyscheme:cua
                                           (keyscheme-map (find-mode panel 'panel-mode)))))
           (assert-eq 'shift-panel-right
                      (keymaps:lookup-key
                       "M-shift-right"
                       (keymaps:get-keymap keyscheme:cua
                                           (keyscheme-map (find-mode panel 'panel-mode))))))
      (nyxt::buffer-delete (id panel)))))

(define-test status-buffer-tabs-toggle ()
  (labels ((html-id-p (html id)
             (or (search (format nil "id=~a" id) html)
                 (search (format nil "id=\"~a\"" id) html))))
    (let* ((*browser* (make-instance 'browser))
           (page (make-instance 'web-buffer :title "Gazette"))
           (window (make-instance 'window :buffer page)))
      (setf (gethash (id window) (nyxt::windows *browser*)) window)
      (let* ((status (status-buffer window))
             (shown (format-status status)))
        (assert-true (show-tabs-p status))
        (assert-true (search "tabs-hidden" (style status)))
        (assert-true (html-id-p shown "tabs"))
        (assert-true (search "tab-label" shown))
        (assert-true (search "Gazette" shown))
        (setf (show-tabs-p status) nil)
        (let ((hidden (format-status status)))
          (assert-false (html-id-p hidden "tabs"))
          (assert-false (search "tab-label" hidden))
          (assert-true (search "tabs-hidden" hidden))
          (assert-true (html-id-p hidden "new-buffer"))
          (assert-true (html-id-p hidden "url")))
        (setf (show-tabs-p status) t)
        (assert-true (html-id-p (format-status status) "tabs")))
      (multiple-value-bind (args runnable-p)
          (nyxt::command-arguments #'toggle-status-buffer-tabs page)
        (assert-equal (list window) args)
        (assert-true runnable-p)))))

(define-test status-buffer-marks-nosave ()
  (let* ((*browser* (make-instance 'browser))
         (page (make-instance 'nosave-buffer :title "Secret"))
         (plain (make-instance 'web-buffer :title "Plain"))
         (window (make-instance 'window :buffer page)))
    (setf (gethash (id window) (nyxt::windows *browser*)) window)
    (let ((html (format-status (status-buffer window))))
      (assert-true (search "class=nosave" html))
      (assert-true (search "M11.2 17.8L16.8 12.2" html)))
    (setf (slot-value window 'buffer) plain)
    (assert-false (search "class=nosave" (format-status (status-buffer window))))))

(define-test auxiliary-buffers-have-focus-move-mode ()
  (let ((*browser* (make-instance 'browser)))
    (dolist (class '(status-buffer message-buffer))
      (let ((buffer (make-instance class)))
        (assert-true (modable-buffer-p buffer))
        (assert-true (auxiliary-buffer-p buffer))
        (assert-true (find-mode buffer 'focus-move-mode))
        (assert-false (find-mode buffer 'base-mode))
        (assert-false (find-mode buffer 'nyxt/mode/document:document-mode))))))

(define-test focus-buffer-direction ()
  (let* ((left (nyxt::make-screen-rect :buffer :left :x 0 :y 0 :width 100 :height 800))
         (right (nyxt::make-screen-rect :buffer :right :x 700 :y 0 :width 100 :height 800))
         (status (nyxt::make-screen-rect :buffer :status :x 0 :y 400 :width 800 :height 57))
         (message (nyxt::make-screen-rect :buffer :message :x 0 :y 457 :width 800 :height 16))
         (rects (nyxt::layout-screen-rects :page 800 473
                                           :left-panels (list left)
                                           :right-panels (list right)
                                           :bars (list status message))))
    (labels ((named (name)
               (find name rects :key #'nyxt::screen-rect-buffer))
             (toward (origin direction)
               (nyxt::screen-rect-buffer
                (nyxt::screen-rect-in-direction (named origin) rects direction))))
      (assert-eql 100 (nyxt::screen-rect-x (named :page)))
      (assert-eql 600 (nyxt::screen-rect-width (named :page)))
      (assert-eql 400 (nyxt::screen-rect-height (named :page)))
      (assert-eql 400 (nyxt::screen-rect-height (named :left)))
      (assert-eq :left (toward :page :left))
      (assert-eq :right (toward :page :right))
      (assert-eq :status (toward :page :down))
      (assert-false (nyxt::screen-rect-in-direction (named :page) rects :up))
      (assert-eq :page (toward :left :right))
      (assert-eq :page (toward :status :up))
      (assert-eq :message (toward :status :down))
      (assert-eq :status (toward :left :down))))
  (let* ((rects (nyxt::layout-screen-rects :left 800 400
                                           :right-page :right
                                           :split-x 400)))
    (assert-eql 0 (nyxt::screen-rect-x (find :left rects :key #'nyxt::screen-rect-buffer)))
    (assert-eql 400 (nyxt::screen-rect-width (find :left rects :key #'nyxt::screen-rect-buffer)))
    (assert-eql 400 (nyxt::screen-rect-x (find :right rects :key #'nyxt::screen-rect-buffer)))
    (assert-eql 400 (nyxt::screen-rect-width (find :right rects :key #'nyxt::screen-rect-buffer)))
    (assert-eq :right
               (nyxt::screen-rect-buffer
                (nyxt::screen-rect-in-direction
                 (find :left rects :key #'nyxt::screen-rect-buffer)
                 rects :right)))))
  (let* ((page (nyxt::make-screen-rect :buffer :page :x 0 :y 0 :width 800 :height 400))
         (prompt (nyxt::make-screen-rect :buffer :prompt :x 0 :y 420 :width 800 :height 40)))
    (assert-eq :prompt
               (nyxt::screen-rect-buffer
                (nyxt::screen-rect-in-direction page (list page prompt) :down))))
  (let* ((origin (nyxt::make-screen-rect :buffer :origin :x 0 :y 0 :width 100 :height 100))
         (near (nyxt::make-screen-rect :buffer :near :x 200 :y 0 :width 50 :height 100))
         (far (nyxt::make-screen-rect :buffer :far :x 400 :y 0 :width 50 :height 100)))
    (assert-eq :near
               (nyxt::screen-rect-buffer
                (nyxt::screen-rect-in-direction origin (list origin near far) :right)))))

(define-test shift-panel-moves-through-the-row ()
  (let* ((*browser* (make-instance 'browser))
         (window (make-instance 'window))
         (outer (make-instance 'panel-buffer :side :left :window window))
         (inner (make-instance 'panel-buffer :side :left :window window))
         (across (make-instance 'panel-buffer :side :right :window window))
         (other "not-a-panel"))
    (setf (nyxt::panel-buffers window) (list outer inner across other))
    (shift-panel inner :right)
    (assert-eq :right (side inner))
    (assert-equal (list outer across inner other) (nyxt::panel-buffers window))
    (shift-panel inner :right)
    (assert-eq :right (side inner))
    (assert-equal (list outer inner across other) (nyxt::panel-buffers window))
    (shift-panel inner :right)
    (assert-eq :right (side inner))
    (assert-equal (list outer inner across other) (nyxt::panel-buffers window))
    (shift-panel inner :left)
    (assert-eq :right (side inner))
    (assert-equal (list outer across inner other) (nyxt::panel-buffers window))
    (shift-panel inner :left)
    (assert-eq :left (side inner))
    (assert-eq :right (side across))
    (assert-equal (list outer inner across other) (nyxt::panel-buffers window))
    (setf (nyxt::panel-buffers window) (list outer inner))
    (shift-panel outer :left)
    (assert-eq :left (side outer))
    (assert-equal (list outer inner) (nyxt::panel-buffers window))
    (shift-panel outer :right)
    (assert-eq :left (side outer))
    (assert-equal (list inner outer) (nyxt::panel-buffers window))
    (setf (nyxt::panel-buffers window) (list outer))
    (shift-panel outer :right)
    (assert-eq :right (side outer))
    (assert-equal (list outer) (nyxt::panel-buffers window))
    (let ((alone (make-instance 'panel-buffer :side :right :window window)))
      (setf (nyxt::panel-buffers window) (list alone))
      (shift-panel alone :left)
      (assert-eq :left (side alone))
      (assert-equal (list alone) (nyxt::panel-buffers window))
      (setf (nyxt::panel-buffers window) (list across))
      (shift-panel alone :right)
      (assert-eq :right (side across))
      (assert-equal (list across) (nyxt::panel-buffers window)))))

(define-test buffer-snapshots-start-empty ()
  (let* ((*browser* (make-instance 'browser))
         (buffer (make-instance 'web-buffer :title "Snapshots")))
    (assert-eq nil (visible-snapshot buffer))
    (assert-eq nil (document-snapshot buffer))
    (assert-eq nil (update-visible-snapshot buffer))
    (assert-eq nil (update-document-snapshot buffer))))
