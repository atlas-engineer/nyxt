;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt)

(hooks:define-hook-type window-buffer (function (window buffer))
  "Hook acting on `window' and `buffer'.")

(export-always 'renderer-window)
(defclass renderer-window ()
  ()
  (:metaclass interface-class)
  (:documentation "Renderer-specific window widget.
Should be redefined by the renderer."))

(define-class window (renderer-window)
  ((id
    (new-id)
    :type unsigned-byte
    :documentation "Unique identifier for a window.")
   (buffer
    (make-instance 'buffer)
    :documentation "The page buffer that commands act on.
When the window is split, this is the focused pane.")
   (pane-buffers
    '()
    :documentation "Page buffers shown side by side, left to right.
Empty while the window shows a single page.")
   (pane-weights
    '()
    :export nil
    :documentation "Relative widths of `pane-buffers', in the same order.")
   (active-prompt-buffers
    '()
    :export nil
    :documentation "The stack of current prompt buffers.")
   (prompt-lock
    (bt:make-recursive-lock "window-prompt")
    :export nil
    :initarg nil
    :documentation "Recursive lock serializing prompt stack transitions in this window.")
   (keyboard-buffer
    nil
    :type (or null buffer)
    :export nil
    :documentation "The buffer whose view has keyboard focus.
`on-signal-focus' sets it from the renderer. Showing a buffer does too.")
   (prompt-buffer-ready-channel
    (make-channel)
    :export nil
    :documentation "A channel one may listen to if waiting
for the prompt buffer to be available.
You should not rely on the value of this channel.
The channel is popped when a prompt buffer is hidden.")
   (fullscreen-p
    nil
    :export nil
    :type boolean
    :documentation "Whether the window is displayed in fullscreen.")
   (page-fullscreen-p
    nil
    :type boolean
    :documentation "Whether the active page is displaying an element in fullscreen.")
   (fullscreen-before-page-p
    nil
    :export nil
    :type boolean
    :documentation "Whether the window was already fullscreen when the page entered fullscreen.")
   (maximized-p
    nil
    :export nil
    :type boolean
    :documentation "Whether the window is maximized.")
   (status-buffer
    (make-instance 'status-buffer)
    :type status-buffer
    :documentation "The `status-buffer' instance for this window.

To modify the status buffer appearance and behavior, subclass it and specialize
the generic functions on `status-buffer'.  Finally set the `window'
`status-buffer' slot to an instance of this subclass.")
   (message-buffer
    (make-instance 'message-buffer)
    :type message-buffer
    :documentation "The `message-buffer' instance for this window.")
   (panel-buffers
    '()
    :type list
    :documentation "Panel buffers beside the page.
Each stays as tall as the page. Its `side' is `:left' or `:right'.")
   (default-panels
    '()
    :documentation "Panels opened when the window is created.
Each entry is a list (CLASS SIDE).
CLASS is a panel class registered in `*panels*'. SIDE is `:left' or `:right'.
Left entries run from the outer edge toward the page.
Right entries follow, from the page toward the outer edge.
The order within a side is the order set in Settings.")
   (window-set-buffer-hook
    (make-instance 'hook-window-buffer)
    :type hook-window-buffer
    :documentation "Hook run before `ffi-window-set-buffer' takes effect.
The handlers take the window and the buffer as argument.")
   (window-delete-hook
    (make-instance 'hook-window)
    :type hook-window
    :documentation "Hook run after `ffi-window-delete' takes effect.
The handlers take the window as argument."))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:documentation "A window is a view where buffers are displayed.")
  (:metaclass user-class))

(defmethod initialize-instance :after ((window window) &key (browser *browser*)
                                       &allow-other-keys)
  (setf (window (status-buffer window)) window)
  (install-status-handlers window)
  (setf (window (message-buffer window)) window)
  (when browser
    (setf (id window) (new-id))
    (setf (slot-value browser 'last-active-window) window))
  window)

(defmethod print-object ((window window) stream)
  (print-unreadable-object (window stream :type t)
    (format stream "~a ~a" (id window) (titler window))))

(defmethod titler ((window window))
  "Return the title of WINDOW."
  (str:concat (title (buffer window)) " － Nyxt"))

(export-always 'window-page-buffers)
(defun window-page-buffers (window)
  "Return the page buffers WINDOW is showing, left pane first."
  (or (pane-buffers window)
      (remove nil (list (buffer window)))))

(export-always 'window-showing-buffer)
(defun window-showing-buffer (buffer)
  "Return the window that is showing BUFFER as a page, or NIL."
  (when buffer
    (find-if (lambda (window)
               (member buffer (window-page-buffers window)))
             (window-list))))

(defgeneric window-shows-buffer-p (window buffer)
  (:method ((window window) buffer)
    (not (null
          (and buffer
               (or (find buffer (active-prompt-buffers window))
                   (member buffer (window-page-buffers window))
                   (eq buffer (status-buffer window))
                   (eq buffer (message-buffer window))
                   (find buffer (panel-buffers window)))))))
  (:documentation "Return non-nil when BUFFER is a view WINDOW is showing."))

(defmethod (setf buffer) :around (value (window window))
  (declare (ignore value))
  (call-next-method)
  (set-window-title window))

(hooks:define-hook-type window (function (window))
  "Hook acting on `window's.")

(export-always 'window-make)
(defun window-make (browser)
  "Create a new window in BROWSER."
  (let ((window (make-instance 'window)))
    (setf (gethash (id window) (windows browser)) window)
    (unless (slot-value browser 'last-active-window)
      (setf (slot-value browser 'last-active-window) window))
    (hooks:run-hook (window-make-hook browser) window)
    window))

(define-class window-source (prompter:source)
  ((prompter:name "Windows")
   (prompter:enable-marks-p t)
   (prompter:constructor (window-list))
   (prompter:actions-on-return (lambda-mapped-command ffi-window-delete))))

(defmethod prompter:object-attributes ((window window) (source window-source))
  (declare (ignore source))
  `(("ID" ,(id window) (:width 1))
    ("Buffer" ,(title (buffer window)) (:width 3))))

(define-command delete-window ()
  "Delete the queried window(s)."
  (prompt :prompt "Delete window(s)" :sources 'window-source))

(define-command delete-current-window ((window window))
  "Delete WINDOW. Quit if it is the last one."
  (ffi-window-delete window))

(define-command make-window (&optional buffer)
  "Create a new window."
  (let ((window (window-make *browser*))
        (buffer (or buffer (make-buffer))))
    (ffi-window-set-buffer window buffer)
    (values window buffer)))

(define-command toggle-fullscreen ((window window))
  "Toggle fullscreen state of WINDOW."
  (if (fullscreen-p window)
      (ffi-window-unfullscreen window)
      (ffi-window-fullscreen window)))

(define-command toggle-maximize ((window window))
  "Toggle maximized state of WINDOW."
  (if (maximized-p window)
      (ffi-window-unmaximize window)
      (ffi-window-maximize window)))

(export-always 'enable-status-buffer)
(defun enable-status-buffer (window)
  (setf (ffi-height (status-buffer window)) (height (status-buffer window))))

(export-always 'disable-status-buffer)
(defun disable-status-buffer (window)
  (setf (ffi-height (status-buffer window)) 0))

(export-always 'enable-message-buffer)
(defun enable-message-buffer (window)
  (setf (ffi-height (message-buffer window)) (height (message-buffer window))))

(export-always 'disable-message-buffer)
(defun disable-message-buffer (window)
  (setf (ffi-height (message-buffer window)) 0))

(define-command toggle-toolbars ((window window))
  "Toggle the visibility of the message and status buffers in WINDOW."
  (toggle-status-buffer window)
  (toggle-message-buffer window))

(define-command toggle-status-buffer ((window window))
  "Toggle the visibility of the status buffer in WINDOW."
  (if (zerop (ffi-height (status-buffer window)))
      (enable-status-buffer window)
      (disable-status-buffer window)))

(define-command toggle-message-buffer ((window window))
  "Toggle the visibility of the message buffer in WINDOW."
  (if (zerop (ffi-height (message-buffer window)))
      (enable-message-buffer window)
      (disable-message-buffer window)))

(defun ensure-pane-row (window)
  "Start WINDOW's pane row from the page it is already showing."
  (unless (pane-buffers window)
    (setf (pane-buffers window) (list (buffer window))
          (pane-weights window) (list 1000)))
  window)

(defun apply-pane-layout (window)
  "Show WINDOW's pane row."
  (ffi-window-set-panes window (pane-buffers window) (pane-weights window))
  window)

(defun resize-focused-pane (window delta)
  "Move DELTA weight from the neighboring pane into the focused pane."
  (let* ((panes (pane-buffers window))
         (index (position (buffer window) panes))
         (neighbor (cond ((null index) nil)
                         ((< (1+ index) (length panes)) (1+ index))
                         ((plusp index) (1- index)))))
    (unless neighbor
      (echo "The window is not split.")
      (return-from resize-focused-pane nil))
    (let ((weights (copy-list (pane-weights window))))
      (when (or (< (+ (nth index weights) delta) 150)
                (< (- (nth neighbor weights) delta) 150))
        (echo "The pane cannot change size.")
        (return-from resize-focused-pane nil))
      (incf (nth index weights) delta)
      (decf (nth neighbor weights) delta)
      (setf (pane-weights window) weights)
      (apply-pane-layout window)
      window)))

(define-command split-pane-vertically ((window window))
  "Split the focused pane and show a new pane to its right."
  (unless (ffi-window-split-supported-p window)
    (echo "Pane splits need the CEF renderer.")
    (return-from split-pane-vertically nil))
  (ensure-pane-row window)
  (let* ((focused (buffer window))
         (index (or (position focused (pane-buffers window)) 0))
         (right (make-buffer :url (url focused)))
         (panes (copy-list (pane-buffers window)))
         (weights (copy-list (pane-weights window)))
         (share (max 150 (floor (nth index weights) 2))))
    (setf (nth index weights) (- (nth index weights) share))
    (setf (pane-buffers window) (append (subseq panes 0 (1+ index))
                                        (list right)
                                        (subseq panes (1+ index)))
          (pane-weights window) (append (subseq weights 0 (1+ index))
                                        (list share)
                                        (subseq weights (1+ index))))
    (apply-pane-layout window)
    (ffi-window-set-buffer window right)
    right))

(define-command close-split-pane ((window window))
  "Close the focused pane and give its width to the pane beside it."
  (unless (pane-buffers window)
    (echo "The window is not split.")
    (return-from close-split-pane nil))
  (let* ((focused (buffer window))
         (index (or (position focused (pane-buffers window)) 0))
         (panes (copy-list (pane-buffers window)))
         (weights (copy-list (pane-weights window)))
         (neighbor (if (plusp index) (1- index) 1)))
    (incf (nth neighbor weights) (nth index weights))
    (setf panes (append (subseq panes 0 index) (subseq panes (1+ index)))
          weights (append (subseq weights 0 index) (subseq weights (1+ index))))
    (if (= 1 (length panes))
        (progn
          (setf (pane-buffers window) '()
                (pane-weights window) '())
          (ffi-window-clear-split window))
        (setf (pane-buffers window) panes
              (pane-weights window) weights))
    (ffi-window-set-buffer window (nth (if (plusp index) (1- index) 0) panes))
    (when (pane-buffers window)
      (apply-pane-layout window))
    (buffer window)))

(define-command focus-other-pane ((window window))
  "Focus the next pane of WINDOW."
  (unless (pane-buffers window)
    (echo "The window is not split.")
    (return-from focus-other-pane nil))
  (let* ((panes (pane-buffers window))
         (index (or (position (buffer window) panes) 0))
         (other (nth (mod (1+ index) (length panes)) panes)))
    (ffi-window-set-buffer window other)
    other))

(define-command widen-pane ((window window))
  "Make the focused pane wider."
  (resize-focused-pane window 80))

(define-command narrow-pane ((window window))
  "Make the focused pane narrower."
  (resize-focused-pane window -80))
