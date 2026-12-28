;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(nyxt:define-package :nyxt/mode/hotkeys
  (:documentation "Package for the hotkeys panel."))
(in-package :nyxt/mode/hotkeys)

(define-mode hotkeys-listing-mode ()
  "Mode for the hotkeys panel."
  ((listing (make-instance 'user-interface:element) :export nil))
  (:toggler-command-p nil))

(-> render-hotkeys (hotkeys-listing-mode) t)
(defun render-hotkeys (mode)
  "Refresh MODE's bindings without replacing the menu or panel controls."
  (sera:synchronized (mode)
    (let* ((buffer (buffer mode))
           (panel (when (panel-buffer-p buffer) buffer))
           (source (if panel
                       (buffer-beside-panel panel)
                       (unless (dead-buffer-p buffer) buffer))))
      (when panel (clear-hotkey-callbacks panel))
      (setf (user-interface:raw (listing mode))
            (if source
                (buffer-bindings-html source :quickstart-p t :panel panel)
                (spinneret:with-html-string (:p :class "empty" "No hotkeys.")))))))

(defmethod enable ((mode hotkeys-listing-mode) &key)
  (follow-window-buffer mode #'render-hotkeys))

(defmethod disable ((mode hotkeys-listing-mode) &key)
  (sera:synchronized (mode)
    (when (panel-buffer-p (buffer mode))
      (clear-hotkey-callbacks (buffer mode)))
    (user-interface:disconnect (listing mode))))

(define-internal-page list-hotkeys ()
    (:title "Hotkeys"
     :page-mode 'hotkeys-listing-mode)
  "List the current buffer's hotkeys."
  (let* ((mode (find-mode %buffer% 'hotkeys-listing-mode))
         (listing (listing mode)))
    (render-hotkeys mode)
    (user-interface:connect listing %buffer%)
    (spinneret:with-html-string
      (render-menu 'hotkeys-listing-mode %buffer%)
      (:h1 "Hotkeys")
      (user-interface:to-html listing))))

(define-buffer-panel hotkeys-panel (:title "Hotkeys")
  "Panel that lists the current buffer's hotkeys."
  (ffi-buffer-load panel (quri:uri (nyxt-url 'list-hotkeys))))
