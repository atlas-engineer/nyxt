;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(nyxt:define-package :nyxt/mode/hotkeys
  (:documentation "Package for the hotkeys panel."))
(in-package :nyxt/mode/hotkeys)

(defun hotkeys-html (listing-buffer)
  "Return the hotkeys page for the buffer LISTING-BUFFER shows."
  (let* ((panel (when (panel-buffer-p listing-buffer) listing-buffer))
         (listed-buffer (if panel
                            (buffer-beside-panel panel)
                            (when (and listing-buffer (not (dead-buffer-p listing-buffer)))
                              listing-buffer))))
    (spinneret:with-html-string
      (render-menu 'hotkeys-listing-mode listing-buffer)
      (:h1 "Hotkeys")
      (if listed-buffer
          (:raw (buffer-bindings-html listed-buffer :quickstart-p t :panel panel))
          (:p :class "empty" "No hotkeys.")))))

(define-mode hotkeys-listing-mode ()
  "Mode for the hotkeys panel."
  ()
  (:toggler-command-p nil))

(defmethod enable ((mode hotkeys-listing-mode) &key)
  "Keep MODE's page in step with the buffer beside it."
  (define-setf-handler window buffer mode
    (lambda (window)
      (when (and (buffer mode)
                 (eq window (window (buffer mode))))
        (ffi-buffer-load (buffer mode)
                         (quri:uri (nyxt-url 'list-hotkeys)))))))

(define-internal-page list-hotkeys ()
    (:title "Hotkeys"
     :page-mode 'hotkeys-listing-mode)
  "List the current buffer's hotkeys."
  (hotkeys-html %buffer%))

(define-buffer-panel hotkeys-panel (:title "Hotkeys")
  "Panel that lists the current buffer's hotkeys."
  (ffi-buffer-load panel (quri:uri (nyxt-url 'list-hotkeys))))
