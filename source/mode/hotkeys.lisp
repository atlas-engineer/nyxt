;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(nyxt:define-package :nyxt/mode/hotkeys
  (:documentation "Package for the hotkeys panel."))
(in-package :nyxt/mode/hotkeys)

(defparameter *quickstart-commands*
  '(set-url reload-current-buffer
    set-url-new-buffer
    switch-buffer-previous
    nyxt/mode/history:history-backwards
    nyxt/mode/history:history-forwards
    nyxt/mode/hint:follow-hint
    nyxt/mode/hint:follow-hint-new-buffer
    nyxt::quit execute-command describe-bindings)
  "Commands the tutorial lists under Quickstart keys.")

(-> listed-page (buffer) (maybe buffer))
(defun listed-page (listing-buffer)
  "Return the page whose hotkeys LISTING-BUFFER shows.
A panel shows the page beside it. Another buffer shows itself."
  (when listing-buffer
    (if (panel-buffer-p listing-buffer)
        (when-let* ((window (window listing-buffer))
                    (current (buffer window)))
          (when (and (not (eq current listing-buffer))
                     (not (panel-buffer-p current))
                     (not (dead-buffer-p current)))
            current))
        (unless (dead-buffer-p listing-buffer)
          listing-buffer))))

(defun quickstart-html (buffer &key panel)
  "Return the tutorial quickstart bindings for BUFFER.
PANEL, when supplied, opens each command link in the page beside that panel."
  (let ((print-style (keymaps:name (keyscheme buffer))))
    (spinneret:with-html-string
      (:table :class "bindings"
        (:colgroup
         (:col :class "command")
         (:col :class "shortcut")
         (:col))
        (:tbody
         (:tr :class "group"
              (:th :colspan 3 :scope "rowgroup" "Quickstart"))
         (dolist (command *quickstart-commands*)
           (binding-row (binding-keys command :buffer buffer)
                        command
                        print-style
                        :panel panel)))))))

(defun hotkeys-html (listing-buffer)
  "Return the hotkeys page for the buffer LISTING-BUFFER shows."
  (let* ((page (listed-page listing-buffer))
         (panel (when (panel-buffer-p listing-buffer)
                  listing-buffer)))
    (spinneret:with-html-string
      (render-menu 'hotkeys-listing-mode listing-buffer)
      (:h1 "Hotkeys")
      (if page
          (progn
            (:raw (bindings-style))
            (:raw (quickstart-html page :panel panel))
            (:raw (buffer-bindings-html page
                                        :exclude *quickstart-commands*
                                        :panel panel)))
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
