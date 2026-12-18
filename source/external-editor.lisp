;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt)

(defun %edit-with-external-editor (content &key (read-only nil))
  "Edit CONTENT using `external-editor-program'.
Create a temporary file and return its content.  The editor runs synchronously
so invoke on a separate thread when possible."
  (with-accessors ((cmd external-editor-program)) *browser*
    (uiop:with-temporary-file (:directory (files:expand (make-instance 'nyxt-temporary-directory))
                               :pathname p)
      (str:to-file p content :if-exists :supersede)
      (log:debug "External editor ~s opens ~s" cmd p)
      (with-protect ("Failed editing: ~a. See `external-editor-program' slot." :condition)
        (uiop:run-program `(,@cmd ,(uiop:native-namestring p))))
      (unless read-only (uiop:read-file-string p)))))

(define-command-global edit-with-external-editor (buffer)
  "Edit the current input field using `external-editor-program'."
  (run-thread "external editor"
    ;; The external editor takes focus away from the page, so tag the
    ;; element to edit and refocus it afterwards instead of relying on
    ;; `ffi-buffer-paste' into the then-unfocused field (issue #1350).
    ;; A private attribute is used rather than the Nyxt identifier:
    ;; the latter is only assigned when the document model is updated,
    ;; which is not guaranteed for elements added by page scripts.
    (when (ps-eval :buffer buffer
            (let ((element (nyxt/ps:active-element document)))
              (when (nyxt/ps:element-editable-p element)
                (ps:chain element (select))
                (ps:chain element
                          (set-attribute "nyxt-external-editor-target" "1"))
                t)))
      (let ((content nil))
        (unwind-protect
             (setf content
                   (%edit-with-external-editor (ffi-buffer-copy buffer)))
          ;; Always clear the target marker, even when the editor cancels or
          ;; signals an error; insert the content only when editing succeeded.
          (if content
              (ps-eval :async t :buffer buffer
                (let ((element
                        (nyxt/ps:qs document
                                    "[nyxt-external-editor-target]")))
                  (when element
                    (ps:chain element
                              (remove-attribute
                               "nyxt-external-editor-target"))
                    (ps:chain element (focus))
                    (ps:chain element (select))
                    (nyxt/ps:insert-at element (ps:lisp content)))))
              (ps-eval :async t :buffer buffer
                (let ((element
                        (nyxt/ps:qs document
                                    "[nyxt-external-editor-target]")))
                  (when element
                    (ps:chain element
                              (remove-attribute
                               "nyxt-external-editor-target")))))))))))

;; Should belong to user-files.lisp but the define-command-global macro is
;; defined later.
(define-command-global edit-user-file-with-external-editor ()
  "Edit the queried user file using `external-editor-program'.
If the user file is GPG-encrypted, the editor must be capable of decrypting it."
  (let ((cmd (external-editor-program *browser*))
        (path (files:expand (prompt1 :prompt "Edit user file in external editor"
                                     :sources 'user-file-source))))
    (echo "Issued \"~{~a~^ ~}\" to edit ~s." cmd path)
    (with-protect ("Failed editing: ~a. See `external-editor-program' slot." :condition)
      (uiop:run-program `(,@cmd ,(uiop:native-namestring path))))))

(define-command-global view-source-with-external-editor (buffer)
  "View the current page source using `external-editor-program'."
  (run-thread "source viewer"
    (%edit-with-external-editor (if (web-buffer-p buffer)
                                    (handler-bind ((plump:invalid-xml-character #'abort))
                                      (plump:serialize (document-model buffer) nil))
                                    (ffi-buffer-get-document buffer))
                                :read-only t)))
