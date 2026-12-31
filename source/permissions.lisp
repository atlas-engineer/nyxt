;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt)

(define-class permissions-file (files:data-file nyxt-lisp-file)
  ((files:base-path #p"permissions")
   (files:name "permissions"))
  (:export-class-name-p t)
  (:documentation "Saved site permission decisions."))

(define-class permission-entry ()
  ((origin
    ""
    :type string
    :documentation "Origin that asked for the permission.")
   (permission
    :camera
    :type keyword
    :documentation "Permission name, such as `:camera' or `:notifications'.")
   (decision
    :deny
    :type (member :grant :deny)
    :documentation "Saved answer, either `:grant' or `:deny'."))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:documentation "One saved permission decision for an origin."))

(defvar *permissions-lock* (bt:make-lock "nyxt-permissions")
  "Lock serializing permission file reads and writes.")

(defvar *permission-prompt-lock* (bt:make-recursive-lock "nyxt-permission-prompt")
  "Lock serializing permission prompts.")

(defun permission-origin (origin)
  "Return ORIGIN as a scheme, host, and port string."
  (let ((text (string-trim '(#\Space #\Tab #\Newline #\Return) (or origin ""))))
    (handler-case
        (let* ((uri (quri:uri text))
               (scheme (quri:uri-scheme uri))
               (host (quri:uri-host uri))
               (port (quri:uri-port uri)))
          (if (and scheme host)
              (format nil "~a://~a~@[:~a~]" scheme host
                      (unless (or (null port)
                                  (and (string-equal scheme "https") (= port 443))
                                  (and (string-equal scheme "http") (= port 80)))
                        port))
              (string-right-trim "/" text)))
      (error ()
        (string-right-trim "/" text)))))

(defmethod files:serialize ((profile nyxt-profile) (file permissions-file) stream &key)
  (let ((entries (sera:sort-new (files:content file)
                                #'string<
                                :key (lambda (entry)
                                       (format nil "~a ~a"
                                               (origin entry)
                                               (permission entry))))))
    (uiop:with-safe-io-syntax (:package :nyxt)
      (write-string "(" stream)
      (sera:do-each (entry entries)
        (format stream "~%(:origin ~s :permission ~s :decision ~s)"
                (origin entry)
                (permission entry)
                (decision entry)))
      (format stream "~%)~%"))))

(defmethod files:deserialize ((profile nyxt-profile) (file permissions-file) raw-content &key)
  (let* ((*package* (find-package :nyxt))
         (entries (safe-read raw-content nil nil)))
    (when (listp entries)
      (delete nil
              (mapcar (lambda (entry)
                        (when (and (listp entry)
                                   (stringp (getf entry :origin))
                                   (keywordp (getf entry :permission))
                                   (member (getf entry :decision) '(:grant :deny)))
                          (make-instance 'permission-entry
                                         :origin (permission-origin (getf entry :origin))
                                         :permission (getf entry :permission)
                                         :decision (getf entry :decision))))
                      entries)))))

(defun permission-entries (&optional (browser *browser*))
  "Return the saved permission decisions for BROWSER."
  (when browser
    (files:content (permissions-file browser))))

(defun saved-permission-decision (origin permission &optional (browser *browser*))
  "Return the saved `:grant' or `:deny' for ORIGIN and PERMISSION, or NIL."
  (let ((origin (permission-origin origin)))
    (bt:with-lock-held (*permissions-lock*)
      (when-let ((entry (find-if (lambda (entry)
                                  (and (string= origin (origin entry))
                                       (eq permission (permission entry))))
                                (permission-entries browser))))
        (decision entry)))))

(defun save-permission-decision (origin permission decision
                                &optional (browser *browser*))
  "Save DECISION for ORIGIN and PERMISSION."
  (when (and browser (member decision '(:grant :deny)))
    (let ((origin (permission-origin origin))
          (file (permissions-file browser)))
      (bt:with-lock-held (*permissions-lock*)
        (files:with-file-content (entries file)
          (setf entries
                (cons (make-instance 'permission-entry
                                     :origin origin
                                     :permission permission
                                     :decision decision)
                      (remove-if (lambda (entry)
                                   (and (string= origin (origin entry))
                                        (eq permission (permission entry))))
                                 entries)))))
      decision)))

(defun permission-label (permission)
  (ecase permission
    (:camera "camera")
    (:microphone "microphone")
    (:notifications "notifications")
    (:geolocation "location")
    (:screen-share "screen share")
    (:other "requested")))

(defun media-permission-names (mask)
  "Return permission keywords for media access MASK."
  (let ((names '()))
    (when (plusp (logand mask 1))
      (push :microphone names))
    (when (plusp (logand mask 2))
      (push :camera names))
    (when (plusp (logand mask (logior 4 8)))
      (push :screen-share names))
    (nreverse names)))

(defun prompt-permission-names (mask)
  "Return permission keywords for permission-prompt MASK."
  (let ((names '()))
    (when (plusp (logand mask 4))
      (push :camera names))
    (when (plusp (logand mask 4096))
      (push :microphone names))
    (when (plusp (logand mask 256))
      (push :geolocation names))
    (when (plusp (logand mask 32768))
      (push :notifications names))
    (nreverse names)))

(defun permission-prompt-text (origin permissions)
  (format nil "[~a] Grant this website ~{~a~^, ~} access?"
          origin
          (mapcar #'permission-label permissions)))

(defun decide-permissions (buffer origin permissions)
  "Return T when BUFFER may grant PERMISSIONS to ORIGIN."
  (bt:with-recursive-lock-held (*permission-prompt-lock*)
    (let* ((origin (permission-origin origin))
           (permissions (or permissions '(:other)))
           (saved (mapcar (lambda (permission)
                            (saved-permission-decision origin permission))
                          permissions)))
      (cond
        ((every (lambda (decision) (eq decision :grant)) saved)
         t)
        ((some (lambda (decision) (eq decision :deny)) saved)
         nil)
        (t
         (let ((granted (if-confirm ((permission-prompt-text origin permissions)
                                     :yes "grant" :no "deny"))))
           (unless (or (null buffer) (nosave-buffer-p buffer))
             (dolist (permission permissions)
               (unless (eq permission :other)
                 (save-permission-decision origin permission
                                           (if granted :grant :deny)))))
           granted))))))
