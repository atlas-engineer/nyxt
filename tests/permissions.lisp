;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests)

(defun call-with-temp-permissions-home (function)
  (let* ((old-data (uiop:getenv "XDG_DATA_HOME"))
         (tmp-dir (uiop:ensure-directory-pathname
                   (format nil "/tmp/nyxt-test-permissions-~a/" (get-universal-time)))))
    (unwind-protect
         (progn
           (ensure-directories-exist tmp-dir)
           (setf (uiop:getenv "XDG_DATA_HOME") (uiop:native-namestring tmp-dir))
           (nfiles::clear-cache)
           (funcall function))
      (setf (uiop:getenv "XDG_DATA_HOME") old-data)
      (nfiles::clear-cache)
      (uiop:delete-directory-tree tmp-dir :validate t :if-does-not-exist :ignore))))

(define-test permission-origin-drops-default-port ()
  (assert-string= "https://example.com"
                  (nyxt::permission-origin "https://example.com/"))
  (assert-string= "http://127.0.0.1:8080"
                  (nyxt::permission-origin "http://127.0.0.1:8080/path")))

(define-test permission-file-round-trip ()
  (call-with-temp-permissions-home
   (lambda ()
     (let* ((browser (make-instance 'browser))
            (file (permissions-file browser)))
       (nyxt::save-permission-decision "https://example.com/page" :camera :grant browser)
       (nyxt::save-permission-decision "https://example.com/" :notifications :deny browser)
       (files:join-workers)
       (assert-eq :grant (nyxt::saved-permission-decision "https://example.com" :camera browser))
       (assert-eq :deny (nyxt::saved-permission-decision "https://example.com/other" :notifications browser))
       (assert-true (null (nyxt::saved-permission-decision "https://example.com" :microphone browser)))
       (let ((text (uiop:read-file-string (files:expand file))))
         (assert-true (search "(:origin \"https://example.com\"" text))
         (assert-true (search ":permission :CAMERA" text))
         (assert-true (search ":decision :GRANT" text))
         (assert-true (search ":permission :NOTIFICATIONS" text))
         (assert-true (search ":decision :DENY" text))
         (nfiles::clear-cache)
         (assert-eq :grant (nyxt::saved-permission-decision "https://example.com" :camera browser))
         (assert-eq :deny (nyxt::saved-permission-decision "https://example.com" :notifications browser)))))))

(define-test media-permission-names-include-screen-share ()
  (assert-equal '(:microphone :camera)
                (nyxt::media-permission-names (logior 1 2)))
  (assert-equal '(:screen-share)
                (nyxt::media-permission-names 8)))

(define-test prompt-permission-names-cover-requested-kinds ()
  (assert-equal '(:camera :microphone :geolocation :notifications)
                (nyxt::prompt-permission-names
                 (logior 4 4096 256 32768))))
