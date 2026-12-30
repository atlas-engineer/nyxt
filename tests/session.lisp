;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests)

(defun call-with-temp-session-home (function)
  (let* ((old-data (uiop:getenv "XDG_DATA_HOME"))
         (tmp-dir (uiop:ensure-directory-pathname
                   (format nil "/tmp/nyxt-test-session-~a/" (get-universal-time)))))
    (unwind-protect
         (progn
           (ensure-directories-exist tmp-dir)
           (setf (uiop:getenv "XDG_DATA_HOME") (uiop:native-namestring tmp-dir))
           (nfiles::clear-cache)
           (funcall function))
      (setf (uiop:getenv "XDG_DATA_HOME") old-data)
      (nfiles::clear-cache)
      (uiop:delete-directory-tree tmp-dir :validate t :if-does-not-exist :ignore))))

(define-test session-round-trip ()
  (call-with-temp-session-home
   (lambda ()
     (let* ((session '(:version 1
                       :saved-at "2026-12-30T18:00:00.000000Z"
                       :active-window 1
                       :windows ((:id 1 :current-buffer 1 :panels ()))
                       :buffers ((:id 1
                                  :class "WEB-BUFFER"
                                  :url "https://example.com/"
                                  :title "Example"
                                  :last-access "2026-12-30T17:59:00.000000Z"
                                  :zoom 1.0
                                  :scroll (0 40)
                                  :modes-on ("DARK-MODE")
                                  :modes-off ()
                                  :visits ((:url "https://example.com/" :title "Example"))))))
            (file (nyxt::session-file "work")))
       (ensure-directories-exist (files:expand file))
       (setf (files:content file) session)
       (files:join-workers)
       (nfiles::clear-cache)
       (let ((restored (files:content file :force-read t)))
         (assert-eql 1 (getf restored :version))
         (assert-eql 1 (getf restored :active-window))
         (assert-string= "https://example.com/"
                         (getf (first (getf restored :buffers)) :url))
         (assert-equal '(0 40)
                       (getf (first (getf restored :buffers)) :scroll))
         (assert-string= "work"
                         (pathname-name (files:expand file)))
         (assert-string= "sessions"
                         (first (last (pathname-directory (files:expand file))))))))))

(define-test session-deserialize-rejects-unknown-version ()
  (with-input-from-string (in "(:version 99 :buffers ())")
    (assert-false (files:deserialize (make-instance 'nyxt-profile)
                                     (make-instance 'nyxt::session-file)
                                     in))))

(define-test current-session-skips-nosave-buffers ()
  (let* ((*browser* (make-instance 'browser))
         (kept (make-instance 'web-buffer
                              :url (quri:uri "https://example.com/kept")
                              :title "Kept"))
         (private (make-instance 'nosave-buffer
                                 :url (quri:uri "https://example.com/private")
                                 :title "Private")))
    (nyxt::buffer-set (id kept) kept)
    (nyxt::buffer-set (id private) private)
    (let* ((session (nyxt::current-session))
           (urls (mapcar (lambda (buffer) (getf buffer :url))
                         (getf session :buffers))))
      (assert-true (member "https://example.com/kept" urls :test #'string=))
      (assert-false (member "https://example.com/private" urls :test #'string=)))))

(define-test default-session-name-is-the-date ()
  (assert-string= "2026-12-30"
                  (nyxt::default-session-name
                   (local-time:parse-timestring "2026-12-30T18:00:00")))
  (assert-string= "trip-notes" (nyxt::session-name "trip-notes.lisp"))
  (assert-string= "a-b" (nyxt::session-name "a/b")))

(define-test current-session-records-keywords-and-titles ()
  (let* ((*browser* (make-instance 'browser))
         (buffer (make-instance 'web-buffer
                                :url (quri:uri "https://example.com/docs")
                                :title "Docs")))
    (setf (nyxt::keywords buffer) '(("nyxt" 1.0) ("session" 0.4)))
    (nyxt::buffer-set (id buffer) buffer)
    (let ((session (nyxt::current-session)))
      (assert-true (member "nyxt" (getf session :keywords) :test #'string=))
      (assert-true (member "Docs" (getf session :keywords) :test #'string=))
      (assert-equal '("Docs") (getf session :titles))
      (assert-equal '("nyxt" "session")
                    (getf (first (getf session :buffers)) :keywords)))))

(define-test list-sessions-reads-saved-metadata ()
  (call-with-temp-session-home
   (lambda ()
     (let ((path (files:expand (nyxt::session-file "notes"))))
       (nyxt::write-session-pathname
        path
        '(:version 1
          :name "notes"
          :saved-at "2026-12-30T18:00:00.000000Z"
          :keywords ("nyxt" "session")
          :titles ("Docs")
          :buffers ((:id 1 :url "https://example.com/"))))
       (let ((listing (first (nyxt::list-sessions))))
         (assert-string= "notes" (nyxt::listing-name listing))
         (assert-equal '("nyxt" "session") (nyxt::listing-keywords listing))
         (assert-equal '("Docs") (nyxt::listing-titles listing)))))))
