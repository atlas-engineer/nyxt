;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests)

(define-test toggle-annotate-mode ()
  (let ((buffer (make-instance 'modable-buffer)))
    (assert-true (enable-modes* 'nyxt/mode/annotate:annotate-mode buffer))
    (assert-true (disable-modes* 'nyxt/mode/annotate:annotate-mode buffer))))

(define-test save-and-remove-annotation ()
  (let* ((*browser* (make-instance 'browser))
         (buffer (make-instance 'modable-buffer))
         (file (make-instance 'nyxt/mode/annotate:annotations-file
                              :profile (make-instance 'files:virtual-profile)))
         (date (time:now))
         (kept (make-instance 'nyxt/mode/annotate:url-annotation
                              :url (quri:uri "https://example.com/kept")
                              :page-title "Kept"
                              :data "keep"
                              :tags '("old")
                              :date date))
         (dropped (make-instance 'nyxt/mode/annotate:snippet-annotation
                                 :url (quri:uri "https://example.com/dropped")
                                 :page-title "Dropped"
                                 :snippet "passage"
                                 :data "drop"
                                 :tags '("tag")
                                 :date date)))
    (enable-modes* 'nyxt/mode/annotate:annotate-mode buffer)
    (setf (nyxt/mode/annotate:annotations-file
           (find-mode buffer 'nyxt/mode/annotate:annotate-mode))
          file)
    (nyxt/mode/annotate::annotation-add buffer kept)
    (nyxt/mode/annotate::annotation-add buffer dropped)
    (nyxt/mode/annotate::save-annotation buffer kept :data "kept" :tags '("" "zeta" "tag" "tag"))
    (let ((entries (files:content file)))
      (assert-eq 2 (length entries))
      (assert-string= "kept" (nyxt/mode/annotate::data kept))
      (assert-equal '("zeta" "tag") (nyxt/mode/annotate:tags kept)))
    (nyxt/mode/annotate::remove-annotation
     buffer
     (make-instance 'nyxt/mode/annotate:snippet-annotation
                    :url (quri:uri "https://example.com/dropped")
                    :page-title "Dropped"
                    :snippet "passage"
                    :data "drop"
                    :tags '("tag")
                    :date date))
    (let ((entries (files:content file)))
      (assert-eq 1 (length entries))
      (assert-eq kept (first entries)))
    (nyxt/mode/annotate::remove-annotation buffer kept)
    (assert-eq 0 (length (or (files:content file) '())))))

(define-test annotation-row-in-a-panel-opens-the-page ()
  (let* ((*browser* (make-instance 'browser))
         (date (time:now))
         (note (make-instance 'nyxt/mode/annotate:url-annotation
                              :url (quri:uri "https://example.com/kept")
                              :page-title "Kept"
                              :data "keep this"
                              :tags '("tag")
                              :date date))
         (page (make-instance 'web-buffer
                              :title "Kept"
                              :url (quri:uri "https://example.com/kept")))
         (panel (make-instance 'panel-buffer :title "Annotations"))
         (window (make-instance 'window :buffer page))
         (group (list (quri:uri "https://example.com/kept")
                      "Kept"
                      (list note))))
    (setf (window panel) window)
    (let ((panel-html (spinneret:with-html-string
                        (user-interface:to-html
                         (nyxt/mode/annotate::annotation-section group panel))))
          (page-html (spinneret:with-html-string
                       (user-interface:to-html
                        (nyxt/mode/annotate::annotation-section group page)))))
      (assert-true (search "keep this" panel-html))
      (assert-true (search "annotation-group current" panel-html))
      (assert-true (search "href=#" panel-html))
      (assert-true (search "open-annotation" panel-html))
      (assert-true (search "jump current" panel-html))
      (assert-true (search "aria-current=true" panel-html))
      (assert-true (search "href=\"https://example.com/kept\"" page-html))
      (assert-false (search "open-annotation" page-html))
      (assert-false (search "annotation-group current" page-html))
      (assert-true (search "edit-annotation" panel-html)))
    (assert-true (fboundp 'nyxt/mode/annotate:toggle-annotation-panel))
    (assert-true (subtypep 'nyxt/mode/annotate:annotation-panel 'panel-buffer))))

(define-test annotation-panel-marks-the-current-url ()
  (let* ((*browser* (make-instance 'browser))
         (file (make-instance 'nyxt/mode/annotate:annotations-file
                              :profile (make-instance 'files:virtual-profile)))
         (date (time:now))
         (kept (make-instance 'nyxt/mode/annotate:url-annotation
                              :url (quri:uri "https://example.com/kept")
                              :page-title "Kept"
                              :data "keep this"
                              :tags '("tag")
                              :date date))
         (other (make-instance 'nyxt/mode/annotate:snippet-annotation
                               :url (quri:uri "https://example.com/other")
                               :page-title "Other"
                               :snippet "passage"
                               :data "other note"
                               :tags '("tag")
                               :date date))
         (kept-page (make-instance 'web-buffer
                                   :title "Kept"
                                   :url (quri:uri "https://example.com/kept")))
         (other-page (make-instance 'web-buffer
                                    :title "Other"
                                    :url (quri:uri "https://example.com/other")))
         (panel (make-instance 'panel-buffer :title "Annotations"))
         (window (make-instance 'window :buffer kept-page)))
    (setf (window panel) window)
    (enable-modes* 'nyxt/mode/annotate:annotate-mode panel)
    (setf (nyxt/mode/annotate:annotations-file
           (find-mode panel 'nyxt/mode/annotate:annotate-mode))
          file)
    (nyxt/mode/annotate::annotation-add panel kept)
    (nyxt/mode/annotate::annotation-add panel other)
    (enable-modes* 'nyxt/mode/annotate:annotation-listing-mode panel)
    (let ((mode (find-mode panel 'nyxt/mode/annotate:annotation-listing-mode)))
      (labels ((html ()
                 (spinneret:with-html-string
                   (user-interface:to-html
                    (nyxt/mode/annotate::listing mode))))
               (count-substring (needle haystack)
                 (loop for start = 0 then (+ position (length needle))
                       for position = (search needle haystack :start2 start)
                       while position
                       count t))
               (marked (page)
                 (let* ((marker "annotation-group current")
                        (start (search marker page)))
                   (assert-true start)
                   (if start
                       (let ((next (search "annotation-group" page
                                           :start2 (+ start (length marker)))))
                         (subseq page start (or next (length page))))
                       ""))))
        (let ((page (html)))
          (assert-true (search "keep this" page))
          (assert-true (search "other note" page))
          (assert-true (search "passage" page))
          (assert-eq 1 (count-substring "annotation-group current" page))
          (assert-true (search "keep this" (marked page)))
          (assert-false (search "other note" (marked page))))
        (handler-case (setf (buffer window) other-page)
          (error ()))
        (let ((page (html)))
          (assert-true (search "keep this" page))
          (assert-true (search "other note" page))
          (assert-eq 1 (count-substring "annotation-group current" page))
          (assert-true (search "other note" (marked page)))
          (assert-false (search "keep this" (marked page))))
        (setf (url other-page) (quri:uri "https://example.com/kept"))
        (let ((page (html)))
          (assert-true (search "keep this" (marked page)))
          (assert-false (search "other note" (marked page))))))))
