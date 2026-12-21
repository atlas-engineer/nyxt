;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests)

(define-test heading-section-text-stops-at-the-next-heading ()
  (let* ((root (plump:parse "<h1>Intro</h1><p>Welcome to Nyxt.</p>
<h2>Install</h2><p>Download the package.</p><script>secretToken</script><p>Run it.</p>
<div><h3>Linux</h3><p>Use the package manager.</p></div>
<p>Then reboot.</p>
<h2>Usage</h2><p>Open a buffer.</p>"))
         (headings (coerce (clss:ordered-select "h1, h2, h3, h4, h5, h6" root) 'list))
         (texts (loop for (heading . rest) on headings
                      collect (nyxt/mode/document::heading-section-text heading (first rest)))))
    (assert-equal 4 (length texts))
    (assert-equal "Welcome to Nyxt." (first texts))
    (assert-equal "Download the package. Run it." (second texts))
    (assert-equal "Use the package manager. Then reboot." (third texts))
    (assert-equal "Open a buffer." (fourth texts))
    (assert-false (search "secretToken" (second texts)))
    (assert-false (search "reboot" (second texts)))))

(define-test heading-section-text-crosses-wrappers ()
  (let* ((root (plump:parse "<div><h2>Install</h2><p>Download the package.</p></div>
<p>Then reboot.</p><h2>Usage</h2><p>Open a buffer.</p>"))
         (headings (coerce (clss:ordered-select "h1, h2, h3, h4, h5, h6" root) 'list))
         (texts (loop for (heading . rest) on headings
                      collect (nyxt/mode/document::heading-section-text heading (first rest)))))
    (assert-equal "Download the package. Then reboot." (first texts))
    (assert-equal "Open a buffer." (second texts))))

(define-test heading-keywords-describe-that-section ()
  (let* ((root (plump:parse "<h1>Intro</h1><p>Welcome to Nyxt.</p>
<h2>Install</h2><p>Download the package.</p><script>secretToken</script><p>Run it.</p>
<h2>Usage</h2><p>Open a buffer.</p>"))
         (headings (coerce (clss:ordered-select "h1, h2, h3, h4, h5, h6" root) 'list))
         (keywords (nyxt/mode/document::heading-keyword-lists headings))
         (words (lambda (index) (mapcar #'car (elt keywords index)))))
    (assert-equal keywords (nyxt/mode/document::heading-keyword-lists headings))
    (assert-true (member "nyxt" (funcall words 0) :test #'string=))
    (assert-false (member "package" (funcall words 0) :test #'string=))
    (assert-true (member "package" (funcall words 1) :test #'string=))
    (assert-false (search "secret" (format nil "~:{~a~^ ~}" (elt keywords 1))))
    (assert-true (member "buffer" (funcall words 2) :test #'string=))
    (assert-false (member "buffer" (funcall words 1) :test #'string=))))

(define-test outline-indent-steps-by-seventeen ()
  (assert-equal 17 (nyxt/mode/document::outline-indent 1))
  (assert-equal 34 (nyxt/mode/document::outline-indent 2))
  (assert-equal 102 (nyxt/mode/document::outline-indent 6)))

(define-test heading-index-follows-the-page ()
  (assert-false (nyxt/mode/document::heading-index '() 0))
  (assert-equal 0 (nyxt/mode/document::heading-index '(10 100 200) 0))
  (assert-equal 0 (nyxt/mode/document::heading-index '(10 100 200) 10))
  (assert-equal 1 (nyxt/mode/document::heading-index '(10 100 200) 150))
  (assert-equal 2 (nyxt/mode/document::heading-index '(10 100 200) 200))
  (assert-equal 0 (nyxt/mode/document::heading-index '(10 nil 200) 150))
  (assert-equal 2 (nyxt/mode/document::heading-index '(10 nil 200) 250))
  (assert-equal 1 (nyxt/mode/document::heading-index '(10 100 200) 90 :slop 20))
  (assert-equal 2 (nyxt/mode/document::heading-index '(10 100 200) 1175
                                                     :view-height 1000
                                                     :scroll-height 2200))
  (assert-equal 2 (nyxt/mode/document::heading-at-scroll '(10 100 200) 1175 1000 2200)))

(define-test heading-keyword-line-prints-terms ()
  (let ((heading (make-instance 'nyxt/mode/document::heading
                                :keywords '(("package" . 2) ("download" . 1)))))
    (assert-equal "package download"
                  (nyxt/mode/document::heading-keyword-line heading))))

(define-test heading-depth-reads-the-tag ()
  (let* ((root (plump:parse "<h2>Install</h2><p>Download.</p><h6>Notes</h6>"))
         (headings (coerce (clss:ordered-select "h2, h6" root) 'list)))
    (assert-equal 2 (nyxt/mode/document::heading-depth (first headings)))
    (assert-equal 6 (nyxt/mode/document::heading-depth (second headings)))
    (assert-equal 1 (nyxt/mode/document::heading-depth nil))))

(define-test add-outline-panel-command ()
  (assert-true (fboundp 'nyxt/mode/document:add-outline-panel))
  (assert-true (subtypep 'nyxt/mode/document:outline-panel 'panel-buffer)))

(define-test headings-with-current-first-puts-current-first ()
  (let ((headings '(a b c)))
    (assert-eq 'b (first (nyxt/mode/document::headings-with-current-first
                          headings '(150 600 1000 0 100 900))))
    (assert-eq 'c (first (nyxt/mode/document::headings-with-current-first
                          headings '(500 1700 2000 0 100 900))))
    (assert-eq headings (nyxt/mode/document::headings-with-current-first
                         headings nil))))

(define-test toggle-document-mode ()
  (let ((buffer (make-instance 'modable-buffer)))
    (assert-true (enable-modes* 'nyxt/mode/document:document-mode buffer))
    (assert-true (disable-modes* 'nyxt/mode/document:document-mode buffer))))

(define-test document-mode-reinstalls-mailto-handler ()
  (let* ((*browser* (make-instance 'browser))
         (buffer (make-instance 'web-buffer))
         (mode (find-mode buffer 'nyxt/mode/document:document-mode)))
    (assert-true (nyxt/mode/document::mailto-handler mode))
    (disable-modes* 'nyxt/mode/document:document-mode buffer)
    (assert-false (nyxt/mode/document::mailto-handler mode))
    (enable-modes* 'nyxt/mode/document:document-mode buffer)
    (assert-true (nyxt/mode/document::mailto-handler
                  (find-mode buffer 'nyxt/mode/document:document-mode)))))
