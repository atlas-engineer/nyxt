;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests)

(defun with-isolated-configuration (run-test)
  "Restore the configuration hooks that `clean-configuration' clears."
  (let ((saved-hooks
          (loop for class in (sym:package-classes* (nyxt::nyxt-packages))
                when (nyxt::user-class-p class)
                  collect (let ((hook (nyxt::customize-hook class)))
                            (cons hook (copy-alist (hooks:handlers-alist hook)))))))
    (unwind-protect
         (progn
           (setf (hooks:handlers-alist (nyxt::customize-hook (find-class 'browser))) nil)
           (funcall run-test))
      (loop for (hook . handlers) in saved-hooks
            do (setf (hooks:handlers-alist hook) handlers)))))

(define-test simple-configuration (:contexts #'with-isolated-configuration)
  (let ((test-url (quri:uri "about:blank")))
    (nyxt:define-configuration nyxt:browser
      ((nyxt:default-new-buffer-url test-url)))
    (assert-equality #'quri:uri=
                     test-url
                     (nyxt:default-new-buffer-url (make-instance 'browser)))
    (nyxt:clean-configuration)
    (assert-equality #'quri:uri=
                     (quri:uri (nyxt-url 'new))
                     (nyxt:default-new-buffer-url (make-instance 'browser)))))

(define-test overwritten-configuration (:contexts #'with-isolated-configuration)
  (let ((test-first-url (quri:uri "https://example.com/first"))
        (test-second-url (quri:uri "https://example.com/second")))
    (nyxt:define-configuration nyxt:browser
      ((nyxt:default-new-buffer-url test-first-url)))
    (nyxt:define-configuration nyxt:browser
      ((nyxt:default-new-buffer-url test-second-url)))
    (assert-equality #'quri:uri=
                     test-second-url
                     (nyxt:default-new-buffer-url (make-instance 'browser)))))

(define-test slot-default (:contexts #'with-isolated-configuration)
  (let ((test-url (quri:uri "about:blank")))
    (nyxt:define-configuration nyxt:browser
      ((nyxt:default-new-buffer-url test-url)))
    (assert-equality #'quri:uri=
                     test-url
                     (nyxt:default-new-buffer-url (make-instance 'browser)))
    (nyxt:clean-configuration)
    (nyxt:define-configuration nyxt:browser
      ((nyxt:default-new-buffer-url nyxt:%slot-default%)))
    (assert-equality #'quri:uri=
                     (quri:uri (nyxt-url 'new))
                     (nyxt:default-new-buffer-url (make-instance 'browser)))))

(define-test test-slot-value (:contexts #'with-isolated-configuration)
  (nyxt:define-configuration nyxt:browser
    ((nyxt:before-exit-hook (hooks:add-hook nyxt:%slot-value%
                                            (make-instance 'hooks:handler
                                                           :fn (lambda () (print 'dummy1))
                                                           :name 'dummy1)))))
  (nyxt:define-configuration nyxt:browser
    ((nyxt:before-exit-hook (hooks:add-hook nyxt:%slot-value%
                                            (make-instance 'hooks:handler
                                                           :fn (lambda () (print 'dummy2))
                                                           :name 'dummy2)))))
  (assert-eql 2
              (length (hooks:handlers (nyxt:before-exit-hook (make-instance 'browser))))))
