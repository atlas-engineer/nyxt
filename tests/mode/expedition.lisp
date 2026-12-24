;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests)

(define-test toggle-expedition-mode ()
  (let ((buffer (make-instance 'modable-buffer)))
    (assert-true (enable-modes* 'nyxt/mode/expedition:expedition-mode buffer))
    (assert-true (disable-modes* 'nyxt/mode/expedition:expedition-mode buffer))))

(define-class expedition-test-buffer (modable-buffer)
  ((loaded-urls '())))

(eval-when (:compile-toplevel :load-toplevel :execute)
  #+sb-package-locks
  (sb-ext:unlock-package :nyxt))

(defmethod ffi-buffer-load ((buffer expedition-test-buffer) url)
  (push url (loaded-urls buffer))
  buffer)

(eval-when (:compile-toplevel :load-toplevel :execute)
  #+sb-package-locks
  (sb-ext:lock-package :nyxt))

(define-test expedition-next-and-previous-stop-at-ends ()
  (let* ((*browser* (make-instance 'browser))
         (buffer (make-instance 'expedition-test-buffer))
         (urls (mapcar #'quri:uri '("https://example.com/a"
                                    "https://example.com/b"
                                    "https://example.com/c")))
         (mode (enable (make-instance 'nyxt/mode/expedition:expedition-mode
                                      :buffer buffer
                                      :urls urls))))
    (nyxt/mode/expedition:expedition-previous mode)
    (assert-eq 0 (nyxt/mode/expedition:index mode))
    (assert-false (loaded-urls buffer))
    (nyxt/mode/expedition:expedition-next mode)
    (assert-eq 1 (nyxt/mode/expedition:index mode))
    (assert-equality #'quri:uri= (second urls) (first (loaded-urls buffer)))
    (nyxt/mode/expedition:expedition-next mode)
    (assert-eq 2 (nyxt/mode/expedition:index mode))
    (assert-equality #'quri:uri= (third urls) (first (loaded-urls buffer)))
    (nyxt/mode/expedition:expedition-next mode)
    (assert-eq 2 (nyxt/mode/expedition:index mode))
    (assert-equality #'quri:uri= (third urls) (first (loaded-urls buffer)))
    (nyxt/mode/expedition:expedition-previous mode)
    (assert-eq 1 (nyxt/mode/expedition:index mode))
    (assert-equality #'quri:uri= (second urls) (first (loaded-urls buffer)))
    (nyxt/mode/expedition:expedition-previous mode)
    (assert-eq 0 (nyxt/mode/expedition:index mode))
    (nyxt/mode/expedition:expedition-previous mode)
    (assert-eq 0 (nyxt/mode/expedition:index mode))
    (assert-equality #'quri:uri= (first urls) (first (loaded-urls buffer)))))

(define-test toggle-expedition-panel-command ()
  (assert-true (fboundp 'nyxt/mode/expedition:toggle-expedition-panel))
  (assert-true (subtypep 'nyxt/mode/expedition:expedition-panel 'panel-buffer)))

(define-test expedition-row-in-a-panel-opens-the-stop ()
  (let* ((*browser* (make-instance 'browser))
         (panel (make-instance 'panel-buffer :title "Expedition"))
         (page (make-instance 'web-buffer))
         (expedition (make-instance 'nyxt/mode/expedition:expedition-mode
                                    :buffer page
                                    :urls (list (quri:uri "https://example.com/a"))))
         (mode (make-instance 'nyxt/mode/expedition:expedition-listing-mode
                              :buffer panel
                              :expedition expedition))
         (html (spinneret:with-html-string
                 (user-interface:to-html
                  (nyxt/mode/expedition::expedition-row mode 0)))))
    (assert-true (search "https://example.com/a" html))
    (assert-true (search "href=#" html))
    (assert-true (search "open-expedition" html))
    (assert-true (search "current" html))
    (assert-true (search "aria-current=true" html))))

(define-test expedition-panel-follows-the-current-expedition ()
  (let* ((*browser* (make-instance 'browser))
         (alpha (make-instance 'web-buffer))
         (beta (make-instance 'web-buffer))
         (panel (make-instance 'panel-buffer :title "Expedition"))
         (window (make-instance 'window :buffer alpha))
         (urls (mapcar #'quri:uri '("https://example.com/a"
                                    "https://example.com/b"
                                    "https://example.com/c"))))
    (setf (window panel) window)
    (enable (make-instance 'nyxt/mode/expedition:expedition-mode
                           :buffer alpha
                           :urls urls))
    (enable-modes* 'nyxt/mode/expedition:expedition-listing-mode panel)
    (let ((mode (find-mode panel 'nyxt/mode/expedition:expedition-listing-mode))
          (expedition (find-mode alpha 'nyxt/mode/expedition:expedition-mode)))
      (flet ((page ()
               (spinneret:with-html-string
                 (user-interface:to-html
                  (nyxt/mode/expedition::listing mode))))
             (row (index)
               (spinneret:with-html-string
                 (user-interface:to-html
                  (nyxt/mode/expedition::expedition-row mode index)))))
        (assert-true (search "https://example.com/a" (page)))
        (assert-true (search "https://example.com/b" (page)))
        (assert-true (search "https://example.com/c" (page)))
        (assert-true (search "aria-current=true" (page)))
        (setf (nyxt/mode/expedition:index expedition) 1)
        (assert-false (search "aria-current=true" (row 0)))
        (assert-true (search "aria-current=true" (row 1)))
        (setf (slot-value window 'buffer) beta)
        (nyxt/mode/expedition::show-expedition mode)
        (assert-true (search "No expedition" (page)))
        (assert-false (search "https://example.com/a" (page)))))))
