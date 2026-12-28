;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests)

(define-test toggle-history-mode ()
  (let ((buffer (make-instance 'modable-buffer)))
    (assert-true (enable-modes* 'nyxt/mode/history:history-mode buffer))
    (assert-true (disable-modes* 'nyxt/mode/history:history-mode buffer))))

(define-test history-blocklist-and-record ()
  (let* ((*browser* (make-instance 'browser
                                   :history-file
                                   (make-instance 'history-file
                                                  :profile (make-instance 'files:virtual-profile))))
         (*load-viewport-receiver* nil)
         (buffer (make-instance 'web-buffer)))
    (enable-modes* 'nyxt/mode/history:history-mode buffer)
    (let ((mode (find-mode buffer 'nyxt/mode/history:history-mode)))
      (setf (nyxt/mode/history:history-blocklist mode)
            '("https://blocked.example"))
      (assert-true (nyxt/mode/history:blocked-p
                    (quri:uri "https://blocked.example/x") mode))
      (assert-false (nyxt/mode/history:blocked-p
                     (quri:uri "https://ok.example") mode))
      (on-signal-load-finished mode (quri:uri "https://blocked.example/x") "No")
      (assert-false *load-viewport-receiver*)
      (on-signal-load-finished mode (quri:uri "https://ok.example") "OK")
      (assert-eq 1 (length (history-vector *browser*)))
      (assert-string= "OK" (title (aref (history-vector *browser*) 0)))
      (assert-eq 1 (length (nyxt/mode/history:visits mode)))
      (let* ((visit (aref (nyxt/mode/history:visits mode) 0))
             (entry (aref (history-vector *browser*) 0))
             (receive *load-viewport-receiver*)
             (bytes #(17 29 43)))
        (assert-eq entry (nyxt/mode/history:visit-entry visit))
        (assert-false (nyxt/mode/history:viewport-snapshot visit))
        (on-signal-load-finished mode (url visit) "Reloaded")
        (let ((next-visit (aref (nyxt/mode/history:visits mode) 1)))
          (funcall receive bytes)
          (assert-false (nyxt/mode/history:viewport-snapshot next-visit))
          (assert-eq bytes (nyxt/mode/history:viewport-snapshot visit))
          (assert-equal (list next-visit) (nyxt/mode/history:buffer-visits buffer 1))
          (assert-equal (list visit)
                        (nyxt/mode/history:buffer-visits buffer 1 :with-viewport-p t))
          (funcall *load-viewport-receiver* #(23 59))
          (assert-eql 2 (nyxt/mode/history:viewport-revision mode))
          (assert-equal (list next-visit)
                        (nyxt/mode/history:buffer-visits buffer 1 :with-viewport-p t))
          (assert-equal (list next-visit visit)
                        (nyxt/mode/history:buffer-visits buffer 2 :with-viewport-p t))
          (assert-eq bytes (nyxt/mode/history:viewport-snapshot visit)))))))

(define-test snapshot-urls-address-exact-bytes ()
  (let* ((callback (first (gethash "nyxt-viewport" nyxt::*schemes*)))
         (old (vector 15 27))
         (new (vector 34 68))
         (old-url (nyxt/mode/history:viewport-snapshot-url old))
         (new-url (nyxt/mode/history:viewport-snapshot-url new)))
    (assert-string= old-url (nyxt/mode/history:viewport-snapshot-url old))
    (assert-false (string= old-url new-url))
    (assert-eq old (funcall callback old-url))
    (assert-eq new (funcall callback new-url))
    (assert-eql 404 (nth-value 2 (funcall callback (concatenate 'string old-url "/7"))))
    (assert-eql 404 (nth-value 2 (funcall callback (concatenate 'string old-url "?length=2"))))))

(define-test nosave-buffer-omits-global-history ()
  (let* ((*browser* (make-instance 'browser
                                   :history-file
                                   (make-instance 'history-file
                                                  :profile (make-instance 'files:virtual-profile))))
         (buffer (make-instance 'nosave-buffer))
         (web (make-instance 'web-buffer)))
    (assert-false (find 'nyxt/mode/history:history-mode (default-modes buffer)))
    (assert-false (find-mode buffer 'nyxt/mode/history:history-mode))
    (assert-true (find 'nyxt/mode/history:history-mode (default-modes web)))
    (assert-eq 0 (length (history-vector *browser*)))))

(defun history-binding (keyscheme keyspec)
  (let ((mode (make-instance 'nyxt/mode/document:document-mode
                             :buffer (make-instance 'modable-buffer))))
    (keymaps:lookup-key keyspec
                        (keymaps:get-keymap keyscheme
                                            (keyscheme-map mode)))))

(define-test list-history-follows-the-browser ()
  (let* ((*browser* (make-instance 'browser
                                   :history-file
                                   (make-instance 'history-file
                                                  :profile (make-instance 'files:virtual-profile))))
         (buffer (make-instance 'web-buffer)))
    (enable-modes* 'nyxt/mode/history:history-mode buffer)
    (enable-modes* 'nyxt/mode/history:history-listing-mode buffer)
    (let ((history (find-mode buffer 'nyxt/mode/history:history-mode))
          (mode (find-mode buffer 'nyxt/mode/history:history-listing-mode)))
      (flet ((page ()
               (spinneret:with-html-string
                 (user-interface:to-html
                  (nyxt/mode/history::listing mode)))))
        (assert-eq :p (user-interface:tag (nyxt/mode/history::listing mode)))
        (assert-true (search "No history" (page)))
        (nyxt/mode/history::add-url-to-history
         (quri:uri "https://example.com/a") history :title "Alpha")
        (assert-eq :ul (user-interface:tag (nyxt/mode/history::listing mode)))
        (assert-true (search "Alpha" (page)))
        (assert-true (search "https://example.com/a" (page)))
        (nyxt::buffer-delete (id buffer))
        (nyxt/mode/history::add-url-to-history
         (quri:uri "https://example.com/b") history :title "Gamma")
        (assert-false (search "Gamma" (page)))))))

(define-test history-row-in-a-panel-opens-the-page ()
  (let* ((*browser* (make-instance 'browser))
         (entry (make-instance 'history-entry
                               :url "https://example.com/a"
                               :title "Alpha"))
         (panel (make-instance 'panel-buffer))
         (page (make-instance 'web-buffer))
         (panel-html (spinneret:with-html-string
                       (user-interface:to-html
                        (nyxt/mode/history::history-row entry panel))))
         (page-html (spinneret:with-html-string
                      (user-interface:to-html
                       (nyxt/mode/history::history-row entry page)))))
    (assert-true (search "Alpha" panel-html))
    (assert-true (search "href=#" panel-html))
    (assert-true (search "open-history" panel-html))
    (assert-true (search "href=\"https://example.com/a\"" page-html))
    (assert-false (search "open-history" page-html))
    (assert-true (fboundp 'nyxt/mode/history:toggle-history-panel))))

(define-test buffer-history-panel-follows-the-current-buffer ()
  (let* ((nyxt::*setf-handlers* (sera:dict))
         (*browser* (make-instance 'browser
                                   :history-file
                                   (make-instance 'history-file
                                                  :profile (make-instance 'files:virtual-profile))))
         (alpha (make-instance 'web-buffer))
         (beta (make-instance 'web-buffer))
         (panel (make-instance 'panel-buffer :title "Buffer history"))
         (window (make-instance 'window :buffer alpha)))
    (setf (window panel) window)
    (enable-modes* 'nyxt/mode/history:history-mode alpha)
    (enable-modes* 'nyxt/mode/history:history-mode beta)
    (enable-modes* 'nyxt/mode/history:buffer-history-listing-mode panel)
    (let ((alpha-history (find-mode alpha 'nyxt/mode/history:history-mode))
          (beta-history (find-mode beta 'nyxt/mode/history:history-mode))
          (mode (find-mode panel 'nyxt/mode/history:buffer-history-listing-mode)))
      (flet ((page ()
               (spinneret:with-html-string
                 (user-interface:to-html
                  (nyxt/mode/history::listing mode)))))
        (assert-eq :p (user-interface:tag (nyxt/mode/history::listing mode)))
        (assert-true (search "No history" (page)))
        (nyxt/mode/history::add-url-to-history
         (quri:uri "https://alpha.example/a") alpha-history :title "Alpha")
        (nyxt/mode/history::add-url-to-history
         (quri:uri "https://beta.example/b") beta-history :title "Beta")
        (assert-true (search "Alpha" (page)))
        (assert-false (search "Beta" (page)))
        (assert-eq 2 (length (history-vector *browser*)))
        (setf (buffer window) beta)
        (assert-true (search "Beta" (page)))
        (assert-false (search "Alpha" (page)))
        (nyxt/mode/history::add-url-to-history
         (quri:uri "https://beta.example/c") beta-history :title "Beta two")
        (assert-true (search "Beta two" (page)))
        (nyxt/mode/history::add-url-to-history
         (quri:uri "https://alpha.example/d") alpha-history :title "Alpha two")
        (assert-false (search "Alpha two" (page)))))
    (assert-true (fboundp 'nyxt/mode/history:toggle-buffer-history-panel))))

(define-test buffers-history-sources-stay-per-buffer ()
  (let* ((nyxt::*setf-handlers* (sera:dict))
         (*browser* (make-instance 'browser
                                   :history-file
                                   (make-instance 'history-file
                                                  :profile (make-instance 'files:virtual-profile))))
         (alpha (make-instance 'web-buffer
                               :title "Alpha"
                               :url (quri:uri "https://example.com/a")))
         (beta (make-instance 'web-buffer
                              :title "Alpha"
                              :url (quri:uri "https://example.com/b")))
         (alpha-history (progn
                          (enable-modes* 'nyxt/mode/history:history-mode alpha)
                          (find-mode alpha 'nyxt/mode/history:history-mode)))
         (beta-history (progn
                         (enable-modes* 'nyxt/mode/history:history-mode beta)
                         (find-mode beta 'nyxt/mode/history:history-mode))))
    (nyxt/mode/history::add-url-to-history
     (quri:uri "https://example.com/a") alpha-history :title "Alpha")
    (nyxt/mode/history::add-url-to-history
     (quri:uri "https://example.com/b") beta-history :title "Beta")
    (let ((visits (nyxt/mode/history:visits alpha-history)))
      (loop for index from 1 to 101
            do (vector-push-extend
                (make-instance 'nyxt/mode/history:history-visit
                               :visit-entry (make-instance 'history-entry
                                                           :title (write-to-string index)))
                visits))
      (destructuring-bind (alpha-source beta-source)
          (nyxt/mode/history::history-sources (list alpha beta) #'cons)
        (let ((entries (prompter:constructor alpha-source)))
          (assert-eql 100 (length entries))
          (assert-eq (aref visits 2) (alex:lastcar entries))
          (assert-eq (aref visits 101) (first entries)))
        (assert-string= "Alpha - https://example.com/a" (prompter:name alpha-source))
        (assert-string= "Alpha - https://example.com/b" (prompter:name beta-source))
        (loop for source in (list alpha-source beta-source)
              for owner in (list alpha beta)
              for visit = (first (prompter:constructor source))
              do (assert-eq owner (buffer source))
                 (assert-equal (cons owner visit)
                               (funcall (first (prompter:actions-on-current-suggestion source))
                                        visit))
                 (assert-equal (list (cons owner visit))
                               (funcall (prompter:default-action-on-return source)
                                        (list visit))))))))

(define-test jump-to-buffer-history-bindings ()
  (let ((buffer (make-instance 'web-buffer)))
    (enable-modes* '(base-mode nyxt/mode/document:document-mode nyxt/mode/history:history-mode)
                   buffer)
    (loop for (scheme key) in (list (list keyscheme:default "C-H")
                                    (list keyscheme:cua "C-H")
                                    (list keyscheme:emacs "M-b")
                                    (list keyscheme:vi-normal "M-H")
                                    (list keyscheme:vi-insert "C-H"))
          do (setf (keyscheme buffer) scheme)
             (assert-eq 'nyxt/mode/history:jump-to-buffer-history
                        (keymaps:lookup-key key (current-keymaps buffer))))))

(define-test history-mode-keyscheme-bindings ()
  (assert-eq 'nyxt/mode/history:history-backwards
             (history-binding keyscheme:default "M-left"))
  (assert-eq 'nyxt/mode/history:history-forwards
             (history-binding keyscheme:default "M-right"))
  (assert-eq 'nyxt/mode/history:history-backwards
             (history-binding keyscheme:default "M-["))
  (assert-eq 'nyxt/mode/history:history-forwards
             (history-binding keyscheme:default "M-]"))
  (assert-eq 'nyxt/mode/history:history-backwards
             (history-binding keyscheme:emacs "C-b"))
  (assert-eq 'nyxt/mode/history:history-forwards
             (history-binding keyscheme:emacs "C-f"))
  (assert-eq 'nyxt/mode/history:history-backwards
             (history-binding keyscheme:vi-normal "H"))
  (assert-eq 'nyxt/mode/history:history-forwards
             (history-binding keyscheme:vi-normal "L")))
