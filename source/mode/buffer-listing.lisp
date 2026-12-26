;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(nyxt:define-package :nyxt/mode/buffer-listing
  (:documentation "Package for `buffer-listing-mode', mode for buffer listing."))
(in-package :nyxt/mode/buffer-listing)

(-> shown-buffer (buffer) (maybe buffer))
(defun shown-buffer (listing-buffer)
  "Return the buffer shown in the window LISTING-BUFFER belongs to.
A panel belongs to the window it is attached to. Any other buffer belongs to
the window that shows it."
  (when-let ((window (and listing-buffer (window listing-buffer))))
    (let ((current (buffer window)))
      (when (and current (not (dead-buffer-p current)))
        current))))

(-> buffer-stamp (buffer buffer) list)
(defun buffer-stamp (buffer listing-buffer)
  "Return the parts of BUFFER the list shows.
Includes whether BUFFER is the one shown in LISTING-BUFFER's window."
  (list (title buffer)
        (render-url (url buffer))
        (eq buffer (shown-buffer listing-buffer))
        (unless (panel-buffer-p listing-buffer)
          (when-let ((history (find-mode buffer 'nyxt/mode/history:history-mode)))
            (nyxt/mode/history:viewport-revision history)))))

(defun show-buffer-history-preview ()
  (ps:ps
    (let ((preview (nyxt/ps:qs document "#buffer-history-preview"))
          (tile (ps:@ event current-target)))
      (when preview
        (let* ((image (nyxt/ps:qs preview "img"))
               (rect (ps:chain tile (get-bounding-client-rect)))
               (mouse-p (string= (ps:@ event type) "mouseenter"))
               (x (if mouse-p (ps:@ event client-x) (ps:@ rect left)))
               (y (if mouse-p (ps:@ event client-y) (ps:@ rect bottom))))
          (flet ((near-pointer (point size limit)
                   (ps:chain |Math| (max 8 (if (<= (+ point 8 size) (- limit 8))
                                              (+ point 8)
                                              (- point 8 size))))))
            (let ((place-preview
                    (lambda ()
                      (unless (ps:@ preview hidden)
                        (setf (ps:@ preview style left)
                              (+ (near-pointer x (ps:@ preview offset-width)
                                               (ps:@ document document-element client-width)) "px")
                              (ps:@ preview style top)
                              (+ (near-pointer y (ps:@ preview offset-height)
                                               (ps:@ document document-element client-height)) "px"))))))
              (setf (ps:@ image onload) place-preview
                    (ps:@ image src) (ps:@ (nyxt/ps:qs tile "img") src)
                    (ps:@ (nyxt/ps:qs preview "span") text-content)
                    (ps:chain tile (get-attribute "aria-label"))
                    (ps:@ preview hidden) ps:false)
              (funcall place-preview))))))))

(ps:defpsmacro hide-buffer-history-preview ()
  `(let ((preview (nyxt/ps:qs document "#buffer-history-preview")))
     (when preview
       (setf (ps:@ preview hidden) t))))

(defun buffer-history-strip (buffer listing-buffer)
  "Draw up to three saved viewports of BUFFER, newest on the right."
  (let* ((slots 3)
         (history (find-mode buffer 'nyxt/mode/history:history-mode))
         (snapshots (when history (nyxt/mode/history:viewport-history history slots))))
    (make-instance
     'user-interface:element
     :id (format nil "buffer-history-~d" (id buffer))
     :html-class "buffer-history-strip"
     :attributes '(:aria-label "Buffer history")
     :raw (spinneret:with-html-string
            (loop repeat slots
                  for (visit . bytes) = (pop snapshots)
                  do (spinneret:with-html
                       (if bytes
                           (let ((entry visit))
                             (:button :class "buffer-history-thumbnail"
                                      :type "button"
                                      :aria-label (render-url (url entry))
                                      :attrs (list :onmouseenter (show-buffer-history-preview)
                                                   :onmouseleave
                                                   (ps:ps (hide-buffer-history-preview)))
                                      :onfocus (show-buffer-history-preview)
                                      :onblur (ps:ps (hide-buffer-history-preview))
                                      :onclick (ps:ps
                                                 (nyxt/ps:lisp-eval
                                                  (:title "open-buffer-history-visit"
                                                   :buffer listing-buffer)
                                                  (when-let ((window (window listing-buffer)))
                                                    (nyxt/mode/history:reopen-buffer-visit
                                                     buffer entry window))))
                               (:img :alt "" :loading "lazy"
                                     :src (nyxt/mode/history:viewport-snapshot-url bytes))))
                           (:figure :class "buffer-history-thumbnail placeholder"
                                    :aria-hidden "true"))))))))

(-> buffer-row (buffer buffer) t)
(defun buffer-row (buffer listing-buffer)
  "Return a row for BUFFER: its title, its address, and a close control.
The row of the buffer shown in LISTING-BUFFER's window is marked current."
  (let* ((url (render-url (url buffer)))
         (title (title buffer))
         (heading (if (str:emptyp title) url title))
         (detail (unless (string= heading url)
                   url))
         (current-p (eq buffer (shown-buffer listing-buffer))))
    (make-instance
     'user-interface:element
     :tag :li
     :html-class (when current-p "current")
     :attributes (when current-p '(:aria-current "true"))
     :children
     (append
      (unless (panel-buffer-p listing-buffer)
        (list (buffer-history-strip buffer listing-buffer)))
      (list (make-instance 'user-interface:element
                          :tag :a
                          :title (or detail heading)
                          :attributes '(:href "#")
                          :action (ps:ps
                                    (ps:chain event (prevent-default))
                                    (nyxt/ps:lisp-eval
                                     (:title "switch-buffer"
                                      :buffer listing-buffer)
                                     (set-current-buffer buffer))
                                    nil)
                          :children
                          (list (make-instance 'user-interface:element
                                               :tag :span
                                               :text heading)
                                (make-instance 'user-interface:element
                                               :tag :span
                                               :text (or detail ""))))
           (make-instance 'user-interface:button
                          :html-class "close"
                          :alt-text "Close"
                          :text "×"
                          :attributes '(:type "button")
                          :action (ps:ps
                                    (nyxt/ps:lisp-eval
                                     (:title "close-buffer"
                                      :buffer listing-buffer)
                                     (delete-buffer :buffers buffer)))))))))

(define-class buffer-listing-element (user-interface:dynamic-element)
  ()
  (:documentation "A buffer list that updates saved viewports only on an internal page."))

(defmethod user-interface:update ((element buffer-listing-element))
  (let ((buffer (user-interface:buffer element)))
    (if (panel-buffer-p buffer)
        (call-next-method)
        (ps-eval :buffer buffer :async t
          (let ((node (ps:chain document (get-element-by-id
                                          (ps:lisp (user-interface:id element))))))
            (when (and node (string= (ps:@ location protocol) "nyxt:"))
              (setf (ps:@ node |outerHTML|)
                    (ps:lisp (spinneret:with-html-string
                               (user-interface:to-html element))))
              (hide-buffer-history-preview)))))))

(define-mode buffer-listing-mode ()
  "Mode for buffer-listing.
Hosts `list-buffers' page."
  ((listing
    (make-instance 'buffer-listing-element
                   :tag :p
                   :html-class "empty"
                   :text "No buffers.")
    :export nil
    :documentation "The list shown on `list-buffers'.
A `user-interface:dynamic-element'."))
  (:toggler-command-p nil))

(-> render-buffers (buffer-listing-mode) t)
(defun render-buffers (mode)
  "Show the buffers in MODE, oldest first.
The list element keeps a row it has already built."
  (let ((listing-buffer (buffer mode))
        (element (listing mode)))
    (when (and *browser* listing-buffer (not (dead-buffer-p listing-buffer)))
      (user-interface:batch (element)
        (setf (user-interface:items element) (reverse (buffer-list)))
        (if (plusp (length (user-interface:items element)))
            (setf (user-interface:tag element) :ul
                  (user-interface:html-class element) (if (panel-buffer-p listing-buffer)
                                                         "list"
                                                         "list with-buffer-history")
                  (user-interface:text element) nil)
            (setf (user-interface:tag element) :p
                  (user-interface:html-class element) "empty"
                  (user-interface:text element) "No buffers."))))))

(defmethod enable ((mode buffer-listing-mode) &key)
  "Keep MODE's list in step with the buffers.
The handlers are the ones `status-buffer' uses for its tabs."
  (setf (user-interface:template (listing mode))
        (lambda (buffer)
          (buffer-row buffer (buffer mode))))
  (setf (user-interface:item-key (listing mode))
        (lambda (buffer)
          (buffer-stamp buffer (buffer mode))))
  (define-setf-handler document-buffer url mode
    (lambda (_)
      (declare (ignore _))
      (render-buffers mode)))
  (define-setf-handler document-buffer title mode
    (lambda (_)
      (declare (ignore _))
      (render-buffers mode)))
  (define-setf-handler browser buffers mode
    (lambda (_)
      (declare (ignore _))
      (render-buffers mode)))
  (define-setf-handler window buffer mode
    (lambda (window)
      (when-let ((listing-buffer (buffer mode)))
        (when (eq window (window listing-buffer))
          (render-buffers mode)))))
  (unless (panel-buffer-p (buffer mode))
    (define-setf-handler nyxt/mode/history:history-mode nyxt/mode/history:viewport-revision mode
      (lambda (_)
        (declare (ignore _))
        (render-buffers mode))))
  (render-buffers mode))

(defmethod disable ((mode buffer-listing-mode) &key)
  (user-interface:disconnect (listing mode)))

(define-internal-page-command-global list-buffers ()
    (listing-buffer "*Buffers*" 'nyxt/mode/buffer-listing:buffer-listing-mode)
  "Show all buffers."
  ;; This page is rendered before its own title is stored on the buffer.
  (when (or (str:emptyp (title listing-buffer))
            (string= (title listing-buffer) (render-url (url listing-buffer))))
    (setf (title listing-buffer) "*Buffers*"))
  (let ((listing (listing (find-mode listing-buffer 'buffer-listing-mode))))
    (user-interface:connect listing listing-buffer)
    (spinneret:with-html-string
      (:nstyle
        '("ul.list > li > a"
          :padding-right "62px")
        `("ul.list:not(.with-buffer-history) > li:hover > a, ul.with-buffer-history > li:hover"
          :background-color ,theme:background-color-)
        '("ul.list > li:hover > a, ul.list > li.current > a"
          :opacity "1")
        '("ul.list > li:hover::after"
          :background-color "transparent")
        '("ul.list > li:has(+ li:hover)::after"
          :background-color "transparent")
        `("ul.list:not(.with-buffer-history) > li.current > a, ul.with-buffer-history > li.current"
          :background-color ,(panel-bar-background theme:theme)
          :backdrop-filter "saturate(180%) blur(20px)"
          :-webkit-backdrop-filter "saturate(180%) blur(20px)")
        '("ul.list > li.current > a span:first-of-type"
          :font-weight "600")
        '("ul.list > li.current::after"
          :background-color "transparent")
        '("ul.list > li:has(+ li.current)::after"
          :background-color "transparent")
        `("ul.list button.close"
          :position "absolute"
          :z-index "1"
          :top "13px"
          :right "17px"
          :display "flex"
          :align-items "center"
          :justify-content "center"
          :box-sizing "border-box"
          :width "28px"
          :height "28px"
          :margin "0"
          :padding "0"
          :border "none"
          :border-radius "14px"
          :appearance "none"
          :background-color "transparent"
          :color ,theme:primary-color
          :font-size "17px"
          :line-height "17px"
          :cursor "pointer"
          :opacity "0"
          :transition "opacity 120ms ease, background-color 120ms ease")
        '("ul.list > li:hover > button.close, ul.list button.close:focus-visible"
          :opacity "1")
        `("ul.list button.close:hover"
          :background-color ,theme:background-color
          :color ,theme:on-background-color)
        `("ul.list button.close:focus-visible"
          :outline "2px solid"
          :outline-color ,theme:action-color
          :outline-offset "2px")
        `("p.empty"
          :margin "0"
          :font-size "17px"
          :line-height "24px"
          :color ,theme:primary-color))
      (render-menu 'buffer-listing-mode listing-buffer)
      (:h1 "Buffers")
      (user-interface:to-html listing)
      (unless (panel-buffer-p listing-buffer)
        (:nstyle
          '("ul.with-buffer-history"
            :margin-left "-7px")
          '("ul.with-buffer-history > li"
            :display "grid"
            :grid-template-columns "min(267px, 45%) minmax(0, 1fr)"
            :align-items "center"
            :border-radius "7px")
          '("ul.with-buffer-history > li > a:hover"
            :background-color "transparent")
          '(".buffer-history-strip"
            :display "grid"
            :grid-template-columns "repeat(3, minmax(0, 1fr))"
            :direction "rtl"
            :gap "7px"
            :padding-left "7px"
            :min-width "0")
          `(".buffer-history-thumbnail"
            :margin "0"
            :box-sizing "border-box"
            :height "44px"
            :border "1px solid" ,theme:background-color-
            :overflow "hidden"
            :border-radius "4px")
          `(".buffer-history-thumbnail.placeholder"
            :border "1px dashed" ,(format nil "color-mix(in srgb, ~a 25%, transparent)"
                                           theme:on-background-color))
          '("button.buffer-history-thumbnail"
            :cursor "pointer")
          '(".buffer-history-thumbnail img"
            :display "block"
            :width "100%"
            :height "100%"
            :object-fit "cover")
          `(".buffer-history-thumbnail:focus-visible"
            :outline "2px solid"
            :outline-color ,theme:action-color
            :outline-offset "-2px")
          `("#buffer-history-preview"
            :position "fixed"
            :z-index "2"
            :width "480px"
            :max-width "calc(100% - 34px)"
            :box-sizing "border-box"
            :padding "7px"
            :border-radius "7px"
            :background-color ,theme:background-color
            :box-shadow "0 7px 24px #0005"
            :pointer-events "none")
          '("#buffer-history-preview img"
            :display "block"
            :width "100%"
            :max-height "min(360px, 42vh)"
            :object-fit "contain")
          `("#buffer-history-preview span"
            :display "block"
            :padding "7px 4px 0"
            :font-size "11px"
            :line-height "14px"
            :text-align "center"
            :overflow-wrap "anywhere"
            :color ,theme:primary-color))
        (:div :id "buffer-history-preview" :hidden t
          (:img :alt "")
          (:span))))))

(define-buffer-panel buffer-listing-panel (:title "Buffers")
  "Panel that lists the open buffers."
  (ffi-buffer-load panel (quri:uri (nyxt-url 'list-buffers))))
