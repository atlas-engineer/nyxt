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

(defvar *listing-actions* nil)
(defvar *previous-listing-actions* nil)

(defun listing-action (listing-buffer key title callback)
  "Register CALLBACK for this view, keeping the URL of an unchanged action."
  (let ((id (or (gethash key *previous-listing-actions*)
                (princ-to-string (new-id)))))
    (setf (gethash key *listing-actions*) id)
    (ps:ps
      (nyxt/ps:lisp-eval (:id id :title title :buffer listing-buffer)
        (lambda () (funcall callback))))))

(defun discard-listing-actions (listing-buffer previous current)
  (when (plusp (hash-table-count previous))
    (let ((callbacks (nyxt::lisp-url-callbacks listing-buffer)))
      (sera:synchronized (callbacks)
        (maphash (lambda (key id)
                   (unless (gethash key current)
                     (remhash id callbacks)))
                 previous)))))

(defun buffer-action (listing-buffer buffer action)
  (listing-action listing-buffer (list action buffer)
                  (ecase action (:open "switch-buffer") (:close "close-buffer"))
                  (lambda ()
                    (unless (dead-buffer-p buffer)
                      (ecase action
                        (:open (when-let ((window (window listing-buffer)))
                                 (ffi-window-set-buffer window buffer :focus t)))
                        (:close (delete-buffer :buffers buffer)))))))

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
                                      :onclick (listing-action
                                                listing-buffer (list :visit buffer entry)
                                                "open-buffer-history-visit"
                                                (lambda ()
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
                          :action (uiop:strcat
                                   (ps:ps (ps:chain event (prevent-default)))
                                   (buffer-action listing-buffer buffer :open))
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
                          :action (buffer-action listing-buffer buffer :close)))))))

(define-class buffer-listing-element (user-interface:element)
  ()
  (:documentation "A buffer list that updates saved viewports only on an internal page."))

(defmethod user-interface:update ((element buffer-listing-element))
  (let ((buffer (user-interface:buffer element)))
    (if (panel-buffer-p buffer)
        (call-next-method)
        (ps-eval :buffer buffer :async t
          (let ((node (ps:chain document (get-element-by-id
                                          (ps:lisp (user-interface:id element))))))
            (when (and node (string= (ps:@ location protocol) "nyxt:")
                       (string= (ps:@ node dataset view)
                                (ps:lisp (getf (user-interface:attributes element) :data-view))))
              (let ((focused (and (ps:@ document active-element)
                                  (ps:@ document active-element id))))
                (setf (ps:@ node |outerHTML|)
                      (ps:lisp (spinneret:with-html-string
                                 (user-interface:to-html element))))
                (let ((button (ps:chain document (get-element-by-id focused))))
                  (when button
                    (ps:chain button (focus (ps:create prevent-scroll t)))))
                (hide-buffer-history-preview))))))))

(defvar *buffers-grid-keyscheme-map*
  (define-keyscheme-map "buffer-listing-grid" ()
    keyscheme:default
    (list "left" 'buffer-grid-left
          "right" 'buffer-grid-right
          "up" 'buffer-grid-up
          "down" 'buffer-grid-down
          "return" 'buffer-grid-open)
    keyscheme:vi-insert
    (list "left" 'buffer-grid-left
          "right" 'buffer-grid-right
          "up" 'buffer-grid-up
          "down" 'buffer-grid-down
          "return" 'buffer-grid-open)))

(define-mode buffer-listing-mode ()
  "Mode for buffer-listing.
Hosts `list-buffers' page."
  ((listing
    (make-instance 'buffer-listing-element
                   :id "nyxt-buffers-content"
                   :tag :p
                   :html-class "empty"
                   :text "No buffers.")
    :export nil
    :documentation "The list or grid shown on `list-buffers'.")
   (listing-actions (make-hash-table :test 'equal) :export nil)
   (listing-lock (bt:make-lock "List Buffers") :export nil)
   (view
    :list
    :type (member :list :grid)
    :documentation "Whether `list-buffers' shows the list or the snapshot grid.")
   (selected-buffer
    nil
    :documentation "The buffer currently selected in the grid view."))
  (:toggler-command-p nil))

(defmethod keyscheme-map :around ((mode buffer-listing-mode))
  (if (eq (view mode) :grid)
      *buffers-grid-keyscheme-map*
      (call-next-method)))

(-> render-buffers (buffer-listing-mode) t)
(defun render-buffers (mode)
  "Show the buffers in MODE, oldest first."
  (let ((listing-buffer (buffer mode))
        (element (listing mode)))
    (when (and *browser* listing-buffer (not (dead-buffer-p listing-buffer)))
      (bt:with-lock-held ((listing-lock mode))
        (let ((buffers (listing-buffers))
              (*previous-listing-actions* (listing-actions mode))
              (*listing-actions* (make-hash-table :test 'equal)))
          (user-interface:batch (element)
            (setf (user-interface:attributes element)
                  (list :data-view (if (eq (view mode) :grid) "grid" "list")))
            (cond
              ((eq (view mode) :grid)
               (setf (user-interface:tag element) :div
                     (user-interface:html-class element) "buffer-grid"
                     (user-interface:children element) nil
                     (user-interface:raw element) (buffer-grid-cards-html mode buffers)))
              (buffers
               (setf (user-interface:tag element) :ul
                     (user-interface:html-class element) (if (panel-buffer-p listing-buffer)
                                                            "list"
                                                            "list with-buffer-history")
                     (user-interface:raw element) nil
                     (user-interface:children element)
                     (mapcar (lambda (buffer) (buffer-row buffer listing-buffer)) buffers)))
              (t
               (setf (user-interface:tag element) :p
                     (user-interface:html-class element) "empty"
                     (user-interface:children element) nil
                     (user-interface:raw element) nil))))
          (discard-listing-actions listing-buffer *previous-listing-actions* *listing-actions*)
          (setf (listing-actions mode) *listing-actions*))))))

(defmethod enable ((mode buffer-listing-mode) &key)
  "Keep MODE's list in step with the buffers.
The handlers are the ones `status-buffer' uses for its tabs."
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
        (render-buffers mode)))
    (define-setf-handler web-buffer visible-snapshot mode
      (lambda (_)
        (declare (ignore _))
        (when (eq (view mode) :grid)
          (render-buffers mode)))))
  (render-buffers mode))

(defmethod disable ((mode buffer-listing-mode) &key)
  (bt:with-lock-held ((listing-lock mode))
    (user-interface:disconnect (listing mode))
    (when-let ((buffer (buffer mode)))
      (let ((empty (make-hash-table :test 'equal)))
        (discard-listing-actions buffer (listing-actions mode) empty)
        (setf (listing-actions mode) empty)))))

(define-internal-page-command-global list-buffers (&key view)
    (listing-buffer "*Buffers*" 'nyxt/mode/buffer-listing:buffer-listing-mode)
  "Show all buffers."
  (when (or (str:emptyp (title listing-buffer))
            (string= (title listing-buffer) (render-url (url listing-buffer))))
    (setf (title listing-buffer) "*Buffers*"))
  (let* ((mode (find-mode listing-buffer 'buffer-listing-mode))
         (listing (listing mode)))
    (user-interface:disconnect listing)
    (setf (view mode) (if (and (not (panel-buffer-p listing-buffer))
                               (or (eq view :grid) (and (stringp view) (string-equal view "grid"))))
                          :grid
                          :list)
          (selected-buffer mode) nil)
    (render-buffers mode)
    (user-interface:connect listing listing-buffer)
    (spinneret:with-html-string
      (render-menu 'buffer-listing-mode listing-buffer)
      (:nstyle
        `(".buffer-grid button.close, ul.list button.close"
          :position "absolute"
          :z-index "1"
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
          :cursor "pointer")
        `(".buffer-grid button.close:hover, ul.list button.close:hover"
          :background-color ,theme:background-color
          :color ,theme:on-background-color)
        `(".buffer-grid button.close:focus-visible, ul.list button.close:focus-visible"
          :outline "2px solid"
          :outline-color ,theme:action-color
          :outline-offset "2px"))
      (if (eq (view mode) :grid)
          (:nstyle
            '(".buffer-grid"
              :display "grid"
              :grid-template-columns "repeat(auto-fill, minmax(280px, 1fr))"
              :gap "17px"
              :align-content "start"
              :padding "24px 0")
            `(".nyxt-buffer-card"
              :position "relative"
              :display "flex"
              :flex-direction "column"
              :margin "0"
              :padding "0"
              :border "1px solid"
              :border-color ,theme:background-color-
              :border-radius "7px"
              :overflow "hidden"
              :background-color ,theme:background-color-
              :color ,theme:on-background-color
              :text-align "left")
            '(".nyxt-buffer-card .open"
              :display "flex"
              :flex-direction "column"
              :width "100%"
              :margin "0"
              :padding "0"
              :border "none"
              :background-color "transparent"
              :color "inherit"
              :cursor "pointer"
              :text-align "left")
            `(".nyxt-buffer-card.selected"
              :outline "3px solid"
              :outline-color ,theme:action-color
              :outline-offset "3px")
            '(".nyxt-buffer-card img"
              :display "block"
              :width "100%"
              :height "200px"
              :object-fit "cover"
              :object-position "top"
              :pointer-events "none")
            `(".nyxt-buffer-card .placeholder"
              :display "flex"
              :align-items "center"
              :justify-content "center"
              :width "100%"
              :height "200px"
              :padding "7px"
              :box-sizing "border-box"
              :font-size "13px"
              :line-height "17px"
              :text-align "center"
              :color ,theme:primary-color)
            '(".nyxt-buffer-card .title"
              :display "block"
              :padding "7px 38px 0 10px"
              :font-size "13px"
              :line-height "17px"
              :overflow "hidden"
              :text-overflow "ellipsis"
              :white-space "nowrap")
            `(".nyxt-buffer-card .address"
              :display "block"
              :min-height "14px"
              :padding "0 38px 7px 10px"
              :font-size "11px"
              :line-height "14px"
              :overflow "hidden"
              :text-overflow "ellipsis"
              :white-space "nowrap"
              :color ,theme:primary-color)
            '(".buffer-grid button.close"
              :right "7px"
              :bottom "7px"))
          (spinneret:with-html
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
        '("ul.list button.close"
          :top "13px"
          :right "17px"
          :opacity "0"
          :transition "opacity 120ms ease, background-color 120ms ease")
        '("ul.list > li:hover > button.close, ul.list button.close:focus-visible"
          :opacity "1")
        `("p.empty"
          :margin "0"
          :font-size "17px"
          :line-height "24px"
          :color ,theme:primary-color))
      (:h1 "Buffers")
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
          (:span)))))
      (user-interface:to-html listing))))

(define-buffer-panel buffer-listing-panel (:title "Buffers")
  "Panel that lists the open buffers."
  (ffi-buffer-load panel (quri:uri (nyxt-url 'list-buffers))))

(defun listing-buffers ()
  "Return the open buffers in List Buffers order."
  (reverse (buffer-list)))

(defun buffer-grid-snapshot (buffer)
  "Return BUFFER's saved viewport, or NIL."
  (or (and (web-buffer-p buffer)
           (visible-snapshot buffer))
      (when-let ((mode (find-mode buffer 'nyxt/mode/history:history-mode)))
        (cdr (first (nyxt/mode/history:viewport-history mode 1))))))

(defun buffer-grid-selection (mode buffers)
  "Keep the selected buffer, falling back to the most recently shown tab."
  (unless (member (selected-buffer mode) buffers)
    (setf (selected-buffer mode)
          (or (loop with recent = nil
                    for buffer in buffers
                    unless (eq buffer (buffer mode))
                      when (or (not recent)
                               (time:timestamp> (nyxt::last-access buffer)
                                                (nyxt::last-access recent)))
                        do (setf recent buffer)
                    finally (return recent))
              (first buffers))))
  (selected-buffer mode))

(defun buffer-grid-cards-html (mode buffers)
  "Return the snapshot cards for BUFFERS in MODE."
  (let ((listing-buffer (buffer mode))
        (selected (buffer-grid-selection mode buffers)))
    (spinneret:with-html-string
      (loop for buffer in buffers
            for bytes = (buffer-grid-snapshot buffer)
            for address = (render-url (url buffer))
            for heading = (if (str:emptyp (title buffer))
                              address
                              (title buffer))
            for detail = (unless (string= heading address)
                           address)
            do (let ((card-buffer buffer))
                 (spinneret:with-html
                   (:div :class (if (eq card-buffer selected)
                                    "nyxt-buffer-card selected"
                                    "nyxt-buffer-card")
                         :id (format nil "nyxt-buffer-card-~d" (id card-buffer))
                     (:button :class "open"
                              :id (format nil "nyxt-buffer-open-~d" (id card-buffer))
                              :type "button"
                              :aria-label heading
                              :onclick (buffer-action listing-buffer card-buffer :open)
                       (if bytes
                           (:img :alt "" :src (nyxt/mode/history:viewport-snapshot-url bytes))
                           (:span :class "placeholder" heading))
                       (:span :class "title" heading)
                       (:span :class "address" (or detail "")))
                     (:button :class "close"
                              :id (format nil "nyxt-buffer-close-~d" (id card-buffer))
                              :type "button"
                              :aria-label "Close"
                              :onclick (buffer-action listing-buffer card-buffer :close)
                              "×"))))))))

(defun buffer-grid-columns (grid-buffer)
  "Return how many snapshot cards fit on the first row of GRID-BUFFER."
  (or (ps-eval :buffer grid-buffer
        (let* ((cards (nyxt/ps:qsa document ".nyxt-buffer-card"))
               (count 1))
          (loop while (and (< count (ps:@ cards length))
                           (= (ps:@ (aref cards count) offset-top)
                              (ps:@ (aref cards 0) offset-top)))
                do (incf count))
          count))
      1))

(defun buffer-grid-select-offset (mode offset)
  "Move MODE's selection by OFFSET cards."
  (when (eq (view mode) :grid)
    (bt:with-lock-held ((listing-lock mode))
      (let* ((buffers (listing-buffers))
             (index (position (buffer-grid-selection mode buffers) buffers)))
        (when index
          (let ((selected (nth (max 0 (min (+ index offset) (1- (length buffers)))) buffers)))
            (setf (selected-buffer mode) selected)
            (ps-eval :buffer (buffer mode) :async t
              (let ((old (nyxt/ps:qs document ".nyxt-buffer-card.selected"))
                    (card (ps:chain document (get-element-by-id
                                              (ps:lisp (format nil "nyxt-buffer-card-~d"
                                                               (id selected)))))))
                (when card
                  (when old (ps:chain old class-list (remove "selected")))
                  (ps:chain card class-list (add "selected"))
                  (ps:chain card (scroll-into-view (ps:create block "nearest" inline "nearest"))))))))))))

(define-command buffer-grid-left ((mode buffer-listing-mode))
  "Select the buffer to the left in the snapshot grid."
  (buffer-grid-select-offset mode -1))

(define-command buffer-grid-right ((mode buffer-listing-mode))
  "Select the buffer to the right in the snapshot grid."
  (buffer-grid-select-offset mode 1))

(define-command buffer-grid-up ((mode buffer-listing-mode))
  "Select the buffer above the current grid selection."
  (buffer-grid-select-offset mode (- (buffer-grid-columns (buffer mode)))))

(define-command buffer-grid-down ((mode buffer-listing-mode))
  "Select the buffer below the current grid selection."
  (buffer-grid-select-offset mode (buffer-grid-columns (buffer mode))))

(define-command buffer-grid-open ((mode buffer-listing-mode))
  "Switch to the buffer selected in the snapshot grid."
  (when (eq (view mode) :grid)
    (when-let* ((window (window (buffer mode)))
                (selected (buffer-grid-selection mode (listing-buffers))))
      (ffi-window-set-buffer window selected :focus t))))

(define-command toggle-buffers-view ((mode buffer-listing-mode))
  "Switch the buffers page between the list and the grid."
  (if (panel-buffer-p (buffer mode))
      (list-buffers-grid)
      (ffi-buffer-load (buffer mode)
                       (quri:uri (if (eq (view mode) :grid)
                                     (nyxt-url 'list-buffers)
                                     (nyxt-url 'list-buffers :view "grid"))))))

(define-command-global list-buffers-grid ()
  "Show open buffers as a snapshot grid."
  (buffer-load-internal-page-focus 'list-buffers :view "grid"))
