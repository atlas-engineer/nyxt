;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(nyxt:define-package :nyxt/mode/buffer-listing
  (:documentation "Package for `buffer-listing-mode', mode for buffer listing."))
(in-package :nyxt/mode/buffer-listing)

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

(defun buffer-history-strip (buffer listing-buffer action)
  "Draw up to three saved viewports of BUFFER, newest on the right."
  (let* ((slots 3)
         (visits (nyxt/mode/history:buffer-visits buffer slots :with-viewport-p t)))
    (spinneret:with-html
      (:div :id (format nil "buffer-history-~d" (id buffer))
            :class "buffer-history-strip" :aria-label "Buffer history"
        (loop repeat slots
              do (spinneret:with-html
                   (if-let ((visit (pop visits)))
                     (:button :class "buffer-history-thumbnail" :type "button"
                              :aria-label (render-url (url visit))
                              :attrs (list :onmouseenter (show-buffer-history-preview)
                                           :onmouseleave (ps:ps (hide-buffer-history-preview)))
                              :onfocus (show-buffer-history-preview)
                              :onblur (ps:ps (hide-buffer-history-preview))
                              :onclick (funcall action "open-buffer-history-visit"
                                                (lambda ()
                                                  (when-let ((window (window listing-buffer)))
                                                    (nyxt/mode/history:reopen-buffer-visit
                                                     buffer visit window))))
                       (:img :alt "" :loading "lazy"
                             :src (nyxt/mode/history:viewport-snapshot-url
                                   (nyxt/mode/history:viewport-snapshot visit))))
                     (:figure :class "buffer-history-thumbnail placeholder"
                              :aria-hidden "true"))))))))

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

(defun listing-buffers ()
  "Return the open buffers in List Buffers order."
  (reverse (buffer-list)))

(defun current-row-p (mode buffer)
  "Highlight the grid selection or the buffer shown in the listing's window."
  (let ((host (buffer mode)))
    (eq buffer (cond ((eq (view mode) :grid) (selected-buffer mode))
                     ((panel-buffer-p host) (buffer-beside-panel host))
                     ((window host) host)))))

(defun buffer-grid-snapshot (buffer)
  "Return BUFFER's saved viewport, or NIL."
  (or (and (web-buffer-p buffer)
           (visible-snapshot buffer))
      (when-let ((visit (first (nyxt/mode/history:buffer-visits buffer 1 :with-viewport-p t))))
        (nyxt/mode/history:viewport-snapshot visit))))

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

(define-class buffer-listing-row (user-interface:element)
  ((callback-ids '() :export nil))
  (:documentation "A list row or grid card that owns its Lisp callbacks."))

(defmethod user-interface:disconnect :before ((row buffer-listing-row))
  (when-let ((ids (shiftf (callback-ids row) nil)))
    (let ((callbacks (nyxt::lisp-url-callbacks (user-interface:buffer row))))
      (sera:synchronized (callbacks)
        (dolist (id ids) (remhash id callbacks))))))

(defmethod buffer-open-id ((buffer buffer))
  (format nil "nyxt-buffer-open-~d" (id buffer)))

(defmethod buffer-heading ((buffer buffer) address)
  (if (str:emptyp (title buffer)) address (title buffer)))

(defun buffer-row (mode buffer)
  "Render BUFFER once for the current list or grid view."
  (let* ((host (buffer mode))
         (grid-p (eq (view mode) :grid))
         (current-p (current-row-p mode buffer))
         (address (render-url (url buffer)))
         (heading (buffer-heading buffer address))
         (ids '()))
    (flet ((action (title callback)
             (let ((id (princ-to-string (new-id))))
               (push id ids)
               (ps:ps
                 (ps:chain event (prevent-default))
                 (nyxt/ps:lisp-eval (:id id :title title :buffer host)
                   (lambda () (unless (dead-buffer-p buffer) (funcall callback))))))))
      (make-instance
       'buffer-listing-row :buffer host
       :tag (if grid-p :div :li)
       :id (format nil "nyxt-buffer-card-~d" (id buffer))
       :html-class (if grid-p
                       (if current-p "nyxt-buffer-card selected" "nyxt-buffer-card")
                       (when current-p "current"))
       :attributes (when (and current-p (not grid-p)) '(:aria-current "true"))
       :raw (spinneret:with-html-string
              (unless (or grid-p (panel-buffer-p host))
                (buffer-history-strip buffer host #'action))
              (:tag :name (if grid-p :button :a)
                    :class "open" :id (buffer-open-id buffer)
                    :attrs (if grid-p (list :type "button" :aria-label heading)
                               (list :href "#" :title address))
                    :onclick (action "switch-buffer"
                                     (lambda ()
                                       (when-let ((window (window host)))
                                         (ffi-window-set-buffer window buffer :focus t))))
                (when grid-p
                  (if-let ((bytes (buffer-grid-snapshot buffer)))
                    (:img :alt "" :src (nyxt/mode/history:viewport-snapshot-url bytes))
                    (:span :class "placeholder" heading)))
                (:span :class "title" heading)
                (:span :class "address" (unless (string= heading address) address)))
              (:button :class "close" :type "button" :aria-label "Close" :title "Close"
                       :id (format nil "nyxt-buffer-close-~d" (id buffer))
                       :onclick (action "close-buffer" (lambda () (delete-buffer :buffers buffer)))
                "×"))
       :callback-ids ids))))

(defmethod update-buffer-title ((mode buffer-listing-mode) (buffer document-buffer))
  "Keep click targets in place between mouse down and mouse up."
  (bt:with-lock-held ((listing-lock mode))
    (when (find buffer (user-interface:items (listing mode)))
      (let* ((address (render-url (url buffer)))
             (heading (buffer-heading buffer address)))
        (ps-eval :buffer (buffer mode) :async t
          (let ((node (ps:chain document (get-element-by-id (ps:lisp (buffer-open-id buffer)))))
                (title (ps:lisp heading)))
            (when (and node (string= (ps:@ location protocol) "nyxt:"))
              (ps:chain (nyxt/ps:qsa node ".title, .placeholder")
                        (for-each (lambda (label) (setf (ps:@ label text-content) title))))
              (setf (ps:@ (nyxt/ps:qs node ".address") text-content)
                    (ps:lisp (if (string= heading address) "" address)))
              (when (ps:chain node (has-attribute "aria-label"))
                (ps:chain node (set-attribute "aria-label" title)))
              (hide-buffer-history-preview))))))))

(defun buffer-stamp (mode buffer)
  "Return the data that would change BUFFER's row or card."
  (list (view mode) (title buffer) (render-url (url buffer)) (current-row-p mode buffer)
        (cond ((eq (view mode) :grid) (buffer-grid-snapshot buffer))
              ((not (panel-buffer-p (buffer mode)))
               (when-let ((history (find-mode buffer 'nyxt/mode/history:history-mode)))
                 (nyxt/mode/history:viewport-revision history))))))

(defun render-buffers (mode)
  "Show the buffers in MODE, oldest first, reusing unchanged rows."
  (let ((host (buffer mode))
        (element (listing mode)))
    (when (and *browser* host (not (dead-buffer-p host)))
      (bt:with-lock-held ((listing-lock mode))
        (let ((buffers (listing-buffers))
              (grid-p (eq (view mode) :grid)))
          (when grid-p (buffer-grid-selection mode buffers))
          ;; A page reload clears the callbacks, invalidating even unchanged rows.
          (when (zerop (hash-table-count (nyxt::lisp-url-callbacks host)))
            (user-interface:clear-dynamic-nodes element))
          (user-interface:batch (element)
            (setf (user-interface:attributes element) (list :data-view (if grid-p "grid" "list"))
                  (user-interface:tag element) (cond (grid-p :div) (buffers :ul) (t :p))
                  (user-interface:html-class element) (cond (grid-p "buffer-grid")
                                                            ((null buffers) "empty")
                                                            ((panel-buffer-p host) "list")
                                                            (t "list with-buffer-history"))
                  (user-interface:items element) buffers)))))))

(defmethod enable ((mode buffer-listing-mode) &key)
  (let ((listing (listing mode)))
    (setf (user-interface:item-key listing) (lambda (buffer) (buffer-stamp mode buffer))
          (user-interface:template listing) (lambda (buffer) (buffer-row mode buffer))))
  (flet ((redraw (_)
           (declare (ignore _))
           (render-buffers mode)))
    (define-setf-handler document-buffer url mode #'redraw)
    (define-setf-handler document-buffer title mode
      (lambda (buffer) (update-buffer-title mode buffer)))
    (define-setf-handler browser buffers mode #'redraw)
    (follow-window-buffer mode #'render-buffers)
    (unless (panel-buffer-p (buffer mode))
      (define-setf-handler nyxt/mode/history:history-mode nyxt/mode/history:viewport-revision mode
        (lambda (history)
          (when (or (eq (view mode) :list)
                    (not (web-buffer-p (buffer history)))
                    (not (visible-snapshot (buffer history))))
            (render-buffers mode))))
      (define-setf-handler web-buffer visible-snapshot mode
        (lambda (buffer)
          (when (eq (view mode) :grid) (redraw buffer))))))
  (render-buffers mode))

(defmethod disable ((mode buffer-listing-mode) &key)
  (bt:with-lock-held ((listing-lock mode))
    (user-interface:disconnect (listing mode))))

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
              `("ul.with-buffer-history > li:hover"
                :background-color ,theme:background-color-)
              `("ul.with-buffer-history > li.current"
                :background-color ,(panel-bar-background theme:theme)
                :backdrop-filter "saturate(180%) blur(20px)"
                :-webkit-backdrop-filter "saturate(180%) blur(20px)")
              '("ul.list button.close"
                :top "13px"
                :right "17px"
                :opacity "0"
                :transition "opacity 120ms ease, background-color 120ms ease")
              '("ul.list > li:hover > button.close, ul.list button.close:focus-visible"
                :opacity "1"))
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
