;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/mode/document)

(define-class outline-panel (panel-buffer)
  ((mapped-page
    nil
    :type (maybe buffer)
    :export nil
    :documentation "Page whose headings this panel lists.")
   (heading-ids
    '()
    :export nil
    :documentation "Nyxt identifiers of the listed headings, in list order.")
   (scroll-url
    nil
    :type (or null string)
    :export nil
    :documentation "URL the mapped page fetches when it scrolls.")
   (updating-p
    nil
    :type boolean
    :export nil
    :documentation "Whether a scroll update is in flight.")
   (pending-p
    nil
    :type boolean
    :export nil
    :documentation "Whether another scroll update should follow the one in flight.")
   (reload-generation
    0
    :type integer
    :export nil
    :documentation "The latest redraw. An older redraw stops before it paints.")
   (closed-p
    nil
    :type boolean
    :export nil
    :documentation "Whether this panel has been removed.")
   (load-handler
    nil
    :type (maybe hooks:handler)
    :export nil
    :documentation "Handler on the mapped page's `buffer-loaded-hook'.")
   (switch-handler
    nil
    :type (maybe hooks:handler)
    :export nil
    :documentation "Handler on the window's `window-set-buffer-hook'."))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:export-predicate-name-p t)
  (:metaclass user-class)
  (:documentation "Panel that lists the headings of the page beside it.
The headings are the ones `jump-to-heading' offers. Choosing one scrolls the
page to it. The heading at the top of the page is marked."))

(-> outline-mappable-p (t) boolean)
(defun outline-mappable-p (buffer)
  "Whether BUFFER is a page the outline can follow."
  (and (web-buffer-p buffer)
       (not (panel-buffer-p buffer))
       (not (dead-buffer-p buffer))))

(-> outline-indent (integer) integer)
(defun outline-indent (depth)
  "Return the left padding, in pixels, for a heading of DEPTH.
Depth 1 uses the list inset of 17 pixels. Each deeper level adds 17."
  (+ 17 (* 17 (max 0 (1- (max 1 depth))))))

(-> outline-jump-url (outline-panel heading) string)
(defun outline-jump-url (panel heading)
  "Return the URL that scrolls PANEL's page to HEADING."
  (quri:render-uri
   (nyxt:lisp-url :buffer panel
                  :title "outline-jump"
                  :callback (lambda ()
                              (outline-jump panel heading)))))

(-> outline-jump (outline-panel heading) t)
(defun outline-jump (panel heading)
  "Scroll PANEL's page to HEADING."
  (when (and (not (closed-p panel))
             (not (dead-buffer-p panel))
             (eq (buffer heading) (mapped-page panel))
             (outline-mappable-p (mapped-page panel)))
    (handler-case (scroll-page-to-heading heading)
      (error (condition)
        (log:debug "Outline jump failed: ~a" condition))))
  nil)

(-> outline-rows (buffer) list)
(defun outline-rows (page)
  "Return the headings `jump-to-heading' would offer for PAGE.
Each row is the heading, its text, and its depth. Blank headings are omitted."
  (let ((rows nil))
    (handler-case
        (dolist (heading (get-headings :buffer page))
          (let ((text (str:collapse-whitespaces (str:trim (title heading)))))
            (unless (str:emptyp text)
              (push (list heading text (heading-depth (element heading))) rows))))
      (error (condition)
        (log:debug "Outline failed: ~a" condition)))
    (nreverse rows)))

(-> outline-scroll-url (outline-panel) string)
(defun outline-scroll-url (panel)
  "Return the URL the mapped page fetches when it scrolls."
  (quri:render-uri
   (nyxt:lisp-url :id "outline-scroll"
                  :buffer panel
                  :title "outline-scroll"
                  :callback (lambda () (outline-kick panel)))))

(defun outline-html (panel rows)
  "Return the outline list for ROWS."
  (spinneret:with-html-string
    (:nstyle
      `("ul.list > li.current > a"
        :background-color ,(panel-bar-background theme:theme)
        :backdrop-filter "saturate(180%) blur(20px)"
        :-webkit-backdrop-filter "saturate(180%) blur(20px)"
        :opacity "1")
      '("ul.list > li.current > a span:first-of-type"
        :font-weight "600")
      '("ul.list > li.current::after"
        :background-color "transparent")
      '("ul.list > li:has(+ li.current)::after"
        :background-color "transparent"))
    (:h1 "Outline")
    (if rows
        (:ul :id "outline" :class "list" :data-scroll (scroll-url panel)
          (let ((index 0))
            (dolist (row rows)
              (destructuring-bind (heading text depth) row
                (:li :class (when (zerop index) "current")
                  (:a :href "#"
                      :data-url (outline-jump-url panel heading)
                      :style (format nil "padding-left: ~dpx;"
                                     (outline-indent depth))
                    (:span text)
                    (:span (heading-keyword-line heading)))))
              (incf index))))
        (:p :class "empty" "This page has no headings."))))

(-> outline-prepare (outline-panel) string)
(defun outline-prepare (panel)
  "Record the mapped page's headings and return PANEL's list HTML."
  (let* ((page (mapped-page panel))
         (rows (when (outline-mappable-p page)
                 (outline-rows page))))
    (setf (heading-ids panel)
          (mapcar (lambda (row)
                    (let ((element (element (first row))))
                      (or (and element (nyxt/dom:get-nyxt-id element))
                          "")))
                  rows)
          (scroll-url panel)
          (unless (member :nyxt-cef *features*)
            (when rows (outline-scroll-url panel))))
    (outline-html panel rows)))

(define-internal-page outline ()
    (:title "Outline")
  "List the headings of the page beside this panel."
  (let ((panel %buffer%))
    (if (outline-panel-p panel)
        (outline-prepare panel)
        (spinneret:with-html-string
          (:h1 "Outline")
          (:p :class "empty" "This page has no headings.")))))

(-> outline-mark-current (outline-panel) t)
(defun outline-mark-current (panel)
  "Mark the heading at the top of PANEL's page."
  (let ((page (mapped-page panel))
        (ids (heading-ids panel)))
    (when (and (outline-mappable-p page) ids (not (closed-p panel)))
      (let ((value (heading-offsets page ids)))
        (when (and value (realp (second value)) (realp (third value)))
          (let ((index (heading-at-scroll (nthcdr 3 value)
                                          (first value)
                                          (second value)
                                          (third value))))
            (when index
              (ffi-buffer-evaluate-javascript-async
               panel
               (ps:ps
                 (when (ps:@ window nyxt-outline)
                   (ps:chain (ps:@ window nyxt-outline)
                             (show-current (ps:lisp index))))))))))))
  nil)

(-> outline-kick (outline-panel) t)
(defun outline-kick (panel)
  "Ask PANEL to mark the heading at the top of the page.
Updates that arrive while one is in flight collapse into a single follow-up."
  (let (begin)
    (sera:synchronized (panel)
      (setf (pending-p panel) t)
      (unless (updating-p panel)
        (setf (updating-p panel) t
              begin t)))
    (when begin
      (run-thread "outline"
        (outline-refresh-loop panel))))
  nil)

(-> outline-refresh-loop (outline-panel) t)
(defun outline-refresh-loop (panel)
  "Apply collapsed scroll updates until none remain."
  (loop
    (sera:synchronized (panel)
      (unless (and (pending-p panel)
                   (not (closed-p panel))
                   (not (dead-buffer-p panel)))
        (setf (updating-p panel) nil)
        (return))
      (setf (pending-p panel) nil))
    (handler-case (outline-mark-current panel)
      (error (condition)
        (log:debug "Outline refresh failed: ~a" condition))))
  nil)

(-> outline-panel-script () string)
(defun outline-panel-script ()
  "Return the script that scrolls the page when a heading is chosen."
  (ps:ps
    ((lambda ()
       (defun boot (tries)
         (let ((list (ps:chain document (get-element-by-id "outline"))))
           (when (and (not list) (< tries 120))
             (ps:chain window (request-animation-frame
                               (lambda () (boot (1+ tries)))))
             (return-from boot))
           (when (or (not list)
                     (ps:chain list (get-attribute "data-ready")))
             (return-from boot))
           (ps:chain list (set-attribute "data-ready" "1"))
           (defun on-click (event)
             (let ((node (ps:@ event target)))
               (when (and node (/= (ps:@ node node-type) 1))
                 (setf node (ps:@ node parent-element)))
               (let ((link (and node
                                (ps:@ node closest)
                                (ps:chain node (closest "a")))))
                 (unless link
                   (return-from on-click))
                 (ps:chain event (prevent-default))
                 (let ((url (ps:chain link (get-attribute "data-url"))))
                   (when url
                     (fetch url (ps:create :mode "no-cors")))))))
           (ps:chain list (add-event-listener "click" on-click))
           (setf (ps:@ window nyxt-outline)
                 (ps:create
                  show-current
                  (lambda (index)
                    (let ((items (ps:chain list (query-selector-all "li")))
                          (current nil))
                      (dotimes (i (length items))
                        (let ((item (aref items i)))
                          (if (eql i index)
                              (progn
                                (ps:chain item class-list (add "current"))
                                (setf current item))
                              (ps:chain item class-list (remove "current")))))
                      (when (and current (ps:@ current scroll-into-view))
                        (ps:chain current
                                  (scroll-into-view
                                   (ps:create :block "nearest"))))))))
           (let ((refresh (ps:chain list (get-attribute "data-scroll"))))
             (when refresh
               (fetch refresh (ps:create :mode "no-cors"))))))
       (boot 0)))))

(-> outline-scroll-script (string) string)
(defun outline-scroll-script (url)
  "Return the page script that reports scrolling to URL."
  (ps:ps
    ((lambda ()
       (let ((page (ps:@ window nyxt-outline-page)))
         (when (and page (ps:@ page stop))
           (ps:chain page (stop))))
       (let ((url (ps:lisp url))
             (sending ps:false)
             (want ps:false)
             (timer 0)
             (last -1))
         (defun send ()
           (setf want t)
           (when sending
             (return-from send))
           (setf sending t
                 want ps:false)
           (defun done ()
             (setf sending ps:false)
             (when want
               (send)))
           (ps:chain (fetch url (ps:create :mode "no-cors"))
                     (then done done)))
         (defun on-scroll ()
           (let ((bucket (ps:chain |Math|
                                   (round (/ (or (ps:@ window scroll-y) 0) 40)))))
             (when (eql bucket last)
               (return-from on-scroll))
             (setf last bucket)
             (when timer
               (clear-timeout timer))
             (setf timer (set-timeout (lambda ()
                                        (setf timer 0)
                                        (send))
                                      150))))
         (ps:chain window (add-event-listener
                           "scroll"
                           on-scroll
                           (ps:create :capture t :passive t)))
         (setf (ps:@ window nyxt-outline-page)
               (ps:create
                stop
                (lambda ()
                  (ps:chain window (remove-event-listener "scroll" on-scroll t))
                  (when timer
                    (clear-timeout timer))))))))))

(export-always 'note-page-scroll)
(-> note-page-scroll (buffer) t)
(defun note-page-scroll (page)
  "Mark the current heading in every open outline that follows PAGE."
  (when (outline-mappable-p page)
    (dolist (window (window-list))
      (dolist (panel (panel-buffers window))
        (when (and (outline-panel-p panel)
                   (eq (mapped-page panel) page)
                   (not (closed-p panel))
                   (not (dead-buffer-p panel)))
          (outline-kick panel)))))
  nil)

(-> outline-install-scroll (outline-panel) t)
(defun outline-install-scroll (panel)
  "Report the mapped page's scroll position to PANEL.
CEF reports scrolling from its own listener. Other renderers install a page script."
  (if (member :nyxt-cef *features*)
      (outline-kick panel)
      (let ((page (mapped-page panel))
            (url (scroll-url panel)))
        (when (and (outline-mappable-p page) url)
          (ffi-buffer-evaluate-javascript-async page (outline-scroll-script url)))))
  nil)

(-> outline-stop-scroll ((maybe buffer)) t)
(defun outline-stop-scroll (page)
  "Remove the scroll reporter from PAGE.
CEF's listener stays; it is not installed per panel."
  (when (and (outline-mappable-p page) (not (member :nyxt-cef *features*)))
    (ffi-buffer-evaluate-javascript-async
     page
     (ps:ps
       ((lambda ()
          (let ((page (ps:@ window nyxt-outline-page)))
            (when (and page (ps:@ page stop))
              (ps:chain page (stop)))))))))
  nil)

(-> outline-install-ui (outline-panel) t)
(defun outline-install-ui (panel)
  "Start PANEL's script and follow the mapped page's scroll position."
  (unless (or (closed-p panel) (dead-buffer-p panel))
    (ffi-buffer-evaluate-javascript-async panel (outline-panel-script))
    (outline-install-scroll panel))
  nil)

(defmethod on-signal-load-finished :after ((panel outline-panel) url title)
  "Install the outline script once the panel document is in place."
  (declare (ignore title))
  (when (eq 'outline (ignore-errors (internal-page-name url)))
    (outline-install-ui panel)))

(-> outline-live-p (outline-panel) boolean)
(defun outline-live-p (panel)
  "Whether PANEL is showing its list, so a redraw can keep the document."
  (and (eq (nyxt::status panel) :finished)
       (eq 'outline (ignore-errors (internal-page-name (url panel))))
       (handler-case
           (let ((value (ffi-buffer-evaluate-javascript
                         panel
                         (ps:ps
                           ((lambda ()
                              (if (ps:chain document
                                            (get-element-by-id "nyxt-panel-content"))
                                  1
                                  0)))))))
             (and (numberp value) (= value 1)))
         (error ()
           nil))))

(-> outline-replace (outline-panel string) t)
(defun outline-replace (panel html)
  "Put HTML in PANEL's list and start the click script again.
The header stays. The list container is the one the panel chrome installed."
  (ffi-buffer-evaluate-javascript-async
   panel
   (concatenate
    'string
    (ps:ps
      ((lambda ()
         (let ((content (ps:chain document (get-element-by-id "nyxt-panel-content"))))
           (when content
             (setf (ps:@ content |innerHTML|) (ps:lisp html)))))))
    (outline-panel-script)))
  nil)

(-> outline-reload (outline-panel) t)
(defun outline-reload (panel)
  "Draw PANEL's list again.
An outline that is already showing is updated in place. Loading the page
commits an empty document first, and the panel flashes until the list is
written back."
  (when (and (not (closed-p panel)) (not (dead-buffer-p panel)))
    (let ((generation (sera:synchronized (panel)
                        (incf (reload-generation panel))))
          (replaced nil))
      (flet ((current-p ()
               (and (not (closed-p panel))
                    (not (dead-buffer-p panel))
                    (eql generation (reload-generation panel)))))
        (if (outline-live-p panel)
            (let ((html (outline-prepare panel)))
              (sera:synchronized (panel)
                (when (current-p)
                  (outline-replace panel html)
                  (setf replaced t))))
            (sera:synchronized (panel)
              (when (current-p)
                (ffi-buffer-load panel (quri:uri (nyxt-url 'outline)))))))
      (when replaced
        (outline-install-scroll panel))))
  nil)

(-> outline-detach-page (outline-panel) t)
(defun outline-detach-page (panel)
  "Stop following PANEL's mapped page."
  (let ((page (mapped-page panel)))
    (when (and page (load-handler panel))
      (hooks:remove-hook (buffer-loaded-hook page) (load-handler panel)))
    (setf (load-handler panel) nil
          (mapped-page panel) nil)
    (outline-stop-scroll page))
  nil)

(-> outline-follow (outline-panel buffer) t)
(defun outline-follow (panel page)
  "Follow PAGE from PANEL."
  (when (outline-mappable-p page)
    (setf (mapped-page panel) page
          (load-handler panel)
          (make-instance 'hooks:handler
                         :name (gensym "OUTLINE-LOAD")
                         :fn (lambda (buffer)
                               (declare (ignore buffer))
                               (unless (or (closed-p panel) (dead-buffer-p panel))
                                 (run-thread "outline"
                                   (outline-reload panel))))))
    (hooks:add-hook (buffer-loaded-hook page) (load-handler panel)))
  nil)

(-> outline-remove-switch (outline-panel) t)
(defun outline-remove-switch (panel)
  "Stop noticing which page PANEL's window shows."
  (when (and (switch-handler panel) (window panel))
    (hooks:remove-hook (window-set-buffer-hook (window panel))
                       (switch-handler panel)))
  (setf (switch-handler panel) nil)
  nil)

(-> outline-ensure-switch (outline-panel) t)
(defun outline-ensure-switch (panel)
  "Follow the page PANEL's window shows."
  (when (and (window panel) (not (switch-handler panel)))
    (setf (switch-handler panel)
          (make-instance 'hooks:handler
                         :name (gensym "OUTLINE-SWITCH")
                         :fn (lambda (window buffer)
                               (declare (ignore window))
                               (when (and (not (closed-p panel))
                                          (outline-mappable-p buffer)
                                          (not (eq buffer (mapped-page panel))))
                                 (outline-detach-page panel)
                                 (outline-follow panel buffer)
                                 (run-thread "outline"
                                   (outline-reload panel))))))
    (hooks:add-hook (window-set-buffer-hook (window panel))
                    (switch-handler panel)))
  nil)

(defmethod ffi-buffer-delete :before ((panel outline-panel))
  "Stop following the page before the panel view is destroyed."
  (setf (closed-p panel) t)
  (outline-detach-page panel)
  (outline-remove-switch panel))

(define-command-global add-outline-panel ((window window))
  "Add a panel that lists the headings of the page on the left of WINDOW."
  (let ((panel (or (find-if #'outline-panel-p (panel-buffers window))
                   (add-panel-buffer window
                                     (make-instance 'outline-panel
                                                    :side :left
                                                    :title "Outline")))))
    (setf (closed-p panel) nil)
    (outline-ensure-switch panel)
    (let ((page (and (window panel) (buffer (window panel)))))
      (when (outline-mappable-p page)
        (unless (eq page (mapped-page panel))
          (outline-detach-page panel)
          (outline-follow panel page))))
    (outline-reload panel)
    panel))
