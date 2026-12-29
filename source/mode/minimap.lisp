;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(nyxt:define-package :nyxt/mode/minimap
  (:documentation "Package for the page minimap panel."))
(in-package :nyxt/mode/minimap)

(define-buffer-panel minimap-panel (:title "Minimap" :width 200)
  "Panel that shows a minimap of the page.
The canvas is the picture. `document-snapshot' is only the cached capture.
Paint each captured strip as it arrives. Scrolling moves the mark.
Once the page is still, refresh the picture when images load or the page grows."
  ((mapped-page
    nil
    :type (maybe buffer)
    :export nil
    :documentation "Page this panel is drawing.")
   (shown-url
    nil
    :type (maybe quri:uri)
    :export nil
    :documentation "URL of the picture now on screen.")
   (generation
    0
    :export nil
    :documentation "Identifies the current mapping, including reloads of the same page.")
   (ready-p
    nil
    :type boolean
    :export nil
    :documentation "Whether the panel script can receive a picture.")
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
   (scroll-requested-p
    nil
    :type boolean
    :export nil
    :documentation "Whether the next update should scroll the page to the panel's target.")
   (image-requested-p
    nil
    :type boolean
    :export nil
    :documentation "Whether the next update should also send the document picture.")
   (painting-p
    nil
    :type boolean
    :export nil
    :documentation "Whether a document paint is in flight.")
   (repaint-requested-p
    nil
    :type boolean
    :export nil
    :documentation "Whether another document paint should follow the one in flight.")
   (last-paint-time
    0
    :export nil
    :documentation "Internal real time of the last document paint, or 0 before the first.")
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
  (setf (closed-p panel) nil)
  (unless (minimap-showing-p panel)
    (ffi-buffer-load panel (quri:uri (nyxt-url 'minimap))))
  (minimap-ensure-switch panel)
  (let ((page (and (window panel) (buffer (window panel)))))
    (unless (eq page (mapped-page panel))
      (minimap-detach-page panel)
      (minimap-attach panel page)))
  (when (minimap-showing-p panel)
    (minimap-install-ui panel)))

(-> minimap-mappable-p (t) boolean)
(defun minimap-mappable-p (buffer)
  "Whether BUFFER is a page the minimap can follow."
  (and (web-buffer-p buffer)
       (not (panel-buffer-p buffer))
       (not (dead-buffer-p buffer))))

(-> minimap-viewport (list) list)
(defun minimap-viewport (metrics)
  "Return the viewport as fractions of the page, then the page sizes.
METRICS is scroll Y, scroll height, view height, scroll X, scroll width, and
view width. The fractions are top, height, left, and width."
  (destructuring-bind (y scroll-height view-height x scroll-width view-width) metrics
    (let ((scroll-height (max scroll-height 1))
          (scroll-width (max scroll-width 1)))
      (list (max 0 (min 1 (/ y scroll-height)))
            (max 0 (min 1 (/ view-height scroll-height)))
            (max 0 (min 1 (/ x scroll-width)))
            (max 0 (min 1 (/ view-width scroll-width)))
            scroll-height
            view-height
            scroll-width
            view-width))))

(-> minimap-url (minimap-panel string string function) string)
(defun minimap-url (panel id title callback)
  "Return the `lisp' URL that runs CALLBACK for PANEL."
  (quri:render-uri
   (nyxt:lisp-url :id id
             :buffer panel
             :title title
             :callback callback)))

(-> minimap-reset-work (minimap-panel &optional (maybe buffer)) integer)
(defun minimap-reset-work (panel &optional (page (mapped-page panel)))
  "Drop PANEL's in-flight work on PAGE and return the new generation."
  (sera:synchronized (panel)
    (when (and (painting-p panel) page)
      (ffi-buffer-cancel-document-snapshot page))
    (setf (painting-p panel) nil
          (repaint-requested-p panel) nil
          (last-paint-time panel) 0
          (updating-p panel) nil
          (pending-p panel) nil
          (image-requested-p panel) nil
          (scroll-requested-p panel) nil)
    (incf (generation panel))))

(-> minimap-invalidate (minimap-panel) t)
(defun minimap-invalidate (panel)
  "Drop PANEL's in-flight work and keep the picture on screen."
  (let ((generation (minimap-reset-work panel)))
    (when (and (ready-p panel) (not (closed-p panel)))
      (ps-eval :buffer panel :async t
        (when (ps:@ window nyxt-minimap)
          (ps:chain window nyxt-minimap (adopt (ps:lisp generation)))))))
  nil)

(-> minimap-clear (minimap-panel &optional (maybe buffer)) t)
(defun minimap-clear (panel &optional (page (mapped-page panel)))
  "Discard the previous PAGE without waiting for its workers or image decoder."
  (let ((generation (minimap-reset-work panel page)))
    (when (and (ready-p panel) (not (closed-p panel)))
      (ps-eval :buffer panel :async t
        (when (ps:@ window nyxt-minimap)
          (ps:chain window nyxt-minimap (clear (ps:lisp generation)))))))
  nil)

(-> minimap-kick (minimap-panel &key (:scroll boolean) (:image boolean)) t)
(defun minimap-kick (panel &key scroll image)
  "Ask PANEL to read the page scroll position.
When SCROLL is set, move the page to the position the panel stored first.
When IMAGE is set, send the page picture or request a new one.
Updates that arrive while one is in flight collapse into a single follow-up."
  (let (generation)
    (sera:synchronized (panel)
      (unless (and (ready-p panel) (not (closed-p panel)))
        (return-from minimap-kick nil))
      (when scroll
        (setf (scroll-requested-p panel) t))
      (when image
        (setf (image-requested-p panel) t))
      (setf (pending-p panel) t)
      (unless (updating-p panel)
        (setf (updating-p panel) t
              generation (generation panel))))
    (when generation
      (run-thread "minimap"
        (minimap-refresh-loop panel generation))))
  nil)

(-> minimap-refresh-loop (minimap-panel integer) t)
(defun minimap-refresh-loop (panel generation)
  "Apply collapsed scroll updates until none remain."
  (loop
    (let (scroll-p image-p)
      (sera:synchronized (panel)
        (unless (= generation (generation panel))
          (return))
        (unless (and (pending-p panel)
                     (not (closed-p panel))
                     (not (dead-buffer-p panel)))
          (setf (updating-p panel) nil)
          (return))
        (setf (pending-p panel) nil
              scroll-p (scroll-requested-p panel)
              (scroll-requested-p panel) nil
              image-p (image-requested-p panel)
              (image-requested-p panel) nil))
      (handler-case (minimap-pull panel generation scroll-p image-p)
        (error (condition)
          (log:debug "Minimap refresh failed: ~a" condition)))))
  nil)

(-> minimap-read-target (minimap-panel) (or null cons))
(defun minimap-read-target (panel)
  "Return the scroll position PANEL is asking for, and clear it."
  (let ((value (ffi-buffer-evaluate-javascript
                panel
                (ps:ps
                  ((lambda ()
                     (block nil
                       (let ((api (ps:@ window nyxt-minimap)))
                         (unless (and api (ps:@ api target))
                           (return-from nil))
                         (let ((target (ps:@ api target)))
                           (setf (ps:@ api target) nil)
                           target)))))))))
    (when (and (consp value)
               (numberp (first value))
               (numberp (second value)))
      value)))

(-> minimap-read-metrics (buffer real real boolean) (or null list))
(defun minimap-read-metrics (page x y scroll-p)
  "Return PAGE's scroll metrics. Scroll to X and Y first when SCROLL-P is set."
  (unless (eq (nyxt::status page) :finished)
    (return-from minimap-read-metrics nil))
  (let* ((window (window page))
         (bottom (if window
                     (nth-value 2 (window-safe-area-insets window))
                     0))
         (value (ffi-buffer-evaluate-javascript
                 page
                 (ps:ps
                   ((lambda ()
                      (when (ps:lisp scroll-p)
                        (ps:chain window (scroll-to (ps:lisp x) (ps:lisp y))))
                      (let* ((element (or (ps:@ document scrolling-element)
                                          (ps:@ document document-element)))
                             (height (or (and element (ps:@ element scroll-height)) 1)))
                        (when (and element
                                   (or (eql element (ps:@ document document-element))
                                       (eql element (ps:@ document body)))
                                   (> (ps:lisp bottom) 0))
                          (setf height (ps:chain |Math|
                                                 (max (or (ps:@ element client-height) 1)
                                                      (- height (ps:lisp bottom))))))
                        (list (or (ps:@ window scroll-y) 0)
                              height
                              (or (ps:@ window inner-height) 1)
                              (or (ps:@ window scroll-x) 0)
                              (or (and element (ps:@ element scroll-width)) 1)
                              (or (ps:@ window inner-width) 1)))))))))
    (when (and (consp value)
               (= (length value) 6)
               (every #'numberp value))
      value)))

(-> minimap-show-viewport (minimap-panel integer list) t)
(defun minimap-show-viewport (panel generation metrics)
  "Move PANEL's mark to METRICS."
  (destructuring-bind (top height left width scroll-height view-height scroll-width view-width)
      (minimap-viewport metrics)
    (ffi-buffer-evaluate-javascript-async
     panel
     (ps:ps
       (when (ps:@ window nyxt-minimap)
         (ps:chain (ps:@ window nyxt-minimap)
                   (show-viewport (ps:lisp generation)
                                  (ps:lisp top)
                                  (ps:lisp height)
                                  (ps:lisp left)
                                  (ps:lisp width)
                                  (ps:lisp scroll-height)
                                  (ps:lisp view-height)
                                  (ps:lisp scroll-width)
                                  (ps:lisp view-width)))))))
  nil)

(define-parenscript minimap-sketch (page)
  "Return text and image rectangles already laid out on PAGE, as JSON.
Keep the first pass short and leave skipped content-visibility sections locked."
  ((lambda ()
     (when (ps:@ document body)
       (let ((walker (ps:chain document (create-tree-walker (ps:@ document body) 5)))
             (range (ps:chain document (create-range)))
             (rects (array))
             (limit 1024)
             (deadline (+ (ps:chain performance (now)) 6))
             (x (ps:@ window scroll-x))
             (y (ps:@ window scroll-y)))
         (defun measure (node)
           (let* ((text (= (ps:@ node node-type) 3))
                  (element (if text (ps:@ node parent-element) node)))
             (when (and (or text (eql (ps:@ node local-name) "img"))
                        (ps:chain element (check-visibility (ps:create content-visibility-auto t))))
               (ps:chain range (select-node node))
               (loop for rect across (ps:chain range (get-client-rects))
                     while (< (ps:@ rects length) limit)
                     when (and (> (ps:@ rect width) 1) (> (ps:@ rect height) 1))
                       do (ps:chain rects (push (list (+ x (ps:@ rect left))
                                                     (+ y (ps:@ rect top))
                                                     (ps:@ rect width)
                                                     (* (if text 0.6 1) (ps:@ rect height)))))))))
         (loop for node = (ps:chain walker (next-node))
               while (and node (< (ps:@ rects length) limit)
                          (< (ps:chain performance (now)) deadline))
               do (measure node))
         (ps:chain -j-s-o-n (stringify rects)))))))

(-> minimap-repaint-delay (minimap-panel) real)
(defun minimap-repaint-delay (panel)
  "Seconds PANEL should wait before painting.
The first paint waits a quarter-second for the page to settle. A later paint
waits until a second has passed since the previous one."
  (let ((last (last-paint-time panel)))
    (if (zerop last)
        0.25
        (max 0 (- 1 (/ (- (get-internal-real-time) last)
                       internal-time-units-per-second))))))

(-> minimap-page-scrolling-p (buffer) boolean)
(defun minimap-page-scrolling-p (page)
  "Whether PAGE's scroll listener has seen a scroll that has not settled."
  (unless (eq (nyxt::status page) :finished)
    (return-from minimap-page-scrolling-p nil))
  (handler-case
      (let ((value (ffi-buffer-evaluate-javascript
                    page
                    (ps:ps
                      ((lambda ()
                         (let ((page (or (ps:@ window __cl-cef-page)
                                         (ps:@ window nyxt-minimap-page))))
                           (if (and page (ps:@ page scrolling))
                               1
                               0))))))))
        (and (numberp value) (= value 1)))
    (error ()
      nil)))

(-> minimap-request-repaint (minimap-panel) t)
(defun minimap-request-repaint (panel)
  "Paint PANEL's page again once it is still.
A paint that is already running, and further requests in the following
second, collapse into one follow-up. The first paint waits a quarter-second
so the page can settle. A paint waits until the page is still."
  (let ((page (mapped-page panel))
        (generation nil))
    (sera:synchronized (panel)
      (when (and (ready-p panel) (not (closed-p panel)) (not (dead-buffer-p panel))
                 (eq page (mapped-page panel)) (minimap-mappable-p page)
                 (eq :finished (nyxt::status page)))
        (setf (repaint-requested-p panel) t)
        (unless (painting-p panel)
          (setf (painting-p panel) t
                generation (generation panel)))))
    (when generation
      (run-thread "minimap-repaint"
        (minimap-repaint-loop panel generation))))
  nil)

(-> minimap-repaint-loop (minimap-panel integer) t)
(defun minimap-repaint-loop (panel generation)
  "Paint collapsed document requests until none remain."
  (let* ((page (mapped-page panel))
         (load (and page (nyxt::snapshot-load page))))
    (flet ((current-p ()
             (and (= generation (generation panel))
                  (not (closed-p panel)) (not (dead-buffer-p panel))
                  (minimap-mappable-p page) (eq page (mapped-page panel))
                  (eq load (nyxt::snapshot-load page)) (eq :finished (nyxt::status page)))))
      (when (and (current-p) (not (document-snapshot page))
                 (not (minimap-page-scrolling-p page)))
        (handler-case
            (let ((rectangles (minimap-sketch page)))
              (when (and (stringp rectangles) (current-p))
                (ps-eval :buffer panel :async t
                  (when (ps:@ window nyxt-minimap)
                    (ps:chain window nyxt-minimap
                              (sketch (ps:lisp generation) (ps:lisp rectangles)))))))
          (error (condition)
            (log:debug "Minimap sketch failed: ~a" condition))))
      (loop
        (sera:synchronized (panel)
          (unless (= generation (generation panel))
            (return))
          (unless (and (repaint-requested-p panel) (current-p))
            (setf (painting-p panel) nil)
            (return)))
        (sleep (minimap-repaint-delay panel))
        (loop while (and (current-p) (minimap-page-scrolling-p page))
              do (sleep 0.5))
        (when (current-p)
          (sera:synchronized (panel)
            (unless (= generation (generation panel))
              (return))
            (setf (repaint-requested-p panel) nil)
            (ffi-buffer-clear-document-bands page)
            (dolist (open (minimaps-for-page page))
              (ffi-buffer-add-document-band page open (generation open))))
          (unwind-protect
               (handler-case
                   (update-document-snapshot page :wanted-p #'current-p)
                 (error (condition)
                   (log:debug "Minimap repaint failed: ~a" condition)))
            (sera:synchronized (panel)
              (when (or (= generation (generation panel))
                        (notany #'painting-p (minimaps-for-page page)))
                (ffi-buffer-clear-document-bands page))))
          (sera:synchronized (panel)
            (when (= generation (generation panel))
              (setf (last-paint-time panel) (get-internal-real-time))))))))
  nil)

(-> minimap-pull (minimap-panel integer boolean boolean) t)
(defun minimap-pull (panel generation scroll-p image-p)
  "Move PANEL's mark and, when requested, show the corresponding page picture."
  (let ((page (mapped-page panel)))
    (when (and (minimap-mappable-p page) (eq :finished (nyxt::status page)))
      (let* ((target (and scroll-p (minimap-read-target panel)))
             (metrics (when (= generation (generation panel))
                        (if target
                            (minimap-read-metrics page (first target) (second target) t)
                            (minimap-read-metrics page 0 0 nil)))))
        (when metrics
          (minimap-show-viewport panel generation metrics)))
      (when (and image-p (= generation (generation panel)))
        (let ((bytes (document-snapshot page)))
          (if (plusp (length bytes))
              (let ((url (uiop:strcat "data:image/webp;base64,"
                                      (cl-base64:usb8-array-to-base64-string bytes))))
                (ps-eval :buffer panel :async t
                  (when (ps:@ window nyxt-minimap)
                    (ps:chain window nyxt-minimap
                              (show-image (ps:lisp generation) (ps:lisp url))))))
              (minimap-request-repaint panel))))))
  nil)

(-> minimap-page-script (string string) string)
(defun minimap-page-script (refresh-url repaint-url)
  "Return the page script that reports scrolling to REFRESH-URL.
Scrolling moves the mark and does not paint. When the page is still and an
image has loaded or the document size has changed, the script asks
REPAINT-URL for a new picture."
  (ps:ps
    ((lambda ()
       (block nil
         (let ((page (ps:@ window nyxt-minimap-page)))
           (when (and page (ps:@ page stop))
             (ps:chain page (stop))))
         (let ((refresh (ps:lisp refresh-url))
               (repaint (ps:lisp repaint-url))
               (sending ps:false)
               (want ps:false)
               (scheduled ps:false)
               (last-bucket -1)
               (scrolling ps:false)
               (scroll-timer 0)
               (dirty ps:false)
               (quiet-timer 0)
               (seen ps:false)
               (last-h 0)
               (last-w 0)
               (last-n -1)
               (size-timer 0)
               (observer nil))
           (defun scroll-size ()
             (let ((element (or (ps:@ document scrolling-element)
                                (ps:@ document document-element))))
               (list (or (and element (ps:@ element scroll-height)) 1)
                     (or (and element (ps:@ element scroll-width)) 1))))
           (defun fingerprint ()
             (let ((images (ps:@ document images))
                   (n 0)
                   (size (scroll-size)))
               (dotimes (i (ps:@ images length))
                 (let ((image (aref images i)))
                   (when (and (ps:@ image complete) (ps:@ image natural-width))
                     (incf n))))
               (list (aref size 0) (aref size 1) n)))
           (defun remember (fp)
             (setf seen t
                   last-h (aref fp 0)
                   last-w (aref fp 1)
                   last-n (aref fp 2)))
           (defun settle ()
             (when (or scrolling (not dirty))
               (return-from settle))
             (setf dirty ps:false)
             (let ((fp (fingerprint)))
               (when (and seen
                          (eql (aref fp 0) last-h)
                          (eql (aref fp 1) last-w)
                          (eql (aref fp 2) last-n))
                 (return-from settle))
               (remember fp)
               (fetch repaint (ps:create :mode "no-cors"))))
           (defun arm (reset)
             (when quiet-timer
               (unless reset
                 (return-from arm))
               (clear-timeout quiet-timer)
               (setf quiet-timer 0))
             (setf quiet-timer
                   (set-timeout (lambda ()
                                  (block nil
                                    (setf quiet-timer 0)
                                    (when scrolling
                                      (arm ps:false)
                                      (return-from nil))
                                    (settle)))
                                500)))
           (defun poke (reset)
             (setf dirty t)
             (arm reset))
           (defun send ()
             (setf want t)
             (when sending
               (return-from send))
             (setf sending t
                   want ps:false)
             (let ((done (lambda ()
                           (setf sending ps:false)
                           (when want
                             (send)))))
               (ps:chain (fetch refresh (ps:create :mode "no-cors"))
                         (then done done))))
           (defun on-scroll ()
             (setf scrolling t)
             (when scroll-timer
               (clear-timeout scroll-timer))
             (setf scroll-timer
                   (set-timeout (lambda ()
                                  (setf scrolling ps:false
                                        scroll-timer 0
                                        dirty t)
                                  (when quiet-timer
                                    (clear-timeout quiet-timer)
                                    (setf quiet-timer 0))
                                  (settle))
                                500))
             (when scheduled
               (return-from on-scroll))
             (setf scheduled t)
             (request-animation-frame
              (lambda ()
                (block nil
                  (setf scheduled ps:false)
                  (let* ((height (aref (scroll-size) 0))
                         (bucket (ps:chain |Math|
                                           (round (/ (* (or (ps:@ window scroll-y) 0) 400)
                                                     height)))))
                    (when (eql bucket last-bucket)
                      (return-from nil))
                    (setf last-bucket bucket)
                    (send))))))
           (defun on-load (event)
             (let ((target (ps:@ event target)))
               (when (and target (eql (ps:@ target local-name) "img"))
                 (poke t))))
           (ps:chain window (add-event-listener "scroll" on-scroll
                                                (ps:create :capture t :passive t)))
           (ps:chain window (add-event-listener "load" on-load t))
           (when (and (ps:@ window |MutationObserver|)
                      (ps:@ document document-element))
             (setf observer (ps:new (|MutationObserver| (lambda () (poke ps:false)))))
             (ps:chain observer
                       (observe (ps:@ document document-element)
                                (ps:create child-list t :subtree t))))
           ;; Layout can grow after the nodes we can see are already in place.
           (setf size-timer
                 (set-interval (lambda ()
                                 (block nil
                                   (when scrolling
                                     (return-from nil))
                                   (let ((size (scroll-size)))
                                     (when (or (/= (aref size 0) last-h)
                                               (/= (aref size 1) last-w))
                                       (poke ps:false)))))
                               500))
           (setf (ps:@ window nyxt-minimap-page)
                 (ps:create stop (lambda ()
                                   (ps:chain window (remove-event-listener "scroll" on-scroll t))
                                   (ps:chain window (remove-event-listener "load" on-load t))
                                   (when scroll-timer
                                     (clear-timeout scroll-timer))
                                   (when quiet-timer
                                     (clear-timeout quiet-timer))
                                   (when size-timer
                                     (clear-interval size-timer))
                                   (when observer
                                     (ps:chain observer (disconnect))))))
           (ps:chain |Object|
                     (define-property (ps:@ window nyxt-minimap-page)
                                      "scrolling"
                                      (ps:create :get (lambda () scrolling))))
           (poke t)))))))

(-> minimaps-for-page (buffer) list)
(defun minimaps-for-page (page)
  (loop for window in (window-list)
        append (loop for panel in (panel-buffers window)
                     when (and (minimap-panel-p panel)
                               (eq (mapped-page panel) page)
                               (not (closed-p panel))
                               (not (dead-buffer-p panel)))
                       collect panel)))

(export-always 'note-page-scroll)
(-> note-page-scroll (buffer) t)
(defun note-page-scroll (page)
  "Move the mark of every open minimap that follows PAGE."
  (when (minimap-mappable-p page)
    (dolist (panel (minimaps-for-page page))
      (minimap-kick panel)))
  nil)

(export-always 'note-page-settled)
(-> note-page-settled (buffer) t)
(defun note-page-settled (page)
  "Refresh open minimaps, or discard a stale cached picture of a hidden PAGE."
  (when (minimap-mappable-p page)
    (let ((panels (minimaps-for-page page)))
      (cond ((not (document-snapshot page))
             (dolist (panel panels)
               (minimap-kick panel :image t)))
            (panels (mapc #'minimap-request-repaint panels))
            (t (setf (document-snapshot page) nil)))))
  nil)

(-> minimap-install-scroll (minimap-panel buffer) t)
(defun minimap-install-scroll (panel page)
  "Report PAGE's scroll position to PANEL, and ask for a new picture when images load.
CEF reports that from its own scroll listener. Other renderers install a page script."
  (unless (member :nyxt-cef *features*)
    (ffi-buffer-evaluate-javascript-async
     page
     (minimap-page-script
      (minimap-url panel "minimap-refresh" "minimap-refresh"
                   (lambda () (minimap-kick panel)))
      (minimap-url panel "minimap-repaint" "minimap-repaint"
                   (lambda () (minimap-request-repaint panel))))))
  nil)

(-> minimap-stop-scroll ((maybe buffer)) t)
(defun minimap-stop-scroll (page)
  "Remove the scroll reporter from PAGE.
PAGE may be NIL when the panel is not following a page. CEF's listener stays."
  (when (and (minimap-mappable-p page) (not (member :nyxt-cef *features*)))
    (ffi-buffer-evaluate-javascript-async
     page
     (ps:ps
       ((lambda ()
          (let ((page (ps:@ window nyxt-minimap-page)))
            (when (and page (ps:@ page stop))
              (ps:chain page (stop)))))))))
  nil)

(-> minimap-detach-page (minimap-panel) t)
(defun minimap-detach-page (panel)
  "Stop following PANEL's mapped page."
  (let ((page (mapped-page panel)))
    (setf (mapped-page panel) nil
          (shown-url panel) nil)
    (minimap-clear panel page)
    (when (and page (load-handler panel))
      (hooks:remove-hook (buffer-loaded-hook page) (load-handler panel)))
    (setf (load-handler panel) nil)
    (minimap-stop-scroll page))
  nil)

(-> minimap-attach (minimap-panel (maybe buffer)) t)
(defun minimap-attach (panel page)
  "Follow PAGE from PANEL."
  (when (minimap-mappable-p page)
    (setf (mapped-page panel) page
          (shown-url panel) (url page)
          (load-handler panel)
          (make-instance 'hooks:handler
                         :name (gensym "MINIMAP-LOAD")
                         :fn (lambda (buffer)
                               (when (and (eq buffer (mapped-page panel))
                                          (not (closed-p panel)) (not (dead-buffer-p panel)))
                                 (setf (shown-url panel) (url buffer))
                                 (minimap-install-scroll panel page)
                                 (minimap-kick panel :image t)))))
    (hooks:add-hook (buffer-loaded-hook page) (load-handler panel))
    (minimap-install-scroll panel page)
    (minimap-kick panel :image t))
  nil)

(-> minimap-remove-switch (minimap-panel) t)
(defun minimap-remove-switch (panel)
  "Stop noticing which page PANEL's window shows."
  (when (and (switch-handler panel) (window panel))
    (hooks:remove-hook (window-set-buffer-hook (window panel))
                       (switch-handler panel)))
  (setf (switch-handler panel) nil)
  nil)

(-> minimap-ensure-switch (minimap-panel) t)
(defun minimap-ensure-switch (panel)
  "Follow the page PANEL's window shows."
  (when (and (window panel) (not (switch-handler panel)))
    (setf (switch-handler panel)
          (make-instance 'hooks:handler
                         :name (gensym "MINIMAP-SWITCH")
                         :fn (lambda (window buffer)
                               (declare (ignore window))
                               (when (and (not (closed-p panel))
                                          (not (eq buffer (mapped-page panel))))
                                 (minimap-detach-page panel)
                                 (minimap-attach panel buffer)))))
    (hooks:add-hook (window-set-buffer-hook (window panel))
                    (switch-handler panel)))
  nil)

(defmethod (setf document-snapshot) :after (value (buffer web-buffer))
  "Drop stale capture work when the cache is emptied. The canvas stays until the page changes."
  (dolist (panel (minimaps-for-page buffer))
    (unless (plusp (length value))
      (minimap-invalidate panel))
    (when (and (plusp (length value))
               (eq :finished (nyxt::status buffer)))
      (minimap-kick panel :image t))))

(defmethod on-signal-load-started :after ((buffer web-buffer) url)
  "Clear the minimap when BUFFER starts loading a different URL."
  (dolist (panel (minimaps-for-page buffer))
    (when (and url (shown-url panel) (not (url-equal url (shown-url panel))))
      (minimap-clear panel))
    (when url
      (setf (shown-url panel) url))))

(defmethod ffi-buffer-delete :before ((panel minimap-panel))
  "Stop following the page before the panel view is destroyed."
  (setf (closed-p panel) t)
  (minimap-detach-page panel)
  (minimap-remove-switch panel))

(-> minimap-panel-script (string string) string)
(defun minimap-panel-script (scroll-url accent)
  "Return the panel script. SCROLL-URL moves the page."
  (ps:ps
    ((lambda ()
       (let ((scroll (ps:lisp scroll-url))
             (accent (ps:lisp accent))
             (frame nil)
             (image nil)
             (picture nil)
             (banded ps:false)
             (generation -1)
             (box nil)
             (drag ps:false)
             (grab 0.5)
             (scroll-h 0)
             (client-h 1)
             (scroll-w 1)
             (scroll-x 0)
             (top-f 0)
             (height-f 1)
             (left-f 0)
             (width-f 1)
             (sending ps:false)
             (want ps:false))
         (defun adopt (next)
           (when (> next generation)
             (setf generation next
                   picture nil
                   banded ps:false
                   drag ps:false
                   want ps:false
                   (ps:@ window nyxt-minimap target) nil))
           (= next generation))
         (defun clear (next)
           (when (adopt next)
             (setf scroll-h 0
                   top-f 0
                   (ps:@ image width) 0
                   (ps:@ image height) 0
                   (ps:@ image style display) "none"
                   (ps:@ box style display) "none"
                   (ps:@ frame parent-element scroll-top) 0)))
         (defun place ()
           (unless (and scroll-h (ps:@ image client-height))
             (return-from place))
           (let* ((ih (ps:@ image client-height))
                  (iw (ps:@ image client-width))
                  (h (ps:chain |Math| (max 8 (* height-f ih))))
                  (w (ps:chain |Math| (max 4 (* width-f iw))))
                  (t-pos (* top-f ih))
                  (l-pos (* left-f iw)))
             (when (> (+ t-pos h) ih)
               (setf t-pos (ps:chain |Math| (max 0 (- ih h)))))
             (when (> (+ l-pos w) iw)
               (setf l-pos (ps:chain |Math| (max 0 (- iw w)))))
             (setf (ps:@ box style transform) (+ "translate(" l-pos "px," t-pos "px)")
                   (ps:@ box style width) (+ w "px")
                   (ps:@ box style height) (+ h "px")
                   (ps:@ box style display) "block")
             (when drag
               (return-from place))
             (let ((host (ps:chain document (get-element-by-id "minimap"))))
               (unless (and host (> (ps:@ host client-height) 0))
                 (return-from place))
               (let ((view (ps:@ host client-height))
                     (pad 8)
                     (scroll-top (ps:@ host scroll-top)))
                 (cond ((>= h view)
                        (setf (ps:@ host scroll-top)
                              (ps:chain |Math| (max 0 (- t-pos pad)))))
                       ((< (- t-pos pad) scroll-top)
                        (setf (ps:@ host scroll-top)
                              (ps:chain |Math| (max 0 (- t-pos pad)))))
                       ((> (+ t-pos h pad) (+ scroll-top view))
                        (setf (ps:@ host scroll-top)
                              (- (+ t-pos h pad) view))))))))
         (defun surface (width height)
           (unless (and (= width (ps:@ image width)) (= height (ps:@ image height)))
             (let ((previous nil)
                   (old-width (ps:@ image width))
                   (old-height (ps:@ image height)))
               (when (and (> old-width 0) (> old-height 0)
                          (eql (ps:@ image style display) "block"))
                 (setf previous (ps:chain document (create-element "canvas")))
                 (setf (ps:@ previous width) old-width
                       (ps:@ previous height) old-height)
                 (ps:chain (ps:chain previous (get-context "2d"))
                           (draw-image image 0 0)))
               (setf (ps:@ image width) width
                     (ps:@ image height) height)
               (when previous
                 (ps:chain (ps:chain image (get-context "2d"))
                           (draw-image previous 0 0 width height)))))
           (setf (ps:@ image style display) "block")
           (place)
           (ps:chain image (get-context "2d")))
         (defun sketch (next data)
           (when (and (adopt next) scroll-h (not picture) (not banded)
                      (or (= (ps:@ image width) 0)
                          (eql (ps:@ image style display) "none")))
             (let* ((rects (ps:chain -j-s-o-n (parse data)))
                    (scale (min 1 (/ 480 scroll-w) (/ 4096 scroll-h)))
                    (ctx (surface (max 1 (round (* scale scroll-w)))
                                  (max 1 (round (* scale scroll-h)))))
                    (index 0))
               (setf (ps:@ ctx fill-style) (ps:@ (get-computed-style frame) color))
               (defun lines ()
                 (when (and (= generation next) (not picture) (not banded))
                   (let ((end (min (ps:@ rects length) (+ index 128))))
                     (loop while (< index end)
                           do (let ((r (aref rects index)))
                                (ps:chain ctx (fill-rect (* scale (aref r 0))
                                                         (* scale (aref r 1))
                                                         (* scale (aref r 2))
                                                         (* scale (aref r 3))))
                                (incf index))))
                   (when (< index (ps:@ rects length))
                     (request-animation-frame lines))))
               (setf (ps:@ ctx global-alpha) 0.3)
               (lines))))
         (defun show-image (next url)
           (when (and (adopt next) (not banded)
                      (or (not picture) (/= (ps:@ picture src) url)))
             (let ((source (ps:new (|Image|))))
               (setf picture source
                     (ps:@ source onload)
                     (lambda ()
                       (when (and (eql source picture) (not banded))
                         (let ((ctx (surface (ps:@ source natural-width)
                                             (ps:@ source natural-height))))
                           (setf (ps:@ ctx global-alpha) 1)
                           (ps:chain ctx (draw-image source 0 0)))))
                     (ps:@ source src) url))))
         (defun receive-band (name buffer)
           (unless (and (eql name "nyxt-minimap-band")
                        (>= (ps:@ buffer byte-length) 24))
             (return-from receive-band))
           (let* ((view (ps:new (|DataView| buffer)))
                  (bytes (ps:new (|Uint8Array| buffer))))
             (unless (and (= (ps:chain bytes (at 0)) 78)
                          (= (ps:chain bytes (at 1)) 89)
                          (= (ps:chain bytes (at 2)) 66)
                          (= (ps:chain bytes (at 3)) 68)
                          (= (ps:chain view (get-uint32 4 t)) generation))
               (return-from receive-band))
             (let* ((width (ps:chain view (get-uint32 8 t)))
                    (height (ps:chain view (get-uint32 12 t)))
                    (y (ps:chain view (get-uint32 16 t)))
                    (rows (ps:chain view (get-uint32 20 t)))
                    (had (and (> (ps:@ image width) 0)
                              (eql (ps:@ image style display) "block")))
                    (ctx (surface width height))
                    (pixels (ps:new (|Uint8ClampedArray| buffer 24)))
                    (image (ps:new (|ImageData| pixels width rows))))
               (unless (or banded had)
                 (setf (ps:@ ctx fill-style) "#fff")
                 (ps:chain ctx (fill-rect 0 0 width height)))
               (setf banded t
                     picture nil)
               (setf (ps:@ ctx global-alpha) 1)
               (ps:chain ctx (put-image-data image 0 y)))))
         (defun send-scroll ()
           (setf want t)
           (when sending
             (return-from send-scroll))
           (setf sending t
                 want ps:false)
           (let ((done (lambda ()
                         (setf sending ps:false)
                         (when want
                           (send-scroll)))))
             (ps:chain (fetch scroll (ps:create :mode "no-cors"))
                       (then done done))))
         (defun scroll-from (event)
           (let ((rect (ps:chain frame (get-bounding-client-rect))))
             (unless (ps:@ rect height)
               (return-from scroll-from))
             (let* ((y (ps:chain |Math|
                                 (max 0
                                      (ps:chain |Math|
                                                (min 1 (/ (- (ps:@ event client-y)
                                                             (ps:@ rect top))
                                                          (ps:@ rect height)))))))
                    (next (- (* y scroll-h) (* grab client-h)))
                    (max-y (ps:chain |Math| (max 0 (- scroll-h client-h)))))
               (when (< next 0)
                 (setf next 0))
               (when (> next max-y)
                 (setf next max-y))
               (setf top-f (if scroll-h (/ next scroll-h) 0))
               (place)
               (setf (ps:@ (ps:@ window nyxt-minimap) target) (list scroll-x next))
               (send-scroll))))
         (defun init ()
           (when (and (ps:@ window nyxt-minimap)
                      (eq frame (ps:chain document (get-element-by-id "minimap-frame"))))
             (return-from init))
           (setf frame (ps:chain document (get-element-by-id "minimap-frame"))
                 image (ps:chain document (get-element-by-id "minimap-image"))
                 box (ps:chain document (get-element-by-id "minimap-viewport")))
           (unless (and frame image box)
             (return-from init))
           (setf (ps:@ box style background-color)
                 (+ "color-mix(in srgb, " accent " 28%, transparent)")
                 (ps:@ box style box-shadow)
                 (+ "inset 0 0 0 1px " accent))
           (when (ps:@ window |ResizeObserver|)
             (let ((observer (ps:new (|ResizeObserver| place))))
               (ps:chain observer (observe image))))
           (ps:chain frame
                     (add-event-listener "dragstart"
                                         (lambda (event)
                                           (ps:chain event (prevent-default)))))
           (ps:chain frame
                     (add-event-listener
                      "pointerdown"
                      (lambda (event)
                        (ps:chain event (prevent-default))
                        (let* ((rect (ps:chain frame (get-bounding-client-rect)))
                               (local (- (ps:@ event client-y) (ps:@ rect top)))
                               (box-top (* top-f (ps:@ rect height)))
                               (box-h (ps:chain |Math|
                                               (max 8 (* height-f (ps:@ rect height))))))
                          (setf grab (if (and (>= local box-top)
                                              (<= local (+ box-top box-h))
                                              (> box-h 0))
                                         (/ (- local box-top) box-h)
                                         0.5)
                                drag t)
                          (when (ps:@ frame set-pointer-capture)
                            (ps:chain frame (set-pointer-capture (ps:@ event pointer-id))))
                          (scroll-from event)))))
           (ps:chain frame
                     (add-event-listener "pointermove"
                                         (lambda (event)
                                           (when drag
                                             (scroll-from event)))))
           (let ((end (lambda ()
                        (setf drag ps:false))))
             (ps:chain frame (add-event-listener "pointerup" end))
             (ps:chain frame (add-event-listener "pointercancel" end)))
           (setf (ps:@ window cl-cef-bytes) receive-band
                 (ps:@ window nyxt-minimap)
                 (ps:create clear clear
                            adopt adopt
                            sketch sketch
                            show-image show-image
                            show-viewport (lambda (next top height left width sh ch sw)
                                            (when (adopt next)
                                              (setf scroll-h sh
                                                    client-h ch
                                                    scroll-w sw
                                                    scroll-x (* left sw))
                                              (unless drag
                                                (setf top-f top
                                                      height-f height
                                                      left-f left
                                                      width-f width)
                                                (place))))
                            :target nil)))
         (defun boot (tries)
           (when (and (not (ps:chain document (get-element-by-id "minimap-frame")))
                      (< tries 120))
             (request-animation-frame (lambda () (boot (+ tries 1))))
             (return-from boot))
           (init))
         (boot 0))))))

(-> minimap-script-ready-p (minimap-panel) boolean)
(defun minimap-script-ready-p (panel)
  "Whether PANEL's document has the minimap script and canvas."
  (eq t (ffi-buffer-evaluate-javascript
         panel
         (ps:ps (if (and (ps:@ window nyxt-minimap)
                         (ps:chain document (get-element-by-id "minimap-image")))
                    t
                    nil)))))

(-> minimap-await-ready (minimap-panel) t)
(defun minimap-await-ready (panel)
  "Mark PANEL ready once its script is in the document."
  (run-thread "minimap-ready"
    (loop repeat 40
          until (or (closed-p panel) (dead-buffer-p panel) (ready-p panel))
          do (sleep 0.1)
             (when (and (not (ready-p panel))
                        (minimap-script-ready-p panel))
               (setf (ready-p panel) t)
               (minimap-kick panel :image t)
               (return))))
  nil)

(-> minimap-install-ui (minimap-panel) t)
(defun minimap-install-ui (panel)
  "Start PANEL's script and follow the mapped page.
The page markup is inserted as HTML, which does not run a script element, so
the script is evaluated on its own. Loading the panel clears its `lisp'
callbacks, so this also puts the scroll reporter back."
  (unless (or (closed-p panel) (dead-buffer-p panel))
    (let* ((accent (or (and *browser*
                            (theme *browser*)
                            (theme:action-color (theme *browser*)))
                       "#37A8E4"))
           (scroll-url (minimap-url panel "minimap-scroll" "minimap-scroll"
                                    (lambda () (minimap-kick panel :scroll t))))
           (page (mapped-page panel)))
      (setf (ready-p panel) nil)
      (ffi-buffer-evaluate-javascript-async
       panel
       (minimap-panel-script scroll-url accent))
      (minimap-await-ready panel)
      (when (minimap-mappable-p page)
        (minimap-install-scroll panel page))))
  nil)

(defmethod on-signal-load-finished :after ((panel minimap-panel) url title)
  "Install the minimap script once the panel document is in place."
  (declare (ignore url title))
  (minimap-install-ui panel))

(-> minimap-showing-p (minimap-panel) boolean)
(defun minimap-showing-p (panel)
  "Whether PANEL is already showing the minimap page."
  (eq 'minimap (ignore-errors (internal-page-name (url panel)))))

(defmethod panel-header-html ((panel minimap-panel))
  "The glyph in assets/glyphs/minimap.svg. The word does not fit the default panel width."
  (declare (ignore panel))
  (or (gethash "minimap.svg" *static-data*)
      (setf (gethash "minimap.svg" *static-data*)
            (alex:read-file-into-string
             (asdf:system-relative-pathname :nyxt "assets/glyphs/minimap.svg")))))

(define-internal-page minimap ()
    (:title "Minimap")
  "Show the page beside this panel and mark the region on screen."
  (spinneret:with-html-string
    (:nstyle
      '("#nyxt-panel-content:has(#minimap)"
        :overflow "hidden")
      '("#minimap"
        :position "absolute"
        :top "36px"
        :right "0"
        :bottom "0"
        :left "0"
        :overflow-x "hidden"
        :overflow-y "auto"
        :user-select "none")
      '("#minimap-frame"
        :position "relative"
        :width "100%"
        :cursor "pointer"
        :touch-action "none"
        :-webkit-user-drag "none")
      '("#minimap-image"
        :display "none"
        :width "100%"
        :height "auto"
        :pointer-events "none"
        :-webkit-user-drag "none")
      '("#minimap-viewport"
        :position "absolute"
        :top "0"
        :left "0"
        :display "none"
        :box-sizing "border-box"
        :overflow "hidden"
        :border-radius "2px"
        :pointer-events "none"))
    (:div :id "minimap"
          (:div :id "minimap-frame"
                (:canvas :id "minimap-image")
                (:div :id "minimap-viewport")))))

