;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt)

(defmacro define-ffi-generic (name arguments &body options)
  "Like `defgeneric' but export NAME and define default dummy method if none is provided.
If the `:setter-p' option is non-nil, then a dummy setf method is defined."
  (let* ((methods (sera:filter (sera:eqs :method) options :key #'first))
         (setter? (assoc-value options :setter-p))
         (normalized-options (set-difference options methods :key #'first))
         (normalized-options (setf (assoc-value normalized-options :setter-p) nil)))
    `(progn
       (export-always ',name)
       (prog1
           (defgeneric ,name (,@arguments)
             ,@(if methods
                   methods
                   `((:method (,@arguments)
                       (declare (ignore ,@(set-difference arguments lambda-list-keywords))))))
             ,@normalized-options)
         ,(when setter?
            `(defmethod (setf ,name) (value ,@arguments)
               (declare (ignore value ,@arguments))))))))

(defvar *window-delete-lock* (bt:make-lock "nyxt-window-delete"))

(define-ffi-generic ffi-window-delete (window)
  (:method :around ((window window))
    (let ((sole-p nil))
      (prog1
          (bt:with-lock-held (*window-delete-lock*)
            (when *browser*
              (with-slots (windows last-active-window) *browser*
                (cond ((not (gethash (id window) windows))
                       nil)
                      ((or *quitting-nyxt-p*
                           (> (hash-table-count windows) 1))
                       (remove-setf-handlers (status-buffer window))
                       (dolist (panel (panel-buffers window))
                         (ignore-errors (ffi-remove-panel-buffer window panel))
                         (ignore-errors (ffi-buffer-delete panel))
                         (buffer-delete (id panel)))
                       (setf (panel-buffers window) '())
                       (hooks:run-hook (window-delete-hook window) window)
                       (remhash (id window) windows)
                       (call-next-method)
                       (when (eq last-active-window window)
                         (setf last-active-window (first (window-list))))
                       (setf (active-prompt-buffers window) '())
                       t)
                      (t
                       (setf sole-p t)
                       nil)))))
        (when sole-p
          (quit)))))
  (:documentation "Delete WINDOW.
Page buffers that WINDOW was showing stay in the browser and can be shown in
another window. Status, message, and prompt views that belong to WINDOW are
closed with it.
When WINDOW is the last one, quit Nyxt."))

(define-ffi-generic ffi-window-fullscreen (window &key &allow-other-keys)
  (:method :around ((window window) &key (user-event-p t) &allow-other-keys)
    (let ((was-fullscreen-p (fullscreen-p window)))
      (when (or user-event-p (not was-fullscreen-p))
        (setf (fullscreen-p window) t))
      (when user-event-p (call-next-method))))
  (:documentation "Set fullscreen WINDOW state on.
USER-EVENT-P helps to distinguish events requested by the user or
renderer (e.g. fullscreen a video stream)."))
(define-ffi-generic ffi-window-unfullscreen (window &key &allow-other-keys)
  (:method :around ((window window) &key (user-event-p t) &allow-other-keys)
    (let ((was-fullscreen-p (fullscreen-p window)))
      (when (or user-event-p was-fullscreen-p)
        (setf (fullscreen-p window) nil))
      (when user-event-p
        (setf (fullscreen-before-page-p window) nil)
        (call-next-method))))
  (:documentation "Set fullscreen WINDOW state off.
See `ffi-window-fullscreen'."))

(define-ffi-generic ffi-window-maximize (window &key &allow-other-keys)
  (:method :around ((window window) &key (user-event-p t) &allow-other-keys)
    (setf (slot-value window 'maximized-p) t)
    (when user-event-p (call-next-method)))
  (:documentation "Set WINDOW to a maximized state.
USER-EVENT-P helps to distinguish events requested by the user or renderer."))
(define-ffi-generic ffi-window-unmaximize (window &key &allow-other-keys)
  (:method :around ((window window) &key (user-event-p t) &allow-other-keys)
    (setf (slot-value window 'maximized-p) nil)
    (when user-event-p (call-next-method)))
  (:documentation "Set WINDOW to an unmaximized state.
See `ffi-window-maximize'."))

(define-ffi-generic ffi-buffer-url (buffer)
  (:documentation "Return the URL associated with BUFFER as a `quri:uri'.
This is used to set the BUFFER `url' slot."))
(define-ffi-generic ffi-buffer-title (buffer)
  (:documentation "Return a string corresponding to the BUFFER's title."))

(define-ffi-generic ffi-window-to-foreground (window)
  (:method ((window t))
    (setf (slot-value *browser* 'last-active-window) window))
  (:documentation "Show WINDOW in the foreground.
The specialized method must invoke `call-next-method' last."))

(define-ffi-generic ffi-window-title (window)
  (:setter-p t)
  (:documentation "Return a string corresponding to the WINDOW's title.
Setf-able."))

(define-ffi-generic ffi-window-active (browser)
  (:method :around ((browser t))
    (setf (slot-value browser 'last-active-window)
          (call-next-method)))
  (:method ((browser t))
    (or (find (slot-value browser 'last-active-window) (window-list))
        (first (window-list))))
  (:documentation "Return the focused window.

The specialized method must fallback on the primary method below, as to account
for the case when the renderer reports that none of the windows are focused.

The `:around' method ensures that `last-active-window' is set."))

(define-ffi-generic ffi-add-panel-buffer (window buffer side width)
  (:documentation "Show BUFFER beside WINDOW's page.
SIDE is `:left' or `:right'. WIDTH is the strip's width in pixels.
The strip is as tall as the page. A window holds any number of them.
Status and message bars stay full width."))

(define-ffi-generic ffi-remove-panel-buffer (window buffer)
  (:documentation "Take BUFFER off WINDOW.
The buffer stays alive. `ffi-add-panel-buffer' shows it again."))

(define-ffi-generic on-signal-focus (buffer)
  (:method ((buffer buffer))
    (when-let ((window (window buffer)))
      (setf (keyboard-buffer window) buffer))
    buffer)
  (:documentation "Record that BUFFER's view has keyboard focus.
The renderer calls this from its own focus signal.
Key presses are delivered to that view."))

(define-ffi-generic ffi-window-set-buffer (window buffer &key focus)
  (:method :around ((window window) (buffer buffer) &key focus &allow-other-keys)
    (unless (dead-buffer-p buffer)
      (when (include-in-buffer-list-p buffer)
        (when-let ((other-window (find buffer (remove window (window-list))
                                       :key #'buffer)))
          (ffi-window-set-buffer other-window (background-buffer) :focus nil)))
      (hooks:run-hook (window-set-buffer-hook window) window buffer)
      (when focus
        (setf (last-access buffer) (time:now)))
      (call-next-method)
      buffer))
  (:method :after ((window window) (buffer buffer) &key (focus t) &allow-other-keys)
    (unless (dead-buffer-p buffer)
      (setf (buffer window) buffer)
      (when focus
        (on-signal-focus buffer))))
  (:documentation "Return BUFFER and display it in WINDOW as a side effect.
When FOCUS is non-nil, the default, BUFFER receives keyboard focus.
Run `window-set-buffer-hook' over WINDOW and BUFFER before proceeding."))

(define-ffi-generic ffi-focus-buffer (buffer)
  (:documentation "Return BUFFER and focus it as a side effect."))

(define-ffi-generic ffi-height (object)
  (:setter-p t)
  (:documentation "Return the OBJECT's height in pixels.
Dispatches over `window' and classes inheriting from `buffer'.
Usually setf-able."))
(define-ffi-generic ffi-width (object)
  (:setter-p t)
  (:documentation "Return the OBJECT's width in pixels.
Dispatches over `window' and classes inheriting from `buffer'.
Usually setf-able."))

(define-ffi-generic ffi-buffer-initialize-foreign-object (buffer)
  (:documentation "Create and configure the foreign object for a given buffer.
Create the foreign objects necessary for rendering the buffer."))

(define-ffi-generic ffi-buffer-delete (buffer)
  (:method ((buffer buffer))
    (hooks:run-hook (buffer-delete-hook buffer) buffer)
    (when (modable-buffer-p buffer)
      (dolist (mode (copy-list (enabled-modes buffer)))
        (with-protect ("Error while disabling ~a: ~a" mode :condition)
          (disable mode)))
      (setf (modes buffer) '()
            (page-mode buffer) nil))
    (sera:synchronized ((lisp-url-callbacks buffer))
      (clrhash (lisp-url-callbacks buffer)))
    (when (document-buffer-p buffer)
      (setf (slot-value buffer 'document-model) nil))
    (when (web-buffer-p buffer)
      (setf (keywords buffer) nil))
    (let ((parent-window (find buffer (window-list) :key 'buffer)))
      (when parent-window
        (let ((replacement-buffer (background-buffer)))
          (ffi-window-set-buffer parent-window replacement-buffer))))
    (add-to-recent-buffers buffer)
    (buffer-delete (id buffer))
    (when (next-method-p)
      (call-next-method)))
  (:documentation "Delete BUFFER."))

(define-ffi-generic ffi-buffer-load (buffer url)
  (:method ((buffer buffer) url)
    (when-let ((url
                (ignore-errors
                 (handler-bind
                     ((error (lambda (c)
                               (log:error "In `buffer-load-hook': ~a" c))))
                   (hooks:run-hook (slot-value buffer 'buffer-load-hook)
                                   (url url))))))
      (check-type url quri:uri)
      (cond
        ((equal "javascript" (quri:uri-scheme url))
         (ffi-buffer-evaluate-javascript
          buffer (quri:url-decode (quri:uri-path url))))
        (t
         (sera:synchronized ((lisp-url-callbacks buffer))
           (clrhash (lisp-url-callbacks buffer)))
         (call-next-method))))
    buffer)
  (:documentation "Load URL into BUFFER through the renderer."))

(define-ffi-generic ffi-buffer-reload (buffer)
  (:documentation "Reload BUFFER via the renderer and return it."))

(define-ffi-generic ffi-buffer-load-alternate-html (buffer html-content content-url url)
  (:documentation "Load HTML-CONTENT for CONTENT-URL into BUFFER through the renderer.
Meant to display page-loading errors."))

(define-ffi-generic ffi-register-custom-scheme (scheme)
  (:documentation "Register internal custom SCHEME.
See `scheme'."))

(define-ffi-generic ffi-buffer-evaluate-javascript (buffer javascript &optional world-name)
  (:documentation "Evaluate JAVASCRIPT, encoded as a string, in BUFFER."))
(define-ffi-generic ffi-buffer-evaluate-javascript-async (buffer javascript &optional world-name)
  (:documentation "Asynchronous version of `ffi-buffer-evaluate-javascript'."))

(define-ffi-generic ffi-buffer-capture-snapshot
    (buffer &key beyond-viewport-p max-width max-height quality)
  (:method ((buffer t) &key beyond-viewport-p max-width max-height quality)
    (declare (ignore beyond-viewport-p max-width max-height quality))
    nil)
  (:documentation "Return lossy WebP bytes of BUFFER's page, or NIL.
BEYOND-VIEWPORT-P is the whole document, scaled to fit MAX-WIDTH and
MAX-HEIGHT. Otherwise the image is the visible page."))

(export-always 'update-visible-snapshot)
(-> update-visible-snapshot (web-buffer &key (:quality integer) (:expected-load t)) t)
(defun update-visible-snapshot (buffer &key (quality 80) (expected-load (snapshot-load buffer)))
  "Store a lossy WebP of BUFFER's visible page in `visible-snapshot'.
Return the bytes, or NIL if EXPECTED-LOAD is no longer current or capture fails."
  (when (and (eq expected-load (snapshot-load buffer)) (not (dead-buffer-p buffer)))
    (let ((bytes (ffi-buffer-capture-snapshot buffer :quality quality)))
      (when (and (vectorp bytes) (plusp (length bytes))
                 (eq expected-load (snapshot-load buffer)) (not (dead-buffer-p buffer)))
        (setf (visible-snapshot buffer) bytes)))))

(export-always 'update-document-snapshot)
(-> update-document-snapshot (web-buffer &key (:max-width integer)
                                         (:max-height integer)
                                         (:quality integer)
                                         (:wanted-p function))
    t)
(defun update-document-snapshot (buffer &key (max-width 480) (max-height 4096) (quality 80)
                                        (wanted-p (constantly t)))
  "Store a lossy WebP of BUFFER's whole document in `document-snapshot'.
The document is painted offscreen and scaled to fit MAX-WIDTH and MAX-HEIGHT.
Return the bytes, or NIL if the load changes, capture fails, or the zero-argument
predicate WANTED-P returns false before or after capture."
  (let ((load (snapshot-load buffer)))
    (when (and (eq :finished (status buffer)) (not (dead-buffer-p buffer)) (funcall wanted-p))
      (let ((bytes (ffi-buffer-capture-snapshot buffer
                                                :beyond-viewport-p t
                                                :max-width max-width
                                                :max-height max-height
                                                :quality quality)))
        (when (and (vectorp bytes) (plusp (length bytes)))
          (sera:synchronized (buffer)
            (when (and (eq load (snapshot-load buffer)) (eq :finished (status buffer))
                       (not (dead-buffer-p buffer))
                       (funcall wanted-p))
              (setf (document-snapshot buffer) bytes))))))))

(export-always '*load-viewport-receiver*)
(defvar *load-viewport-receiver* nil
  "Function to receive the viewport bytes from the current load, or NIL.")

(defmethod (setf status) :before (status (buffer web-buffer))
  (declare (ignore status))
  (sera:synchronized (buffer)
    (setf (snapshot-load buffer) (list nil))))

(defmethod (setf status) :after (status (buffer web-buffer))
  (unless (eq status :finished)
    (setf (document-snapshot buffer) nil)))

(-> dispatch-buffer-load-finished (web-buffer (maybe quri:uri) (maybe string) t) t)
(defun dispatch-buffer-load-finished (buffer url title load)
  "Signal that BUFFER loaded URL and capture its viewport if LOAD is still current.
The renderer takes LOAD from `snapshot-load' before queuing the load-finished worker."
  (let ((*load-viewport-receiver* nil))
    (on-signal-load-finished buffer url title)
    (when (and (eq load (snapshot-load buffer))
               url (not (panel-buffer-p buffer))
               (not (string= (quri:uri-scheme url) "about")))
      (let ((receive *load-viewport-receiver*))
        (run-thread "buffer-snapshots"
          (sleep 0.25)
          (when (and (eq :finished (status buffer)) (url-equal url (url buffer)))
            (when-let ((bytes (update-visible-snapshot buffer :expected-load load)))
              (funcall* receive bytes))))))))

(define-ffi-generic ffi-buffer-clear-document-bands (buffer)
  (:method ((buffer t))
    nil)
  (:documentation "Stop sending document-preview bands from BUFFER."))

(define-ffi-generic ffi-buffer-add-document-band (buffer panel generation)
  (:method ((buffer t) panel generation)
    (declare (ignore panel generation))
    nil)
  (:documentation "Send later preview bands from BUFFER to PANEL, tagged with GENERATION."))

(define-ffi-generic ffi-buffer-cancel-document-snapshot (buffer)
  (:method ((buffer t))
    nil)
  (:documentation "Stop the document capture of BUFFER."))

(define-ffi-generic ffi-buffer-post-bytes (buffer name octets &key start end)
  (:method ((buffer t) name octets &key start end)
    (declare (ignore name octets start end))
    nil)
  (:documentation "Send OCTETS to BUFFER's page on channel NAME.
START and END bound the slice. The page function `window.clCefBytes' receives
NAME and an ArrayBuffer. Return T when the renderer accepted the bytes."))

(define-ffi-generic ffi-buffer-set-background-color (buffer color)
  (:documentation "Set the color BUFFER shows before its document paints.
COLOR is a CSS color."))

(define-ffi-generic ffi-buffer-set-insets (buffer &key top left bottom right)
  (:method ((buffer t) &key (top 0) (left 0) (bottom 0) (right 0))
    (declare (ignore top left bottom right))
    nil)
  (:documentation "Shrink BUFFER's web view by TOP, LEFT, BOTTOM, and RIGHT pixels.
The margin around the web view shows BUFFER's background color."))

(define-ffi-generic ffi-buffer-set-corner-radius (buffer radius)
  (:method ((buffer t) radius)
    (declare (ignore radius))
    nil)
  (:documentation "Round BUFFER's web view corners by RADIUS pixels.
RADIUS 0 restores square corners."))

(define-ffi-generic ffi-buffer-set-background-blur (buffer radius)
  (:method ((buffer t) radius)
    (declare (ignore radius))
    nil)
  (:documentation "Blur the compositor backdrop behind BUFFER by RADIUS pixels.
RADIUS 0 disables backdrop blur."))

(define-ffi-generic ffi-buffer-set-safe-area-insets (buffer &key top left bottom right)
  (:method ((buffer t) &key (top 0) (left 0) (bottom 0) (right 0))
    (declare (ignore top left bottom right))
    nil)
  (:documentation "Push BUFFER's viewport layout inward by TOP, LEFT, BOTTOM, and RIGHT pixels."))

(define-ffi-generic ffi-window-set-viewport-frame (window
                                                   &key enabled-p top left bottom right
                                                   corner-radius blur-radius
                                                   tint-color tint-alpha
                                                   border-color border-alpha)
  (:method ((window t)
            &key enabled-p top left bottom right corner-radius blur-radius
            tint-color tint-alpha border-color border-alpha)
    (declare (ignore enabled-p top left bottom right corner-radius blur-radius
                     tint-color tint-alpha border-color border-alpha))
    nil)
  (:documentation "Configure WINDOW's frosted ambient frame and rounded page viewport cutout."))

(define-ffi-generic ffi-buffer-add-user-style (buffer style)
  (:documentation "Apply the CSS style to BUFFER."))
(define-ffi-generic ffi-buffer-remove-user-style (buffer style)
  (:documentation "Remove the STYLE installed with `ffi-buffer-add-user-style'."))

(define-ffi-generic ffi-buffer-add-user-script (buffer user-script)
  (:documentation "Install the JAVASCRIPT into the BUFFER web view."))
(define-ffi-generic ffi-buffer-remove-user-script (buffer script)
  (:documentation "Remove the SCRIPT installed with `ffi-buffer-add-user-script'."))

(define-ffi-generic ffi-buffer-smooth-scrolling-enabled-p (buffer)
  (:setter-p t)
  (:documentation "Return non-nil when smooth scrolling is enabled in BUFFER.
Setf-able."))
(define-ffi-generic ffi-buffer-media-enabled-p (buffer)
  (:setter-p t)
  (:documentation "Return non-nil when video and audio playback are enabled in BUFFER.
Setf-able."))
(define-ffi-generic ffi-buffer-auto-load-image-enabled-p (buffer)
  (:setter-p t)
  (:documentation "Return non-nil when images are displayed in BUFFER.
Setf-able."))
(define-ffi-generic ffi-buffer-dark-mode-enabled-p (buffer)
  (:setter-p t)
  (:documentation "Return non-nil when BUFFER darkens page content.
Setf-able. A true value asks the page for its own dark theme, then darkens a
page that is still light. A false value restores the page."))
(define-ffi-generic ffi-buffer-blocked-hosts (buffer)
  (:setter-p t)
  (:documentation "Host names BUFFER refuses to load.
The value is a list of host names. Setf replaces the whole list. NIL loads
every host. The request host is matched exactly, ignoring case, so
\"example.com\" does not block \"ads.example.com\". A port, a trailing dot,
and surrounding brackets are ignored. Both renderers enforce this list before
the request is used."))
(define-ffi-generic ffi-buffer-sound-enabled-p (buffer)
  (:setter-p t)
  (:documentation "Return non-nil when the sound is enabled in BUFFER.
Setf-able."))

(define-ffi-generic ffi-buffer-download (buffer url)
  (:documentation "Download URL using the BUFFER web view."))

(define-ffi-generic ffi-buffer-zoom-ratio (buffer)
  (:method ((buffer t))
    (ps-eval :buffer buffer (ps:chain document body style zoom)))
  (:documentation "Return the zoom level of the document.
Setf-able."))
(defmethod (setf ffi-buffer-zoom-ratio) (value (buffer t))
  "Use JavaScript, if the renderer does not allow zooming natively."
  (ps-eval :buffer buffer
    (ps:let ((style (ps:chain document body style)))
      (setf (ps:@ style zoom)
            (ps:lisp value)))))
(defmethod (setf ffi-buffer-zoom-ratio) :after (value (buffer document-buffer))
  (setf (slot-value buffer 'zoom-ratio) value))

(define-ffi-generic ffi-buffer-get-document (buffer)
  (:method ((buffer t))
    (ps-labels :buffer buffer
      ((get-html
        (start end)
        (ps:chain document document-element |innerHTML| (slice (ps:lisp start)
                                                               (ps:lisp end))))
       (get-html-length
        ()
        (ps:chain document document-element |innerHTML| length)))
      (let ((slice-size 10000))
        (reduce #'str:concat
                (loop for i from 0 to (truncate (get-html-length)) by slice-size
                      collect (get-html i (+ i slice-size)))))))
  (:documentation "Return the BUFFER raw HTML as a string."))

(define-ffi-generic ffi-within-renderer-thread (thunk)
  (:method ((thunk t))
    (funcall thunk))
  (:documentation "Run THUNK (a lambda of no argument) in the renderer's thread.
It is particularly useful for renderer procedures required to be executed in
specific threads."))

(define-ffi-generic ffi-kill-browser (browser)
  (:documentation "Terminate the renderer process."))

(define-ffi-generic ffi-clear-cache (browser)
  (:documentation "Clear the HTTP cache held by BROWSER's renderer."))

(define-command-global clear-renderer-cache ()
  "Clear the renderer's HTTP cache."
  (ffi-clear-cache *browser*)
  (echo "Renderer cache cleared."))

(define-ffi-generic ffi-initialize (browser urls startup-timestamp)
  (:method ((browser t) urls startup-timestamp)
    (finalize-startup browser urls startup-timestamp))
  (:documentation "Renderer-specific initialization.
A specialization of this method must call `call-next-method' to conclude the
startup routine."))

(define-ffi-generic ffi-inspector-show (buffer)
  (:documentation "Show the renderer built-in inspector."))

(define-ffi-generic ffi-print-status (status html-body)
  (:method ((status-buffer t) html-body)
    (html-write (spinneret:with-html-string
                  (:head (:nstyle (style status-buffer)))
                  (:body (:raw html-body)))
                status-buffer))
  (:documentation "Display status buffer according to HTML-BODY.
The `style' of the `status-buffer' is honored."))

(define-ffi-generic ffi-print-message (message html-body)
  (:method ((message-buffer t) html-body)
    (html-write (spinneret:with-html-string
                  (:head (:nstyle (style message-buffer)))
                  (:body (:raw html-body)))
                message-buffer))
  (:documentation "Print HTML-BODY in the WINDOW's message buffer.
The `style' of the `message-buffer' is honored."))

(define-ffi-generic ffi-buffer-cookie-policy (buffer)
  (:setter-p t)
  (:documentation "Return the cookie policy.
Setf-able.  Valid values are determined by the `cookie-policy' type."))

(define-ffi-generic ffi-focused-p (buffer)
  (:documentation "Return non-nil when BUFFER is focused."))

(define-ffi-generic ffi-buffer-geometry (buffer)
  (:documentation "Return BUFFER's rectangle in its window.
The list is (X Y WIDTH HEIGHT), in pixels from the window's top-left corner.
Return nil when BUFFER has no view."))

(defun buffer-selection-text (buffer)
  "Return the selected text in BUFFER.
Input and textarea selections are included; `window.getSelection' misses those."
  (let ((value (ignore-errors
                (ffi-buffer-evaluate-javascript
                 buffer
                 "(function(){var el=document.activeElement;if(el&&(el.tagName==='INPUT'||el.tagName==='TEXTAREA')&&typeof el.selectionStart==='number'){return String(el.value||'').slice(el.selectionStart,el.selectionEnd);}var selection=window.getSelection();return selection?selection.toString():'';})()"))))
    (cond
      ((stringp value) value)
      ((and (consp value) (stringp (first value))) (first value))
      (t ""))))

(define-ffi-generic ffi-buffer-copy (buffer &optional text)
  (:method :around ((buffer t) &optional text)
    (declare (ignore text))
    ;; Save the top of clipboard before it's overridden.
    (ring-insert-clipboard (clipboard-ring *browser*))
    (sera:lret ((result (call-next-method)))
      (ring-insert-clipboard (clipboard-ring *browser*))))
  (:method ((buffer t) &optional (text nil text-provided-p))
    (let ((input (if text-provided-p text (buffer-selection-text buffer))))
      (when (or text-provided-p (and (stringp input) (not (uiop:emptyp input))))
        (copy-to-clipboard input)
        (echo "~s copied to clipboard." input))
      input))
  (:documentation "Copy selected text in BUFFER to the system clipboard.
If TEXT is provided, add it to system clipboard instead of selected text.
Should return the copied text or NIL, if something goes wrong."))

(define-ffi-generic ffi-buffer-paste (buffer &optional text)
  ;; While it may sound counterintuitive, it helps to keep track of the system
  ;; clipboard, both in Nyxt->OS and OS->Nyxt directions.
  (:method :around ((buffer t) &optional text)
    (declare (ignore text))
    ;; Save the top of clipboard before it's overridden.
    (ring-insert-clipboard (clipboard-ring *browser*))
    (sera:lret ((result (call-next-method)))
      (ring-insert-clipboard (clipboard-ring *browser*))))
  (:method ((buffer t) &optional (text nil text-provided-p))
    (ps-labels :buffer buffer
      ((paste
        (&optional (input-text (ring-insert-clipboard (clipboard-ring *browser*))))
        (let ((active-element (nyxt/ps:active-element document))
              (tag (ps:@ (nyxt/ps:active-element document) tag-name))
              (text-to-paste (or (ps:lisp input-text)
                                 (ps:chain navigator clipboard (read-text)))))
          (when (nyxt/ps:element-editable-p active-element)
            (nyxt/ps:insert-at active-element text-to-paste))
          text-to-paste)))
      (if text-provided-p
          (paste text)
          (paste))))
  (:documentation "Paste the last clipboard entry into BUFFER.
If TEXT is provided, paste it instead."))

(define-ffi-generic ffi-buffer-cut (buffer)
  (:method :around ((buffer t))
    ;; Save the top of clipboard before it's overridden.
    (ring-insert-clipboard (clipboard-ring *browser*))
    (sera:lret ((result (call-next-method)))
      (ring-insert-clipboard (clipboard-ring *browser*))))
  (:method ((buffer t))
    (ps-labels :buffer buffer
      ((cut
        ()
        (let ((active-element (nyxt/ps:active-element document)))
          (when (nyxt/ps:element-editable-p active-element)
            (let ((selection-text (ps:chain window (get-selection) (to-string))))
              (nyxt/ps:insert-at active-element "")
              selection-text)))))
      (sera:lret ((input (cut)))
        (when input
          (copy-to-clipboard input)
          (echo "Text cut: ~s" input)))))
  (:documentation "Cut selected text in BUFFER to the system clipboard.
Return the text cut."))

(define-ffi-generic ffi-buffer-select-all (buffer)
  (:method ((buffer t))
    (ps-eval :async t :buffer buffer
      (let ((active-element (nyxt/ps:active-element document)))
        (when (nyxt/ps:element-editable-p active-element)
          (ps:chain active-element (set-selection-range 0 (ps:@ active-element value length)))))))
  (:documentation "Select all text in BUFFER web view."))

(define-ffi-generic ffi-buffer-undo (buffer)
  (:documentation "Undo the last text edit performed in BUFFER's web view."))

(define-ffi-generic ffi-buffer-redo (buffer)
  (:documentation "Redo the last undone text edit performed in BUFFER's web view."))

(define-ffi-generic ffi-buffer-navigate-backwards (buffer)
  (:method ((buffer t))
    (ps-eval :async t :buffer buffer
      (ps:chain history (back))))
  (:documentation "Navigate backwards in the history."))

(define-ffi-generic ffi-buffer-navigate-forwards (buffer)
  (:method ((buffer t))
    (ps-eval :async t :buffer buffer
      (ps:chain history (forward))))
  (:documentation "Navigate forwards in the history."))

;; TODO: Move to alists for arbitrary number of params?
(defvar *context-menu-commands* (make-hash-table :test #'equal)
  "A hash table from labels to context menu commands.
Once a context menu appears, those commands will be added to it as actions with
the labels they have as hash keys.")

;; TODO: Add TEST arg to decide on whether to display?
(define-ffi-generic ffi-add-context-menu-command (command label)
  (:method ((command command) (label string))
    (setf (gethash label *context-menu-commands*)
          command))
  (:method ((command list) (label string))
    (flet ((thing->function (thing)
             (typecase thing
               (symbol (symbol-function thing))
               (function thing))))
      (setf (gethash label *context-menu-commands*)
            (mapcar (lambda (pair)
                      ;; Convert to an undotted alist.
                      (match pair
                        ((cons command (list label))
                         (list (thing->function command) label))
                        ((cons command label)
                         (list (thing->function command) label))))
                    command))))
  (:method ((command function) (label string))
    (setf (gethash label *context-menu-commands*)
          command))
  (:method ((command symbol) (label string))
    (ffi-add-context-menu-command (symbol-function command) label))
  (:documentation "Add COMMAND as accessible in context menus with LABEL displayed for it.
COMMAND can be a:
- `command',
- `function',
- symbol naming either a command or function,
- or an alist (dotted or undotted) of COMMAND (any of above types, but not list)
  to LABEL pairs.

In case COMMAND is an alist, every command in this alist is bound to its own
label, and all of those are available under LABEL-named submenu.

Example:

\(ffi-add-context-menu-command
 (list (list 'reload-current-buffer \"Reload it\")
       (list 'delete-current-buffer \"Delete it\"))
 \"Buffer actions\")"))


;;; Signals

(define-ffi-generic on-signal-notify-uri (object url)
  (:method ((buffer buffer) no-url)
    (declare (ignore no-url))
    ;; Need to run the mode-specific actions first so that modes can modify the
    ;; behavior of buffer.
    (dolist (mode (enabled-modes buffer))
      (on-signal-notify-uri mode (url buffer)))
    (let ((view-url (ffi-buffer-url buffer)))
      (unless (or (load-failed-p buffer)
                  (url-empty-p view-url))
        ;; When a buffer fails to load and `ffi-buffer-url' returns an empty
        ;; URL, we don't set (url buffer) to keep access to the old value.
        (setf (url buffer) (ffi-buffer-url buffer))))
    (url buffer))
  (:method ((mode mode) url)
    url)
  (:documentation "Invoked when URL changes in OBJECT.
Dispatches on buffers and modes."))

(define-ffi-generic on-signal-notify-title (object title)
  (:method ((buffer buffer) no-title)
    (declare (ignore no-title))
    (setf (title buffer) (ffi-buffer-title buffer))
    (dolist (mode (enabled-modes buffer))
      (on-signal-notify-title mode (url buffer)))
    (title buffer))
  (:method ((mode mode) title)
    (on-signal-notify-uri mode (url (buffer mode)))
    title)
  (:documentation "Invoked when page TITLE is set in OBJECT.
Dispatches on buffers and modes."))

;; See https://webkitgtk.org/reference/webkit2gtk/stable/WebKitWebView.html#WebKitLoadEvent
(define-ffi-generic on-signal-load-started (object url)
  (:method ((buffer buffer) url)
    (dolist (mode (enabled-modes buffer))
      (on-signal-load-started mode url)))
  (:method ((mode mode) url)
    url)
  (:documentation "Invoked when URL starts loading in OBJECT.
Dispatches on buffers and modes."))

(define-ffi-generic on-signal-load-redirected (object url)
  (:method ((buffer buffer) url)
    (dolist (mode (enabled-modes buffer))
      (on-signal-load-redirected mode url)))
  (:method ((mode mode) url)
    url)
  (:documentation "Invoked when the request gets redirected to URL in OBJECT.
Dispatches on buffers and modes."))

(define-ffi-generic on-signal-load-canceled (object url)
  (:method ((buffer buffer) url)
    (dolist (mode (enabled-modes buffer))
      (on-signal-load-canceled mode url)))
  (:method ((mode mode) url)
    url)
  (:documentation "Invoked when URL loading is canceled in OBJECT.
Dispatches on buffers and modes."))

(define-ffi-generic on-signal-load-committed (object url)
  (:method ((buffer buffer) url)
    (dolist (mode (enabled-modes buffer))
      (on-signal-load-committed mode url)))
  (:method ((mode mode) url)
    url)
  (:documentation "Invoked when URL loading is approved in OBJECT.
Dispatches on buffers and modes."))

(defgeneric retain-lisp-callbacks-p (buffer)
  (:documentation "Whether BUFFER keeps its lisp callbacks when a load finishes.
Ordinary pages drop them. Auxiliary buffers and panels keep them. A panel
registers its callbacks again in the same call, and clearing them first drops
a fetch that is already on the way.")
  (:method ((buffer buffer))
    nil)
  (:method ((buffer auxiliary-buffer))
    t))

(define-ffi-generic on-signal-load-finished (object url title)
  (:method ((buffer buffer) url title)
    (unless (or (retain-lisp-callbacks-p buffer)
                (string= (quri:uri-scheme url) "about"))
      (sera:synchronized ((lisp-url-callbacks buffer))
        (clrhash (lisp-url-callbacks buffer))))
    (if (equal (quri:uri-scheme url) "nyxt")
        (alex:if-let ((internal-page (find-url-internal-page url)))
          (progn
            (enable-page-mode buffer (page-mode internal-page))
            (html-write
             (handler-case
                 (apply (form internal-page)
                        (list* :%buffer% buffer
                               (query-params->arglist (quri:uri-query-params url))))
               (prompt-buffer-canceled ()
                 (values (error-help "Canceled" "Prompt was canceled." buffer)))
               (error (condition)
                 (values (error-help "Page error"
                                     (princ-to-string condition)
                                     buffer))))
             buffer))
          (warn "No internal page corresponds to URL ~a" url))
        (disable-page-mode buffer))
    (update-document-model :buffer buffer)
    (dolist (mode (enabled-modes buffer))
      (on-signal-load-finished mode url title))
    (run-thread "buffer-loaded-hook"
      (hooks:run-hook (buffer-loaded-hook buffer) buffer)))
  (:method ((mode mode) url title)
    url)
  (:documentation "Invoked when done loading URL in OBJECT.
Dispatches on buffers and modes."))

(define-ffi-generic on-signal-load-failed (object url)
  (:method ((buffer buffer) url)
    (dolist (mode (enabled-modes buffer))
      (on-signal-load-failed mode url)))
  (:method ((mode mode) url)
    url)
  (:documentation "Invoked when URL loading has failed in OBJECT.
Dispatches on buffers and modes."))

(define-ffi-generic on-signal-button-press (object button-key)
  (:method ((buffer buffer) button-key)
    (dolist (mode (enabled-modes buffer))
      (on-signal-button-press mode button-key)))
  (:method ((mode mode) button-key)
    (declare (ignorable button-key))
    nil)
  (:documentation "Invoked on BUTTON-KEY press.
Dispatches on buffers and modes."))

(define-ffi-generic on-signal-key-press (object key)
  (:method ((buffer buffer) key)
    (dolist (mode (enabled-modes buffer))
      (on-signal-key-press mode key)))
  (:method ((mode mode) key)
    (declare (ignorable key))
    nil)
  (:documentation "Invoked on KEY press.
Dispatches on buffers and modes."))
