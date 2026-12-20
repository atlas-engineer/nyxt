;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(nyxt:define-package :nyxt/renderer/cef
  (:documentation "CEF renderer."))
(in-package :nyxt/renderer/cef)

(define-class cef-renderer (renderer)
  ((name "CEF"))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:export-predicate-name-p t)
  (:metaclass user-class)
  (:documentation "Chromium Embedded Framework renderer class."))

(setf nyxt::*renderer* (make-instance 'cef-renderer))
(pushnew :nyxt-cef *features*)
(pushnew :nyxt-cef-status-host-as-path *features*)

(defmethod renderer-thread-p ((renderer cef-renderer) &optional (thread (bt:current-thread)))
  (and (cef:on-ui-thread-p)
       (eq thread (bt:current-thread))))

(defmethod install ((renderer cef-renderer))
  (flet ((set-superclasses (renderer-class-sym+superclasses)
           (closer-mop:ensure-finalized
            (closer-mop:ensure-class (first renderer-class-sym+superclasses)
                                     :direct-superclasses (rest renderer-class-sym+superclasses)
                                     :metaclass 'interface-class))))
    (mapc #'set-superclasses '((renderer-browser cef-browser)
                               (renderer-scheme cef-scheme)
                               (renderer-window cef-window)
                               (renderer-buffer cef-buffer)
                               (nyxt/mode/download:renderer-download cef-download)
                               (nyxt/mode/user-script:renderer-user-style cef-user-style)
                               (nyxt/mode/user-script:renderer-user-script cef-user-script)))))

(defmethod uninstall ((renderer cef-renderer))
  (flet ((remove-superclasses (renderer-class-sym)
           (closer-mop:ensure-finalized
            (closer-mop:ensure-class renderer-class-sym
                                     :direct-superclasses '()
                                     :metaclass 'interface-class))))
    (mapc #'remove-superclasses '(renderer-browser
                                  renderer-scheme
                                  renderer-window
                                  renderer-buffer
                                  nyxt/mode/user-script:renderer-user-style
                                  nyxt/mode/user-script:renderer-user-script))))

(defvar *default-scheme-privileges*
  "{standard:true,secure:true,corsEnabled:true,supportFetchAPI:true}"
  "Privilege string for a custom scheme with no `*scheme-privileges*' entry.
The scheme is standard, so CEF parses its URLs. It is also secure, CORS-enabled,
and fetch-enabled.")

(defvar *scheme-privileges*
  (sera:dict "nyxt-source" "{}")
  "CEF privilege string for a custom scheme name.
A name that is absent uses `*default-scheme-privileges*'.
`nyxt-source' has no privileges. A standard parser rewrites
`nyxt-source:https://example.com/' and the page URL is lost.
`lisp' keeps those default privileges and does not bypass
Content-Security-Policy. Scrolling is reported by the renderer input
listener, which is not a page network request.")

(define-class cef-scheme (cef:protocol)
  ()
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:metaclass user-class)
  (:documentation "CEF scheme class."))

(defmethod initialize-instance :after ((scheme cef-scheme) &key)
  (setf (slot-value scheme 'cef:scheme-name)
        (name scheme)))

(defmethod ffi-register-custom-scheme ((scheme cef-scheme))
  (cef:handle-callback
   scheme
   (lambda (url)
     (handler-case
         (if (callback scheme)
             (multiple-value-bind (body mime status headers reason)
                 (funcall (callback scheme) url)
               ;; An empty document has no element for `html-write' to fill.
               (if (and (stringp body) (string= body ""))
                   (values "<html><head></head><body></body></html>"
                           (or mime "text/html") status headers reason)
                   (values body mime status headers reason)))
             (values "" "text/plain" 404 nil "Not Found"))
       (condition (condition)
         (when (error-callback scheme)
           (funcall (error-callback scheme) condition))
         (error-help "Scheme error" (princ-to-string condition)))))))

(define-class cef-browser (cef:interface)
  ((adblocking-enabled-p
    t
    :documentation "When non-nil, load uBlock Origin's default lists and block matching requests.")
   (web-extensions-p
    t
    :type boolean
    :documentation "When non-nil, load unpacked Chromium web extensions before startup.
Each subdirectory of the web-extensions data directory, and each entry of
`web-extension-paths', is loaded when it contains a manifest.json.
Manifest V2 and Manifest V3 are both loaded. On CEF 150, Manifest V2 stays
enabled for these unpacked directories. Additions apply on the next start.")
   (web-extension-paths
    '()
    :type list
    :documentation "Extra directories of unpacked Chromium web extensions.
A directory that itself contains manifest.json is one extension. Otherwise
each child directory that contains manifest.json is an extension.")
   (web-extensions
    '()
    :type list
    :documentation "Chromium web extensions passed to CEF for this process.
Filled at startup from `web-extension-paths' and the web-extensions data directory."))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:metaclass user-class)
  (:documentation "CEF browser class."))

(-> install-window-icon () (values boolean &optional))
(defun install-window-icon ()
  "Give CEF Nyxt's icons so a running window is not drawn with Chromium's logo.
The base image is 16 pixels. Larger files use the ratio of their pixel size
to that base, which is the scale CEF stores on an icon."
  (let ((installed nil))
    (loop for (name scale) in '(("nyxt_16x16.png" 1.0)
                                ("nyxt_32x32.png" 2.0)
                                ("nyxt_128x128.png" 8.0)
                                ("nyxt_256x256.png" 16.0)
                                ("nyxt_512x512.png" 32.0))
          for png = (gethash name *static-data*)
          when (and png (plusp (length png)))
            do (cef:add-app-icon scale png)
               (setf installed t))
    installed))

(defun configure-appimage-cef (interface)
  "Point INTERFACE at the CEF runtime inside an AppImage.
APPDIR is set by the AppImage runtime. Development builds leave the
defaults, which resolve next to the cl-cef system."
  (let ((appdir (uiop:getenv "APPDIR")))
    (when (and appdir (plusp (length appdir)))
      (let* ((root (uiop:ensure-directory-pathname
                    (uiop:merge-pathnames*
                     #p"usr/lib/cef/"
                     (uiop:ensure-directory-pathname
                      (uiop:parse-native-namestring appdir)))))
             (helper (uiop:merge-pathnames* #p"cl-cef-helper" root))
             (library (uiop:merge-pathnames* #p"libcl-cef.so" root)))
        (when (and (uiop:file-exists-p helper)
                   (uiop:file-exists-p library))
          (setf (uiop:getenv "CL_CEF_LIBRARY") (uiop:native-namestring library))
          (setf (cef:subprocess-path interface) helper
                (cef:resources-dir-path interface) root
                (cef:locales-dir-path interface)
                (uiop:merge-pathnames* #p"locales/" root)))))))

(-> configure-flatpak-cef (cef:interface) null)
(defun configure-flatpak-cef (interface)
  "Point INTERFACE at the CEF runtime inside a Flatpak.
FLATPAK_ID is set by the Flatpak runtime. Development builds leave the
defaults, which resolve next to the cl-cef system."
  (let ((flatpak-id (uiop:getenv "FLATPAK_ID")))
    (when (and flatpak-id (plusp (length flatpak-id)))
      (let* ((root (uiop:ensure-directory-pathname #p"/app/lib/cef/"))
             (helper (uiop:merge-pathnames* #p"cl-cef-helper" root))
             (library (uiop:merge-pathnames* #p"libcl-cef.so" root)))
        (when (and (uiop:file-exists-p helper)
                   (uiop:file-exists-p library))
          (setf (uiop:getenv "CL_CEF_LIBRARY") (uiop:native-namestring library))
          (setf (cef:subprocess-path interface) helper
                (cef:resources-dir-path interface) root
                (cef:locales-dir-path interface)
                (uiop:merge-pathnames* #p"locales/" root))))))
  nil)

(-> macos-bundle-contents () (or null pathname))
(defun macos-bundle-contents ()
  "Contents directory when this executable is inside a macOS app bundle."
  #+(and darwin sbcl)
  (let* ((runtime (ignore-errors
                   (uiop:native-namestring sb-ext:*runtime-pathname*)))
         (marker "/Contents/MacOS/")
         (start (and runtime (search marker runtime))))
    (when start
      (uiop:ensure-directory-pathname
       (subseq runtime 0 (+ start (length "/Contents"))))))
  #-(and darwin sbcl)
  nil)

(-> configure-macos-cef (cef:interface) null)
(defun configure-macos-cef (interface)
  "Point INTERFACE at the CEF framework inside a macOS app bundle.
Development builds leave the defaults, which resolve next to the cl-cef system.
Helper bundles are named after the nyxt executable."
  (declare (ignorable interface))
  #+darwin
  (let ((contents (macos-bundle-contents)))
    (when contents
      (let* ((resources (uiop:merge-pathnames*
                         #p"Frameworks/Chromium Embedded Framework.framework/Resources/"
                         contents))
             (helper (uiop:merge-pathnames*
                      (uiop:parse-native-namestring
                       "Frameworks/nyxt Helper.app/Contents/MacOS/nyxt Helper")
                      contents))
             (library (uiop:merge-pathnames* #p"MacOS/libcl-cef.dylib" contents))
             (locales (uiop:merge-pathnames* #p"locales/" resources)))
        (when (uiop:file-exists-p library)
          (setf (uiop:getenv "CL_CEF_LIBRARY") (uiop:native-namestring library)))
        (when (uiop:file-exists-p helper)
          (setf (cef:subprocess-path interface) helper))
        (when (uiop:directory-exists-p resources)
          (setf (cef:resources-dir-path interface) resources))
        (when (uiop:directory-exists-p locales)
          (setf (cef:locales-dir-path interface) locales)))))
  nil)

(-> parse-srgb-color (string) (or null cl-colors-ng:rgb))
(defun parse-srgb-color (color)
  "Parse a CSS `color(srgb R G B ...)' string into an RGB color, or NIL."
  (let ((trimmed (str:trim color)))
    (when (and (str:starts-with-p "color(srgb " trimmed :ignore-case t)
               (str:ends-with-p ")" trimmed))
      (let* ((body (subseq trimmed (length "color(srgb ") (1- (length trimmed))))
             (tokens (sera:tokens (first (str:split "/" body)))))
        (when (= (length tokens) 3)
          (let ((channels (mapcar (lambda (token)
                                    (ignore-errors (uiop:safe-read-from-string token)))
                                  tokens)))
            (when (every #'realp channels)
              (cl-colors-ng:rgb (alex:clamp (float (first channels) 1.0) 0.0 1.0)
                                (alex:clamp (float (second channels) 1.0) 0.0 1.0)
                                (alex:clamp (float (third channels) 1.0) 0.0 1.0)))))))))

(-> css-color-argb (string) (unsigned-byte 32))
(defun css-color-argb (color)
  "Return COLOR as an opaque ARGB integer, or 0 when COLOR cannot be read."
  (let ((rgb (or (ignore-errors (cl-colors-ng:as-rgb color))
                 (parse-srgb-color color))))
    (if rgb
        (logior #xff000000
                (ash (round (* 255 (cl-colors-ng:rgb-red rgb))) 16)
                (ash (round (* 255 (cl-colors-ng:rgb-green rgb))) 8)
                (round (* 255 (cl-colors-ng:rgb-blue rgb))))
        0)))

(-> css-color-argb-alpha (string real) (unsigned-byte 32))
(defun css-color-argb-alpha (color alpha)
  "Return COLOR with ALPHA in [0, 1] as an ARGB integer, or 0 when unreadable."
  (let ((rgb (or (ignore-errors (cl-colors-ng:as-rgb color))
                 (parse-srgb-color color)))
        (a (round (* 255 (alex:clamp (float alpha 1.0) 0.0 1.0)))))
    (if (and rgb (plusp a))
        (logior (ash a 24)
                (ash (round (* 255 (cl-colors-ng:rgb-red rgb))) 16)
                (ash (round (* 255 (cl-colors-ng:rgb-green rgb))) 8)
                (round (* 255 (cl-colors-ng:rgb-blue rgb))))
        0)))

(-> canvas-color (t) (unsigned-byte 32))
(defun canvas-color (buffer)
  "Return the color shown before BUFFER's document paints.
A web buffer with `nyxt/mode/style:dark-mode' uses #222222, which is the color
that mode paints. Every other buffer uses the theme background."
  (if (and *browser* (theme *browser*))
      (css-color-argb
       (if (and (web-buffer-p buffer)
                (find "DARK-MODE" (default-modes buffer)
                      :key #'symbol-name :test #'string=))
           "#222222"
           (theme:background-color (theme *browser*))))
      0))

(-> cef-download-directory () (values pathname &optional))
(defun cef-download-directory ()
  "Return the directory downloaded files are written to.
This is the expanded `download-directory'."
  (let ((path (or (ignore-errors (files:expand (make-instance 'download-directory)))
                  (xdg-download-dir))))
    (when (files:nil-pathname-p path)
      (setf path (xdg-download-dir)))
    (ensure-directories-exist (uiop:ensure-directory-pathname path))))

(defun cleanup-isolated-view-caches (interface)
  "Remove leftover isolated `view-*' profile directories under INTERFACE's cache."
  (let ((cache-dir (uiop:ensure-directory-pathname
                    (or (and interface (cef:cache-path interface))
                        (uiop:xdg-cache-home "cl-cef/")))))
    (when (uiop:directory-exists-p cache-dir)
      (dolist (subdir (ignore-errors (uiop:subdirectories cache-dir)))
        (let ((leaf (first (last (pathname-directory subdir)))))
          (when (and (stringp leaf)
                     (> (length leaf) 5)
                     (str:starts-with-p "view-" leaf)
                     (every #'digit-char-p (subseq leaf 5)))
            (ignore-errors
              (uiop:delete-directory-tree subdir :validate t :if-does-not-exist :ignore))))))))

(defmethod ffi-initialize ((browser cef-browser) urls startup-timestamp)
  (declare (ignore urls startup-timestamp))
  (log:debug "Initializing CEF Interface")
  (let ((interface browser))
    (setf cef:*interface* interface)
    (cleanup-isolated-view-caches interface)
    (configure-appimage-cef interface)
    (configure-flatpak-cef interface)
    (configure-macos-cef interface)
    (let ((directory (cef-download-directory)))
      (log:debug "Saving downloads to ~s." directory)
      (setf (cef:download-directory interface) directory))
    ;; Scheme names and privilege bits are fixed at CEF startup. Handlers are
    ;; attached to the same objects once the UI thread is in its message loop.
    (setf (cef:protocols interface)
          (loop for name being the hash-key of nyxt::*schemes*
                collect (make-instance 'cef:protocol
                                       :scheme-name name
                                       :privileges (gethash name
                                                            *scheme-privileges*
                                                            *default-scheme-privileges*))))
    ;; CEF 150's Wayland backend crashes when Vulkan is the GL implementation.
    (when (and (uiop:getenv "WAYLAND_DISPLAY")
               (not (some (lambda (option)
                            (and (stringp option)
                                 (search "--ozone-platform" option)))
                          (cef:launch-options interface))))
      (setf (cef:launch-options interface)
            (append (cef:launch-options interface)
                    '("--ozone-platform=x11"))))
    ;; Without this, a Chrome-style window is listed as Chromium.
    (unless (some (lambda (option)
                    (and (stringp option) (search "--class=" option)))
                  (cef:launch-options interface))
      (setf (cef:launch-options interface)
            (append (cef:launch-options interface) '("--class=nyxt"))))
    (cef:set-window-class "nyxt")
    (install-window-icon)
    (configure-web-extensions browser interface)
    (setf (cef:launch-options interface)
          (add-csv-switch
           (add-csv-switch (cef:launch-options interface)
                           "enable-features"
                           "OverlayScrollbar,OverlayScrollbarFlashWhenMouseEnter")
           "disable-features"
           "AllowSwiftShaderFallback"))
    (when-let ((color (canvas-color browser)))
      (when (plusp color)
        (cef:set-default-background-color color)))
    (if nyxt::*run-from-repl-p*
        (cef:launch-in-background interface)
        (cef:launch interface))
    (flet ((finish-startup ()
             (when (adblocking-enabled-p browser)
               (cef:default-block (make-instance 'cef:adblocker)))
             (maphash (lambda (scheme-name callbacks)
                        (ffi-register-custom-scheme
                         (make-instance 'scheme
                                        :name scheme-name
                                        :callback (first callbacks)
                                        :error-callback (second callbacks))))
                      nyxt::*schemes*)
             (let ((session (cef:default-session interface)))
               (cef:add-listener session :download-item-updated
                                 (lambda (session item)
                                   (declare (ignore session))
                                   (download-item-updated item))))
             (call-next-method)))
      ;; cl-cef installs its own handler, which only stops CEF. Replace it so a
      ;; kill runs Nyxt's quit, including the socket and the exit hook.
      (install-exit-signals)
      (cond
        ((not nyxt::*run-from-repl-p*)
         (bt:make-thread
          (lambda ()
            (handler-case (finish-startup)
              (serious-condition (condition)
                (log:error "CEF startup failed: ~a" condition)
                (request-exit))))
          :name "nyxt cef startup")
         (cef:join)
         (cleanup-isolated-view-caches interface)
         ;; `finish-output' nil makes SBCL abort instead of waiting for other
         ;; threads. A worker blocked in a CEF call, or a Chromium pool thread,
         ;; would otherwise keep this process and its helpers alive after shutdown.
         (uiop:quit (nyxt:exit-code browser) nil))
        (t
         (finish-startup))))))

(defmethod ffi-kill-browser ((browser cef-browser))
  (declare (ignore browser))
  (cef:terminate))

(defmethod ffi-clear-cache ((browser cef-browser))
  (declare (ignore browser))
  (cef:clear-cache))

(defvar *exit-lock* (bt:make-lock "nyxt-cef-exit"))
(defvar *exit-requested* nil)

(defun request-exit ()
  "Quit Nyxt from a thread that is not handling the signal.
The UI thread has to return to the CEF message loop before browsers can close."
  (bt:with-lock-held (*exit-lock*)
    (when *exit-requested*
      (return-from request-exit nil))
    (setf *exit-requested* t))
  (bt:make-thread
   (lambda ()
     ;; `quit' closes the browsers and leaves `cef:join'. When the browser is
     ;; not ready, `quit' does nothing and the process would stay up.
     (ignore-errors (nyxt:quit))
     (when (and cef:*interface* (ignore-errors (cef:alive-p cef:*interface*)))
       (ignore-errors (cef:terminate))
       (uiop:quit 0 nil)))
   :name "nyxt shutdown"))

#+sbcl
(defun install-exit-signals ()
  "Exit through `quit' when the process is killed.
Chromium's subprocesses are not in Nyxt's process group, so an unhandled
SIGTERM takes the process down in the kernel and leaves them running."
  (flet ((shutdown (&rest ignored)
           (declare (ignore ignored))
           (request-exit)))
    (sb-sys:enable-interrupt sb-unix:sigint #'shutdown)
    (sb-sys:enable-interrupt sb-unix:sigterm #'shutdown)))

#-sbcl
(defun install-exit-signals ()
  nil)

(define-class cef-download ()
  ((remote-object))
  (:documentation "CEF download class."))

(defvar *download-lock* (bt:make-lock "nyxt-cef-download"))
(defvar *download-updates* '())
(defvar *download-worker-running-p* nil)

(defun download-status-keyword (state)
  (match state
    ("completed" :finished)
    ("progressing" :loading)
    ("cancelled" :canceled)
    ("interrupted" :failed)))

(defmethod update-status ((download cef-download))
  (setf (nyxt/mode/download:status download)
        (download-status-keyword (cef:state (remote-object download)))))

(defun apply-download-update (download-item url state received-bytes percent-complete save-path)
  (let ((download (find download-item (downloads *browser*) :key #'remote-object)))
    (unless download
      (setf download (make-instance 'nyxt/mode/download:download
                                    :remote-object download-item
                                    :url url))
      (push download (downloads *browser*))
      (setf (nyxt/mode/download::cancel-function download)
            (lambda ()
              (cef:cancel (remote-object download)))))
    (setf (url download) url
          (nyxt/mode/download:bytes-downloaded download) received-bytes
          (nyxt/mode/download:completion-percentage download) (float percent-complete 1.0)
          (nyxt/mode/download:destination-path download)
          (uiop:parse-native-namestring (or save-path ""))
          (nyxt/mode/download:status download) (download-status-keyword state))))

(defun drain-download-updates ()
  (loop
    (let ((entry (bt:with-lock-held (*download-lock*)
                   (if *download-updates*
                       (pop *download-updates*)
                       (progn
                         (setf *download-worker-running-p* nil)
                         nil)))))
      (unless entry
        (return))
      (with-protect ("Error updating CEF download: ~a" :condition)
        (apply #'apply-download-update entry)))))

(defun download-item-updated (download-item)
  (let ((entry (list download-item
                     (cef:url download-item)
                     (cef:state download-item)
                     (cef:received-bytes download-item)
                     (cef:percent-complete download-item)
                     (cef:save-path download-item)))
        (start-worker-p nil))
    (bt:with-lock-held (*download-lock*)
      (setf *download-updates* (nconc *download-updates* (list entry)))
      (unless *download-worker-running-p*
        (setf *download-worker-running-p* t
              start-worker-p t)))
    (when start-worker-p
      (run-thread "CEF download updater"
        (drain-download-updates)))))

(define-class cef-user-style ()
  ((style-id
    nil
    :documentation "Identifier returned by `cef:insert-css'.")
   (style-ids
    (tg:make-weak-hash-table :test 'eq :weakness :key)
    :export nil
    :initarg nil
    :documentation "Per-buffer map from `cef-buffer' to inserted CSS identifier."))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:documentation "CEF user style sheet."))

(define-class cef-user-script ()
  ((script-id
    nil
    :documentation "Identifier returned by `cef:add-user-script'.")
   (script-ids
    (tg:make-weak-hash-table :test 'eq :weakness :key)
    :export nil
    :initarg nil
    :documentation "Per-buffer map from `cef-buffer' to registered user-script identifier."))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:documentation "CEF user script. Scripts run in the page world."))

(define-class cef-buffer (cef:view)
  ((modifier-plist
    '(:shift "shift"
      :control "control"
      :alt "meta"
      :meta "super")
    :type list
    :documentation "A map between CEF's and Nyxt's terminology for modifier keys.
Note that by changing the default value, modifier keys can be remapped.")
   (set-height
    nil
    :documentation "The height the buffer has been requested to be set to.
It does not represent the current height as reported by the renderer, or
the default height.")
   (listeners-p
    nil
    :documentation "Whether input and load listeners have been registered.")
   (smooth-scrolling-p
    t
    :documentation "Remembered smooth-scrolling setting. CEF has no matching preference.")
   (media-enabled-p
    t
    :documentation "Remembered media setting. CEF has no matching preference.")
   (blocked-hosts
    nil
    :export nil
    :documentation "Normalized host names this buffer refuses to load.")
   (load-generation
    0
    :export nil
    :documentation "Navigation counter. A finish from an earlier load is ignored.")
   (pending-load-url
    nil
    :export nil
    :documentation "URL of the navigation that is allowed to finish this buffer.")
   (renderer-timeout-p
    nil
    :export nil
    :documentation "True after a synchronous renderer call waited out its timeout.
Later calls return immediately until the next navigation."))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:metaclass user-class)
  (:documentation "CEF buffer class."))

(defvar *defer-native-view-p* nil
  "When non-nil, initializing a `cef:view' does not create a native browser.
A prompt buffer shares the window's prompt view, so it must not build one.
A web buffer waits until `default-modes' is configured, so its canvas color
can follow a dark theme or `nyxt/mode/style:dark-mode'.")

(-> defer-native-view-p (cef-buffer list) boolean)
(defun defer-native-view-p (buffer initargs)
  "Whether BUFFER's browser is created after its modes are configured.
A prompt adopts the window's view. A web buffer's canvas color depends on
`default-modes', which configuration sets after initialization."
  (or (web-buffer-p buffer)
      (and (prompt-buffer-p buffer)
           (getf initargs :window)
           t)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (when (find-class 'cef:view nil)
    (let ((method (find-method #'initialize-instance
                               '(:after)
                               (list (find-class 'cef:view))
                               nil)))
      (when method
        (remove-method #'initialize-instance method)))))

(defmethod initialize-instance :after ((view cef:view) &key (url "about:blank"))
  "Create VIEW's browser unless one is already attached or creation is deferred."
  (unless (or *defer-native-view-p* (cef:web-contents view))
    (cef:ensure-view view :url (or url "about:blank")
                         :background-color (canvas-color view))))

(defmethod initialize-instance :around ((buffer cef-buffer) &rest initargs &key &allow-other-keys)
  ;; Every view is Alloy. A Chrome window hosts one Chrome BrowserView and
  ;; any number of Alloy ones. A second Chrome page opens as its own
  ;; Chromium window, and that view cannot be moved into this window.
  ;; Panels load about:blank. The shared profile stores a zoom for that URL,
  ;; and a panel on the shared context renders at that zoom.
  ;; A nosave buffer is isolated the same way, so its cookies stay off that
  ;; profile.
  ;; `cef:view' initialization runs before a subclass :after method, so a
  ;; prompt defers that browser and adopts the window's view afterwards.
  (let ((*defer-native-view-p* (defer-native-view-p buffer initargs)))
    (prog1 (apply #'call-next-method buffer
                  :alloy-p t
                  :isolated-context-p (or (auxiliary-buffer-p buffer)
                                          (typep buffer 'panel-buffer)
                                          (nosave-buffer-p buffer))
                  initargs)
      (when (and *defer-native-view-p* (prompt-buffer-p buffer))
        (adopt-prompt-view buffer)))))

(defmethod customize-instance :after ((buffer cef-buffer) &key &allow-other-keys)
  (ffi-buffer-initialize-foreign-object buffer))
;; The native view is already created at about:blank. Loading that URL again
;; before the view is in a window re-enters CEF and exits the message loop.

(defun safe-cef-uri (url-string)
  "Parse URL-STRING as a `quri:uri', returning an empty URI when malformed."
  (handler-case (quri:uri (or url-string ""))
    (quri:uri-error () (quri:uri ""))))

(defmethod initialize-window-open-handler ((buffer cef-buffer))
  ;; target=_blank and window.open become a Nyxt buffer. The popup itself is
  ;; cancelled on the UI thread; the buffer is created afterwards so view
  ;; creation is not nested inside OnBeforePopup.
  (cef:override-window-open-handler
   (cef:web-contents buffer)
   (lambda (object data)
     (declare (ignore object))
     (let ((url (safe-cef-uri (assoc-value data :url))))
       (unless (url-empty-p url)
         (run-thread "window-open"
           (make-buffer-focus :url url)))))))

(defun event-modifiers (event)
  (delete nil (list (when (assoc-value event :shift) :shift)
                    (when (assoc-value event :control) :control)
                    (when (assoc-value event :alt) :alt)
                    (when (assoc-value event :meta) :meta))))

(defun event-url (data)
  (safe-cef-uri (assoc-value data :url)))

(defun load-url-equal (left right)
  "Whether LEFT and RIGHT name the same load, ignoring a trailing slash."
  (let ((left (render-url left))
        (right (render-url right)))
    (or (string= left right)
        (string= (string-right-trim "/" left)
                 (string-right-trim "/" right)))))

(defun clear-buffer-document-model (buffer)
  "Drop BUFFER's cached document so the next page cannot reuse it."
  (when (slot-exists-p buffer 'nyxt::document-model)
    (setf (slot-value buffer 'nyxt::document-model) nil)))

(defun note-buffer-load (buffer url)
  "Record that BUFFER has started loading URL.
The generation rises here so a finish already in flight cannot mark this
navigation done, including a reload of the same URL."
  (incf (load-generation buffer))
  (setf (pending-load-url buffer) (render-url url)
        (nyxt::status buffer) :loading
        (renderer-timeout-p buffer) nil)
  (clear-buffer-document-model buffer))

(defun pending-load-p (buffer url generation)
  "Whether URL and GENERATION still belong to BUFFER's current navigation."
  (and (= generation (load-generation buffer))
       (or (null (pending-load-url buffer))
           (load-url-equal url (pending-load-url buffer)))))

(defmacro run-buffer-thread (name buffer &body body)
  "Run BODY when BUFFER's page view is still alive.
Load callbacks are queued on other threads. `ffi-buffer-delete' clears the
view before those threads run, and a call into the missing view has no method."
  `(run-thread ,name
     (when (and (cef:web-contents ,buffer)
                (not (nyxt::dead-buffer-p ,buffer)))
       ,@body)))

(defmacro with-web-contents ((contents buffer-form &key else) &body body)
  "Run BODY with BUFFER-FORM's web contents bound to CONTENTS.
Return ELSE when that buffer has no web view."
  (let ((buffer (gensym "BUFFER")))
    `(let ((,buffer ,buffer-form))
       (if-let ((,contents (cef:web-contents ,buffer)))
         (progn ,@body)
         ,else))))

(defun install-load-listeners (buffer)
  "Register BUFFER's navigation listeners.
A finish is applied only for the load that is still current. The buffer is
marked finished before the document model is read."
  (cef:add-listener buffer :did-start-loading
                    (lambda (buffer data)
                      (let ((url (event-url data)))
                        ;; `ffi-buffer-load' already opened this generation.
                        ;; A link click or reload starts here instead.
                        (unless (and (eq (nyxt::status buffer) :loading)
                                     (pending-load-url buffer)
                                     (load-url-equal url (pending-load-url buffer)))
                          (note-buffer-load buffer url))
                        (run-buffer-thread "load-started" buffer
                          (on-signal-load-started buffer url)))))
  (cef:add-listener buffer :did-redirect-navigation
                    (lambda (buffer data)
                      (let ((url (event-url data)))
                        (setf (pending-load-url buffer) (render-url url))
                        (run-buffer-thread "load-redirected" buffer
                          (setf (url buffer) url)
                          (on-signal-load-redirected buffer url)))))
  (cef:add-listener buffer :did-finish-load
                    (lambda (buffer data)
                      ;; A finish from the previous page must not complete
                      ;; the new load. The page is marked finished before
                      ;; the document model is read.
                      (let ((url (event-url data))
                            (generation (load-generation buffer)))
                        (run-buffer-thread "load-finished" buffer
                          (when (pending-load-p buffer url generation)
                            (setf (url buffer) url)
                            (setf (title buffer) (ffi-buffer-title buffer))
                            (setf (nyxt::status buffer) :finished)
                            (on-signal-load-finished buffer url (title buffer))))))))

(defun notify-page-listener (buffer package name)
  "Call PACKAGE's NAME on BUFFER when that function is loaded.
The scroll listener lives in the renderer. The minimap and the outline
register the functions that follow a page."
  (let ((symbol (and (find-package package)
                     (find-symbol (symbol-name name) package))))
    (when (and symbol (fboundp symbol))
      (funcall symbol buffer))))

(defmethod initialize-listeners ((buffer cef-buffer))
  (cef:add-listener buffer :focus
                    (lambda (buffer event)
                      (declare (ignore event))
                      (on-signal-focus buffer)))
  (cef:add-listener buffer :before-input-event
                    (lambda (buffer event)
                      (on-signal-key-press-event buffer event)))
  (cef:add-listener buffer :button-press
                    (lambda (buffer event)
                      (on-signal-button-press-event buffer event)))
  (cef:add-listener buffer :scroll
                    (lambda (buffer event)
                      (on-signal-scroll-event buffer event)))
  (cef:add-listener buffer :page-scroll
                    (lambda (buffer event)
                      (declare (ignore event))
                      (notify-page-listener buffer :nyxt/mode/minimap '#:note-page-scroll)
                      (notify-page-listener buffer :nyxt/mode/document '#:note-page-scroll)))
  (cef:add-listener buffer :page-settled
                    (lambda (buffer event)
                      (declare (ignore event))
                      (notify-page-listener buffer :nyxt/mode/minimap '#:note-page-settled)))
  (when (web-buffer-p buffer)
    (cef:add-listener buffer :hover
                      (lambda (buffer data)
                        (on-signal-hover buffer data)))
    (cef:add-listener buffer :open-url-from-tab
                      (lambda (buffer data)
                        (open-url-from-tab buffer data)))
    (install-load-listeners buffer)
    (cef:add-listener buffer :did-fail-load
                      (lambda (buffer data)
                        ;; ERR_ABORTED (-3) is a navigation that was replaced.
                        (unless (eql (assoc-value data :error-code) -3)
                          (setf (nyxt::status buffer) :failed)
                          (let ((url (event-url data)))
                            (run-buffer-thread "load-failed" buffer
                              (on-signal-load-failed buffer url))))))
    (cef:add-listener buffer :address-change
                      (lambda (buffer data)
                        (let ((url (event-url data)))
                          (run-buffer-thread "notify-uri" buffer
                            (setf (url buffer) url)
                            (on-signal-notify-uri buffer url)))))
    (cef:add-listener buffer :page-title-updated
                      (lambda (buffer data)
                        (let ((title (or (assoc-value data :title) "")))
                          (run-buffer-thread "notify-title" buffer
                            (on-signal-notify-title buffer title)))))
    (cef:add-listener buffer :fullscreen
                      (lambda (buffer data)
                        (run-thread "fullscreen"
                          (when-let ((window (window buffer)))
                            (if (assoc-value data :fullscreen)
                                (enter-page-fullscreen window)
                                (leave-page-fullscreen window))))))
    (unless (member (type-of buffer) '(status-buffer message-buffer prompt-buffer))
      (cef:add-listener buffer :context-menu
                        (lambda (buffer data)
                          (declare (ignore data))
                          (populate-context-menu buffer)))
      (cef:add-listener buffer :context-menu-command
                        (lambda (buffer data)
                          (run-context-menu-command buffer data))))))

(defmethod ffi-buffer-initialize-foreign-object ((buffer prompt-buffer))
  (unless (cef:web-contents buffer)
    (call-next-method))
  buffer)

(defmethod ffi-buffer-initialize-foreign-object ((buffer cef-buffer))
  (let ((url (if (and (slot-boundp buffer 'url)
                      (url buffer)
                      (not (url-empty-p (url buffer))))
                 (render-url (url buffer))
                 "about:blank")))
    (cef:ensure-view buffer :url url :background-color (canvas-color buffer))
    (when (or (auxiliary-buffer-p buffer)
              (panel-buffer-p buffer))
      (cef:set-background-color buffer 0)))
  (unless (listeners-p buffer)
    (initialize-listeners buffer)
    (initialize-window-open-handler buffer)
    (setf (listeners-p buffer) t))
  (when (and *browser* (web-buffer-p buffer))
    (setf (ffi-buffer-smooth-scrolling-enabled-p buffer) (smooth-scrolling buffer))
    (setf (ffi-buffer-cookie-policy buffer) (default-cookie-policy *browser*)))
  buffer)

(defmethod ffi-buffer-delete ((buffer cef-buffer))
  (when (cef:web-contents buffer)
    (if-let ((window (window buffer)))
      (cef:remove-view window buffer :kill-view-p t)
      (cef:kill buffer)))
  (setf (listeners-p buffer) nil))

(defmethod ffi-buffer-url ((buffer cef-buffer))
  (quri:uri (cef:get-url buffer)))

(defmethod ffi-buffer-title ((buffer cef-buffer))
  (cef:get-title buffer))

(defmethod ffi-buffer-load ((buffer cef-buffer) url)
  (when (web-buffer-p buffer)
    (note-buffer-load buffer url))
  (cef:load-url buffer (render-url url)))

(defmethod ffi-buffer-reload ((buffer cef-buffer))
  (cef:reload buffer)
  buffer)

(defmethod ffi-buffer-load-alternate-html ((buffer cef-buffer) html-content content-url url)
  (declare (ignore content-url url))
  (cef:load-html buffer html-content))

(defmethod ffi-buffer-zoom-ratio ((buffer cef-buffer))
  (with-web-contents (contents buffer :else (or (zoom-ratio buffer) 1.0))
    (cef:get-zoom-factor contents)))

(defmethod (setf ffi-buffer-zoom-ratio) (value (buffer cef-buffer))
  (cond
    ((not (and (realp value) (plusp value)))
     (echo-warning "Zoom ratio must be a positive number."))
    (t
     (with-web-contents (contents buffer)
       (cef:set-zoom-factor contents (float value 1.0))))))

(defmethod ffi-buffer-set-background-color ((view cef:view) color)
  (when (plusp (cef:id view))
    (if (and (stringp color)
             (string-equal (str:trim color) "transparent"))
        (cef:set-background-color view 0)
        (let ((argb (css-color-argb color)))
          (when (plusp argb)
            (cef:set-background-color view argb))))))

(defmethod ffi-buffer-set-background-color ((buffer prompt-buffer) color)
  (when-let ((view (and (window buffer)
                        (prompt-buffer-view (window buffer)))))
    (ffi-buffer-set-background-color view color)))

(defmethod ffi-buffer-set-insets ((view cef:view) &key (top 0) (left 0) (bottom 0) (right 0))
  (when (plusp (cef:id view))
    (cef:set-insets view :top top :left left :bottom bottom :right right)))

(defmethod ffi-buffer-set-insets ((buffer prompt-buffer) &key (top 0) (left 0) (bottom 0) (right 0))
  (when-let ((view (and (window buffer)
                        (prompt-buffer-view (window buffer)))))
    (ffi-buffer-set-insets view :top top :left left :bottom bottom :right right)))

(defmethod ffi-buffer-set-corner-radius ((view cef:view) radius)
  (when (plusp (cef:id view))
    (cef:set-corner-radius view radius)))

(defmethod ffi-buffer-set-corner-radius ((buffer prompt-buffer) radius)
  (when-let ((view (and (window buffer)
                        (prompt-buffer-view (window buffer)))))
    (ffi-buffer-set-corner-radius view radius)))

(defmethod ffi-buffer-set-background-blur ((view cef:view) radius)
  (when (plusp (cef:id view))
    (cef:set-background-blur view radius)))

(defmethod ffi-buffer-set-background-blur ((buffer prompt-buffer) radius)
  (when-let ((view (and (window buffer)
                        (prompt-buffer-view (window buffer)))))
    (ffi-buffer-set-background-blur view radius)))

(define-parenscript-async publish-safe-area-top (buffer top)
  "Expose TOP as the safe-area inset sticky page chrome sticks to.
The inset shifts the document down and is not a CSS environment variable."
  (when (ps:@ document document-element)
    (ps:chain document document-element style
              (set-property "--nyxt-safe-area-top"
                            (ps:lisp (format nil "~dpx" (or top 0)))))))

(defmethod ffi-buffer-set-safe-area-insets ((view cef:view) &key (top 0) (left 0) (bottom 0) (right 0))
  (when (plusp (cef:id view))
    (cef:set-safe-area-insets view :top top :left left :bottom bottom :right right)))

(defmethod ffi-buffer-set-safe-area-insets :after
    ((buffer cef-buffer) &key (top 0) (left 0) (bottom 0) (right 0))
  "Publish TOP for sticky page chrome."
  (declare (ignore left bottom right))
  (publish-safe-area-top buffer top))

(defmethod on-signal-load-finished :after ((buffer cef-buffer) url title)
  "Publish the page safe-area inset on BUFFER after navigation."
  (declare (ignore url title))
  (when-let ((window (window buffer)))
    (when (member buffer (nyxt::window-page-buffers window))
      (publish-safe-area-top buffer (window-safe-area-insets window buffer)))))

(defmethod ffi-buffer-set-safe-area-insets ((buffer prompt-buffer) &key (top 0) (left 0) (bottom 0) (right 0))
  (when-let ((view (and (window buffer)
                        (prompt-buffer-view (window buffer)))))
    (ffi-buffer-set-safe-area-insets view :top top :left left :bottom bottom :right right)))

(-> javascript-with-parenscript-register (string) string)
(defun javascript-with-parenscript-register (javascript)
  "Declare the register Parenscript assigns when a call returns one value.
A strict-mode evaluation throws if that assignment is the first use of the name."
  (uiop:strcat "var __PS_MV_REG;" javascript))

(defun cdp-decode (json)
  "Decode a CDP JSON result, or NIL when JSON is missing or invalid."
  (when (and (stringp json) (not (uiop:emptyp json)))
    (handler-case (j:decode json)
      (error () nil))))

(defun cdp-children (node)
  "Return NODE's CDP children as a list. CDP arrays may decode as vectors."
  (let ((children (and (hash-table-p node) (j:get "children" node))))
    (cond ((null children) nil)
          ((listp children) children)
          ((vectorp children) (coerce children 'list))
          (t nil))))

(defun cdp-html-node-id (document)
  "Return the CDP node id of DOCUMENT's HTML element.
`DOM.getDocument' with depth 1 includes that child. Depth 0 reports only
`childNodeCount' and leaves `children' empty."
  (loop for child in (cdp-children document)
        when (and (hash-table-p child)
                  (eql (j:get "nodeType" child) 1)
                  (string-equal (j:get "localName" child) "html"))
          return (j:get "nodeId" child)))

(defun renderer-call-timed-out-p (started)
  "Whether a failed renderer call waited long enough to be a timeout."
  (>= (/ (- (get-internal-real-time) started) internal-time-units-per-second)
      20))

(defun note-renderer-result (buffer started result)
  "Remember BUFFER when a synchronous renderer call waited out its timeout.
CEF gives up after 30 seconds. One such wait is enough: later calls on the
same page return immediately until the next navigation."
  (when (and (null result) (renderer-call-timed-out-p started))
    (setf (renderer-timeout-p buffer) t))
  result)

(defun buffer-devtools-call (buffer method &optional params)
  "Run DevTools METHOD on BUFFER and return the result JSON, or NIL.
A buffer whose page already timed out is left alone."
  (unless (renderer-timeout-p buffer)
    (with-web-contents (contents buffer)
      (let ((started (get-internal-real-time)))
        (note-renderer-result
         buffer started
         (cef:devtools-call contents method (or params "")))))))

(defun cdp-document-html (buffer)
  "Return BUFFER's document as HTML through CDP."
  (buffer-devtools-call buffer "DOM.enable" "{}")
  (when-let* ((document (cdp-decode (buffer-devtools-call buffer
                                                         "DOM.getDocument"
                                                         "{\"depth\":1}")))
              (root (or (j:get "root" document) document))
              (node-id (cdp-html-node-id root))
              (html-result (cdp-decode
                            (buffer-devtools-call buffer
                                                  "DOM.getOuterHTML"
                                                  (format nil "{\"nodeId\":~A}" node-id)))))
    (j:get "outerHTML" html-result)))

(defun page-shadow-root-p (dom)
  "Whether DOM contains a page shadow root.
The hint overlay is Nyxt's own shadow host. Its badges are not page content,
and reading the pierced tree for that host turns a large page into tens of
megabytes of CDP JSON."
  (loop for node across (clss:select "[nyxt-shadow-root]" dom)
        thereis (not (string= (or (plump:attribute node "id") "")
                              "nyxt-hints"))))

(defun live-page-shadow-root-p (buffer)
  "Whether BUFFER's page has a shadow root other than the hint overlay."
  (and (not (renderer-timeout-p buffer))
       (eq t (ps-eval :buffer buffer
          (defun nyxt-page-shadow-p (root)
            (ps:dolist (node (ps:chain root (query-selector-all "*")))
              (when (and (ps:@ node shadow-root)
                         (not (= (ps:@ node id) "nyxt-hints")))
                (return-from nyxt-page-shadow-p t))
              (when (and (ps:@ node shadow-root)
                         (nyxt-page-shadow-p (ps:@ node shadow-root)))
                (return-from nyxt-page-shadow-p t)))
            nil)
          (nyxt-page-shadow-p document)))))

(defmethod ffi-buffer-document-model ((buffer cef-buffer))
  "Read BUFFER's document through CDP and return a plump tree.
The HTML serialization is used for ordinary pages. A page with a shadow root
is read as a pierced CDP tree so those nodes stay in the model."
  (when (cef:web-contents buffer)
    (if (live-page-shadow-root-p buffer)
        (progn
          (nyxt:ensure-live-nyxt-identifiers buffer)
          (when-let ((json (buffer-devtools-call buffer
                                                 "DOM.getDocument"
                                                 "{\"depth\":-1,\"pierce\":true}")))
            (nyxt/dom:cdp-document-parse json)))
        (when-let ((html (cdp-document-html buffer)))
          (nyxt/dom:named-html-parse html)))))

(defmethod ffi-buffer-evaluate-javascript ((buffer cef-buffer) javascript
                                           &optional world-name)
  (declare (ignore world-name))
  (unless (renderer-timeout-p buffer)
    (with-web-contents (contents buffer
                        :else (warn "CEF buffer ~a has no web view; skipping JavaScript."
                                    buffer))
      (let ((started (get-internal-real-time)))
        (note-renderer-result
         buffer started
         (cef:execute-javascript-synchronous
          contents (javascript-with-parenscript-register javascript)))))))

(defmethod ffi-buffer-evaluate-javascript-async ((buffer cef-buffer) javascript
                                                 &optional world-name)
  (declare (ignore world-name))
  (with-web-contents (contents buffer
                      :else (warn "CEF buffer ~a has no web view; skipping JavaScript."
                                  buffer))
    (cef:execute-javascript
     contents (javascript-with-parenscript-register javascript))))

(defmethod ffi-buffer-capture-snapshot ((buffer cef-buffer)
                                        &key beyond-viewport-p
                                             (max-width 480)
                                             (max-height 4096)
                                             (quality 80))
  (with-web-contents (contents buffer)
    (cef:capture-screenshot contents
                            :beyond-viewport-p beyond-viewport-p
                            :max-width max-width
                            :max-height max-height
                            :quality quality)))

(defmethod ffi-buffer-post-bytes ((buffer cef-buffer) name octets &key (start 0) end)
  (with-web-contents (contents buffer)
    (cef:post-bytes contents name octets :start start :end end)))

(defmethod ffi-inspector-show ((buffer cef-buffer))
  (cef:open-dev-tools buffer))

(defmethod ffi-focused-p ((buffer cef-buffer))
  (cef:is-focused buffer))

(defmethod ffi-buffer-copy ((buffer cef-buffer) &optional (text nil text-provided-p))
  (if text-provided-p
      (setf (clipboard-text) text)
      (with-web-contents (contents buffer)
        (let ((selection (nyxt::buffer-selection-text buffer)))
          ;; Copy runs first so the page sees the event. CEF does not export a
          ;; clipboard of its own, so the text is published here afterwards.
          (cef:copy contents)
          (if (and (stringp selection) (not (uiop:emptyp selection)))
              (setf (clipboard-text) selection)
              (clipboard-text))))))

(defmethod ffi-buffer-paste ((buffer cef-buffer) &optional (text nil text-provided-p))
  (let ((text (if text-provided-p text (clipboard-text))))
    (with-web-contents (contents buffer)
      (if text
          (cef:insert-text contents text)
          (cef:paste contents)))
    text))

(defmethod ffi-buffer-cut ((buffer cef-buffer))
  (with-web-contents (contents buffer)
    (let ((selection (nyxt::buffer-selection-text buffer)))
      (cef:cut contents)
      (when (and (stringp selection) (not (uiop:emptyp selection)))
        (setf (clipboard-text) selection))
      selection)))

(defmethod ffi-buffer-select-all ((buffer cef-buffer))
  (with-web-contents (contents buffer)
    (cef:select-all contents)))

(defmethod ffi-buffer-undo ((buffer cef-buffer))
  (with-web-contents (contents buffer)
    (cef:undo contents)))

(defmethod ffi-buffer-redo ((buffer cef-buffer))
  (with-web-contents (contents buffer)
    (cef:redo contents)))

(defmethod ffi-buffer-navigate-backwards ((buffer cef-buffer))
  (with-web-contents (contents buffer)
    (cef:go-back contents)))

(defmethod ffi-buffer-navigate-forwards ((buffer cef-buffer))
  (with-web-contents (contents buffer)
    (cef:go-forward contents)))

(defun update-window-buffer-bounds (window delta)
  "Recalculate the bounds of WINDOW's buffer to match WINDOW."
  (declare (ignore delta))
  (when (nyxt::pane-buffers window)
    (ffi-window-set-panes window (nyxt::pane-buffers window) (nyxt::pane-weights window)))
  (unless (nyxt::pane-buffers window)
    (when (buffer window)
      (let ((window-bounds (cef:get-content-bounds window)))
        (cef:set-bounds (buffer window)
                        :x 0
                        :y 0
                        :width (assoc-value window-bounds :width)
                        :height (assoc-value window-bounds :height)))))
  (nyxt::apply-page-container window))

(defun cef-bounds-geometry (bounds)
  (when bounds
    (list (truncate (or (assoc-value bounds :x) 0))
          (truncate (or (assoc-value bounds :y) 0))
          (truncate (or (assoc-value bounds :width) 0))
          (truncate (or (assoc-value bounds :height) 0)))))

(defmethod ffi-buffer-geometry ((buffer cef-buffer))
  (cef-bounds-geometry (cef:get-bounds buffer)))

(defmethod ffi-buffer-geometry ((buffer prompt-buffer))
  (when-let ((view (and (window buffer) (prompt-buffer-view (window buffer)))))
    (cef-bounds-geometry (cef:get-bounds view))))

(defmethod ffi-height ((buffer cef-buffer))
  (assoc-value (cef:get-bounds buffer) :height))

(defmethod (setf ffi-height) ((height integer) (buffer cef-buffer))
  (setf (set-height buffer) height)
  (if (auxiliary-buffer-p buffer)
      ;; A preferred height of 0 is an empty size, which the box layout
      ;; ignores, so the bar stays on screen. `set-bar-height' hides it.
      (progn
        (cef:set-bar-height buffer height)
        (when (window buffer)
          (nyxt::apply-page-container (window buffer))))
      (let ((bounds (cef:get-bounds buffer)))
        (cef:set-bounds buffer
                        :x (assoc-value bounds :x)
                        :y (assoc-value bounds :y)
                        :width (assoc-value bounds :width)
                        :height height)
        (when (window buffer)
          (update-window-buffer-bounds (window buffer) 0)))))

(defmethod ffi-focus-buffer ((buffer cef-buffer))
  (cef:focus buffer)
  buffer)

(defmethod ffi-height ((buffer prompt-buffer))
  (if-let ((view (and (window buffer) (prompt-buffer-view (window buffer)))))
    (assoc-value (cef:get-bounds view) :height)
    0))

(defmethod (setf ffi-height) ((height integer) (prompt-buffer prompt-buffer))
  (with-slots (window) prompt-buffer
    (setf (set-height prompt-buffer) height)
    (when window
      (let ((view (if (plusp height)
                      (ensure-prompt-view-listeners window)
                      (prompt-buffer-view window))))
        (when view
          ;; The view is already in the window, hidden. Draw before raising
          ;; it so the previous prompt does not flash. Attaching below can
          ;; replace that document, so draw again once the view is in.
          (when (and (plusp height)
                     (find view (cef:views window)))
            (nyxt::prompt-render-skeleton prompt-buffer))
          (cef:set-bar-height view height)
          (when (and (plusp height)
                     (not (find view (cef:views window))))
            (cef:add-view-at window view 1)
            (nyxt::prompt-render-skeleton prompt-buffer)
            (nyxt::prompt-render-focus prompt-buffer))
          (nyxt::apply-page-container window))))))

(defmethod ffi-focus-buffer ((buffer prompt-buffer))
  (if-let ((view (and (window buffer) (prompt-buffer-view (window buffer)))))
    (cef:focus view)
    (call-next-method))
  buffer)

(defmethod ffi-focused-p ((buffer prompt-buffer))
  (when-let ((view (and (window buffer) (prompt-buffer-view (window buffer)))))
    (cef:is-focused view)))

(defmethod ffi-buffer-delete ((buffer prompt-buffer))
  (when (and (window buffer)
             (prompt-buffer-view (window buffer))
             (not (nyxt::active-prompt-buffers (window buffer))))
    (setf (ffi-height buffer) 0))
  (setf (listeners-p buffer) nil))

(defmethod ffi-width ((buffer cef-buffer))
  (assoc-value (cef:get-bounds buffer) :width))

(defmethod (setf ffi-width) (width (buffer cef-buffer))
  (let ((bounds (cef:get-bounds buffer)))
    (cef:set-bounds buffer
                    :x (assoc-value bounds :x)
                    :y (assoc-value bounds :y)
                    :width width
                    :height (assoc-value bounds :height))))

(defmethod ffi-buffer-sound-enabled-p ((buffer cef-buffer))
  (with-web-contents (contents buffer :else t)
    (not (cef:muted-p contents))))
(defmethod (setf ffi-buffer-sound-enabled-p) (value (buffer cef-buffer))
  (with-web-contents (contents buffer)
    (cef:set-audio-muted contents (not value)))
  value)

(defmethod ffi-buffer-download ((buffer cef-buffer) url)
  (with-web-contents (contents buffer)
    (cef:download-url contents url)))

(defmethod ffi-buffer-add-user-style ((buffer cef-buffer) (style cef-user-style))
  (with-web-contents (contents buffer)
    (when-let ((existing (gethash buffer (style-ids style))))
      (cef:remove-inserted-css contents existing))
    (when-let ((code (nyxt/mode/user-script:code style)))
      (let ((id (cef:insert-css contents code)))
        (setf (gethash buffer (style-ids style)) id
              (style-id style) id))))
  style)

(defmethod ffi-buffer-remove-user-style ((buffer cef-buffer) (style cef-user-style))
  (let ((id (or (gethash buffer (style-ids style))
                (style-id style))))
    (remhash buffer (style-ids style))
    (when (equal id (style-id style))
      (setf (style-id style) nil))
    (when id
      (with-web-contents (contents buffer)
        (cef:remove-inserted-css contents id)))))

(defun user-script-body (script)
  "Wrap SCRIPT so include and exclude patterns are honored in the page world.
CEF's isolated worlds are not available through this bridge."
  (let ((include (or (nyxt/mode/user-script:include script)
                     '("http://*/*" "https://*/*")))
        (exclude (nyxt/mode/user-script:exclude script))
        (code (nyxt/mode/user-script:code script)))
    (format nil "(function(){
var href = location.href;
var include = ~a;
var exclude = ~a;
function match(pattern) {
  var source = '^';
  for (var i = 0; i < pattern.length; i++) {
    var c = pattern.charAt(i);
    if (c === '*') source += '.*';
    else if ('\\\\.^$+?()[]{}|'.indexOf(c) >= 0) source += '\\\\' + c;
    else source += c;
  }
  return new RegExp(source + '$').test(href);
}
if (include.length && !include.some(match)) return;
if (exclude.some(match)) return;
~a
})();"
            (cl-json:encode-json-to-string include)
            (if exclude
                (cl-json:encode-json-to-string exclude)
                "[]")
            code)))

(defmethod ffi-buffer-add-user-script ((buffer cef-buffer) (script cef-user-script))
  (if-let ((code (nyxt/mode/user-script:code script)))
    (with-web-contents (contents buffer)
      (when-let ((existing (gethash buffer (script-ids script))))
        (cef:remove-user-script contents existing))
      (let ((id (cef:add-user-script contents
                                     (user-script-body script)
                                     :run-at (nyxt/mode/user-script:run-at script)
                                     :all-frames-p (nyxt/mode/user-script:all-frames-p script))))
        (setf (gethash buffer (script-ids script)) id
              (script-id script) id)))
    (echo-warning "User script ~a is empty." script))
  script)

(defmethod ffi-buffer-remove-user-script ((buffer cef-buffer) (script cef-user-script))
  (let ((id (or (gethash buffer (script-ids script))
                (script-id script))))
    (remhash buffer (script-ids script))
    (when (eql id (script-id script))
      (setf (script-id script) nil))
    (when id
      (with-web-contents (contents buffer)
        (cef:remove-user-script contents id)))))

(defmethod ffi-buffer-smooth-scrolling-enabled-p ((buffer cef-buffer))
  (smooth-scrolling-p buffer))
(defmethod (setf ffi-buffer-smooth-scrolling-enabled-p) (value (buffer cef-buffer))
  (setf (smooth-scrolling-p buffer) value))

(defmethod ffi-buffer-media-enabled-p ((buffer cef-buffer))
  (media-enabled-p buffer))
(defmethod (setf ffi-buffer-media-enabled-p) (value (buffer cef-buffer))
  (setf (media-enabled-p buffer) value))

(defmethod ffi-buffer-auto-load-image-enabled-p ((buffer cef-buffer))
  (with-web-contents (contents buffer :else t)
    (cef:images-enabled-p contents)))
(defmethod (setf ffi-buffer-auto-load-image-enabled-p) (value (buffer cef-buffer))
  (with-web-contents (contents buffer)
    (cef:set-images-enabled contents value))
  value)

(-> cef-dark-canvas-color (t) string)
(defun cef-dark-canvas-color (enabled-p)
  "Return the canvas color used while dark mode is ENABLED-P."
  (if enabled-p
      "#222222"
      (if (and *browser* (theme *browser*))
          (theme:background-color (theme *browser*))
          "#ffffff")))

(defmethod (setf ffi-buffer-dark-mode-enabled-p) (value (buffer cef-buffer))
  "Darken BUFFER at paint time.
The page is first offered its own dark theme. Chromium then darkens a page
that is still light, leaves photographs alone, and leaves an already dark
page alone. Clearing VALUE restores the page without a reload."
  (ffi-buffer-set-background-color buffer (cef-dark-canvas-color value))
  (progn
    (if value
        (progn
          ;; Ask for the page's own dark theme first, so paint-time darkening
          ;; sees an already dark page and leaves that theme alone.
          (buffer-devtools-call
           buffer
           "Emulation.setEmulatedMedia"
           "{\"features\":[{\"name\":\"prefers-color-scheme\",\"value\":\"dark\"}]}")
          (buffer-devtools-call
           buffer
           "Emulation.setAutoDarkModeOverride"
           "{\"enabled\":true}"))
        (progn
          (buffer-devtools-call
           buffer
           "Emulation.setAutoDarkModeOverride"
           "{\"enabled\":false}")
          (buffer-devtools-call
           buffer
           "Emulation.setEmulatedMedia"
           "{\"features\":[]}"))))
  value)

(defmethod ffi-buffer-blocked-hosts ((buffer cef-buffer))
  (blocked-hosts buffer))
(defmethod (setf ffi-buffer-blocked-hosts) (hosts (buffer cef-buffer))
  (setf (blocked-hosts buffer) hosts)
  (with-web-contents (contents buffer)
    (cef:set-blocked-hosts contents (format nil "~{~a~^~%~}" hosts)))
  hosts)

(defmethod ffi-buffer-cookie-policy ((buffer cef-buffer))
  (with-web-contents (contents buffer :else (default-cookie-policy *browser*))
    (cef:cookie-policy contents)))
(defmethod (setf ffi-buffer-cookie-policy) (value (buffer cef-buffer))
  (with-web-contents (contents buffer)
    (cef:set-cookie-policy contents value))
  value)

(define-class cef-window (cef:window)
  ((current-view)
   (pane-dividers
    '()
    :export nil
    :documentation "Divider views between the window's page panes.")
   (pane-drag
    nil
    :export nil
    :documentation "Divider index, start screen x, and starting weights while a divider is dragged.")
   (panel-views-p
    nil
    :documentation "Whether the status, message, and prompt views have been added.
They are added after the page view: the first child of the window has to be
the Chrome-style page.")
   (prompt-buffer-view
    nil
    :export nil
    :documentation "Alloy view every prompt buffer of this window draws into.
Created with the window. Showing a prompt resizes it instead of building a browser.")
   (prompt-view-listeners-p
    nil
    :type boolean
    :export nil
    :documentation "Whether input listeners are registered on `prompt-buffer-view'.")
   (prompt-view-warm-p
    nil
    :type boolean
    :export nil
    :documentation "Whether `prompt-buffer-view' has loaded its fonts."))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:metaclass user-class)
  (:documentation "CEF window class."))

(-> ensure-prompt-buffer-view (cef-window) cef:view)
(defun ensure-prompt-buffer-view (window)
  "Return WINDOW's prompt view, creating its browser the first time.
Creating that browser is the slow part of opening a prompt."
  (or (prompt-buffer-view window)
      (let ((view (make-instance 'cef:view
                                 :alloy-p t
                                 :isolated-context-p t
                                 :url "about:blank")))
        (cef:set-background-color view 0)
        (cef:set-bar-height view 0)
        (cef:set-insets view :top 8 :left 8 :bottom 0 :right 8)
        (cef:set-corner-radius view 6)
        (cef:set-background-blur view 20)
        (setf (prompt-buffer-view window) view))))

(-> ensure-prompt-view-listeners (cef-window) cef:view)
(defun ensure-prompt-view-listeners (window)
  "Return WINDOW's prompt view and route its input to the active prompt."
  (let ((view (ensure-prompt-buffer-view window)))
    (unless (prompt-view-listeners-p window)
      (cef:add-listener
       view :focus
       (lambda (view event)
         (declare (ignore view event))
         (when-let ((prompt (first (nyxt::active-prompt-buffers window))))
           (on-signal-focus prompt))))
      (cef:add-listener
       view :before-input-event
       (lambda (view event)
         (declare (ignore view))
         (when-let ((prompt (first (nyxt::active-prompt-buffers window))))
           (on-signal-key-press-event prompt event))))
      (cef:add-listener
       view :button-press
       (lambda (view event)
         (declare (ignore view))
         (when-let ((prompt (first (nyxt::active-prompt-buffers window))))
           (on-signal-button-press-event prompt event))))
      (cef:add-listener
       view :scroll
       (lambda (view event)
         (declare (ignore view))
         (when-let ((prompt (first (nyxt::active-prompt-buffers window))))
           (on-signal-scroll-event prompt event))))
      (setf (prompt-view-listeners-p window) t))
    view))

(defun release-private-prompt-browser (buffer)
  "Destroy a browser BUFFER created despite sharing the window prompt view."
  (when (and (plusp (cef:id buffer))
             (prompt-buffer-view (window buffer))
             (/= (cef:id buffer)
                 (cef:id (prompt-buffer-view (window buffer)))))
    (cef:kill buffer)
    (setf (slot-value buffer 'cef::native-id) 0)))

(-> adopt-prompt-view (prompt-buffer) prompt-buffer)
(defun adopt-prompt-view (buffer)
  "Point BUFFER at its window's prompt view.
BUFFER does not own that browser. Hiding BUFFER leaves the view in the window."
  (let ((*defer-native-view-p* nil))
    (ensure-prompt-view-listeners (window buffer)))
  (release-private-prompt-browser buffer)
  (setf (cef:web-contents buffer)
        (cef:web-contents (prompt-buffer-view (window buffer))))
  buffer)

(defun warm-prompt-view (window)
  "Load the prompt fonts in WINDOW's prompt view while it is hidden."
  (unless (or (prompt-view-warm-p window)
              (nyxt::active-prompt-buffers window))
    (when-let ((view (prompt-buffer-view window)))
      (when (and (find view (cef:views window))
                 (cef:web-contents view))
        (setf (prompt-view-warm-p window) t)
        (handler-bind ((error (lambda (condition)
                                (declare (ignore condition))
                                (return-from warm-prompt-view nil))))
          (let* ((contents (cef:web-contents view))
                 (font-css
                   (concatenate
                    'string
                    "@font-face{font-family:\"Public Sans\";font-style:normal;"
                    "font-weight:400;src:url(\"nyxt-resource:PublicSans-Regular.woff\")"
                    " format(\"woff\");}"
                    "@font-face{font-family:\"DejaVu Sans Mono\";"
                    "src:url(\"nyxt-resource:DejaVuSansMono.ttf\") format(\"truetype\");}"))
                 (html
                   (concatenate
                    'string
                    "<head><style>" font-css "</style></head>"
                    "<body style=\"font-family:'Public Sans',sans-serif\">"
                    "<span style=\"font-family:'DejaVu Sans Mono'\">0</span></body>")))
            (cef:insert-css contents font-css)
            (cef:execute-javascript
             contents
             (format nil "document.documentElement.innerHTML = ~a;"
                     (cl-json:encode-json-to-string html)))))))))

(defun place-panel-views (window)
  "Stack the prompt, status bar, and message bar under the page.
The prompt view stays at height 0 until a prompt is shown.
Each bar is a fixed height."
  (let ((message-buffer (message-buffer window))
        (status-buffer (status-buffer window))
        (prompt-view (ensure-prompt-view-listeners window)))
    (cef:set-bar-height status-buffer
                        (or (set-height status-buffer) (height status-buffer) 0))
    (cef:set-bar-height message-buffer
                        (or (set-height message-buffer) (height message-buffer) 0))
    (unless (nyxt::active-prompt-buffers window)
      (cef:set-bar-height prompt-view 0))
    (unless (find prompt-view (cef:views window))
      (cef:add-view-at window prompt-view 1))
    (cef:set-background-color status-buffer 0)
    (cef:add-view window status-buffer)
    (cef:set-insets status-buffer :top 12 :left 12 :bottom 5 :right 12)
    (cef:set-corner-radius status-buffer 6)
    (cef:set-background-blur status-buffer 20)
    (cef:set-background-color message-buffer 0)
    (cef:add-view window message-buffer)
    (cef:set-insets message-buffer :top 0 :left 12 :bottom 0 :right 12)
    (cef:set-corner-radius message-buffer 0)
    (cef:set-background-blur message-buffer 0)
    (warm-prompt-view window)))

(-> defer-window-delete (cef-window) *)
(defun defer-window-delete (window)
  "Delete WINDOW once the CEF UI thread has left its close callback.
`ffi-window-delete' calls back into CEF. Running it on that callback never
returns to the message loop."
  (run-thread "window-close"
    (sleep 0.05)
    (ffi-window-delete window)))

(defmethod initialize-instance :after ((window cef-window) &key)
  (let ((message-buffer (message-buffer window))
        (status-buffer (status-buffer window)))
    (setf (set-height message-buffer) (height message-buffer))
    (setf (set-height status-buffer) (height status-buffer))
    (ensure-prompt-view-listeners window)
    (cef:add-listener
     window :close-request
     (lambda (window data)
       (declare (ignore data))
       (defer-window-delete window)))))

(defmethod ffi-window-delete ((window cef-window))
  (dolist (view (cef:views window))
    (when (auxiliary-buffer-p view)
      (ignore-errors (cef:kill view))))
  (dolist (prompt (nyxt::active-prompt-buffers window))
    (when prompt
      (setf (cef:web-contents prompt) nil)))
  (setf (nyxt::active-prompt-buffers window) '())
  (when-let ((view (prompt-buffer-view window)))
    (ignore-errors (cef:kill view)))
  (dolist (view (list (status-buffer window) (message-buffer window)))
    (when (and view (ignore-errors (cef:web-contents view)))
      (ignore-errors (cef:kill view))))
  (when-let ((page (or (current-view window) (buffer window))))
    (when (and (not (auxiliary-buffer-p page))
               (ignore-errors (cef:web-contents page))
               (find page (cef:views window)))
      (ignore-errors (cef:remove-view window page :kill-view-p nil))))
  (dolist (page (nyxt::pane-buffers window))
    (when (and page
               (not (eq page (current-view window)))
               (ignore-errors (cef:web-contents page))
               (find page (cef:views window)))
      (ignore-errors (cef:remove-view window page :kill-view-p nil))))
  (dolist (divider (pane-dividers window))
    (ignore-errors (cef:remove-view window divider)))
  (setf (current-view window) nil
        (pane-dividers window) '())
  (cef:kill window))

(defmethod ffi-window-to-foreground ((window cef-window))
  (cef:focus window)
  (call-next-method))

(defmethod ffi-window-title ((window cef-window))
  (cef:get-title window))
(defmethod (setf ffi-window-title) (title (window cef-window))
  (cef:set-title window title))

(defmethod ffi-add-panel-buffer ((window cef-window) (buffer cef-buffer) side width)
  (cef:set-side-width buffer width :side side)
  (cef:add-content-view window buffer :side side)
  buffer)

(defmethod ffi-remove-panel-buffer ((window cef-window) (buffer cef-buffer))
  (cef:set-side-width buffer 0
                      :side (if (and (panel-buffer-p buffer)
                                     (eq (side buffer) :right))
                                :right
                                :left))
  buffer)

(defmethod ffi-window-split-supported-p ((window cef-window))
  (declare (ignore window))
  t)

(defun pane-divider-html ()
  "Return the divider document that reports a drag."
  "<!doctype html><style>html,body{margin:0;height:100%;background:#8d8d8d;cursor:col-resize}</style>
<script>
let drag=false;
function send(phase,x){
  if(!window.cefQuery)return;
  cefQuery({request:JSON.stringify({kind:'pane-drag',phase:phase,x:x}),persistent:false,onSuccess:function(){},onFailure:function(){}});
}
document.addEventListener('pointerdown',function(e){drag=true;document.body.setPointerCapture(e.pointerId);send('start',e.screenX);});
document.addEventListener('pointermove',function(e){if(drag)send('move',e.screenX);});
document.addEventListener('pointerup',function(e){if(drag){drag=false;send('end',e.screenX);}});
</script>")

(defun ensure-pane-dividers (window count)
  "Return COUNT divider views for WINDOW, creating any that are missing."
  (loop while (< (length (pane-dividers window)) count)
        for view = (make-instance 'cef:view :alloy-p t :isolated-context-p t :url "about:blank")
        do (cef:load-html view (pane-divider-html))
           (cef:add-listener view :pane-drag
                             (lambda (divider data)
                               (drag-pane-divider window divider data)))
           (setf (pane-dividers window) (append (pane-dividers window) (list view))))
  (loop while (> (length (pane-dividers window)) count)
        for extra = (first (last (pane-dividers window)))
        do (ignore-errors (cef:remove-view window extra))
           (setf (pane-dividers window) (butlast (pane-dividers window))))
  (pane-dividers window))

(defun drag-pane-divider (window divider data)
  "Resize the panes beside DIVIDER."
  (let* ((phase (cdr (assoc :phase data)))
         (x (cdr (assoc :x data)))
         (index (position divider (pane-dividers window))))
    (when (and index (nyxt::pane-weights window) (stringp phase) (integerp x))
      (cond
        ((string= phase "start")
         (setf (pane-drag window) (list index x (copy-list (nyxt::pane-weights window)))))
        ((and (pane-drag window) (member phase '("move" "end") :test #'string=))
         (destructuring-bind (drag-index start weights) (pane-drag window)
           (declare (ignore drag-index))
           (let* ((span (or (cdr (assoc :width (cef:get-content-bounds window))) 1))
                  (delta (round (* (- x start) 1000) (max 1 span)))
                  (next (copy-list weights)))
             (when (and (>= (+ (nth index next) delta) 150)
                        (>= (- (nth (1+ index) next) delta) 150))
               (incf (nth index next) delta)
               (decf (nth (1+ index) next) delta)
               (setf (nyxt::pane-weights window) next)
               (ffi-window-set-panes window (nyxt::pane-buffers window) next))
             (when (string= phase "end")
               (setf (pane-drag window) nil)))))))))

(defmethod ffi-window-set-panes ((window cef-window) buffers weights)
  (let* ((dividers (ensure-pane-dividers window (max 0 (1- (length buffers)))))
         (parts '()))
    (loop for buffer in buffers
          for weight in weights
          for index from 0
          do (push (format nil "~a:~a" (cef:id buffer) weight) parts)
             (when (< index (length dividers))
               (push (format nil "d~a" (cef:id (nth index dividers))) parts)))
    (dolist (view (copy-list (cef:views window)))
      (when (and (typep view 'web-buffer)
                 (not (panel-buffer-p view))
                 (include-in-buffer-list-p view)
                 (not (member view buffers)))
        (ignore-errors (cef:remove-view window view :kill-view-p nil))))
    (dolist (buffer buffers)
      (unless (find buffer (cef:views window))
        (cef:add-content-view window buffer :side :page)))
    (cef:set-page-layout window (format nil "~{~a~^,~}" (nreverse parts)))
    (setf (current-view window) (or (find (buffer window) buffers) (first buffers)))
    buffers))

(defmethod ffi-window-clear-split ((window cef-window))
  (cef:set-page-layout window "")
  (dolist (divider (pane-dividers window))
    (ignore-errors (cef:remove-view window divider)))
  (setf (pane-dividers window) '()
        (pane-drag window) nil)
  (dolist (page (nyxt::pane-buffers window))
    (when (and page (not (eq page (buffer window))) (find page (cef:views window)))
      (ignore-errors (cef:remove-view window page :kill-view-p nil))))
  window)

(defmethod ffi-window-unshow-buffer ((window window) (buffer cef-buffer))
  "Replace BUFFER's pane and keep the other panes."
  (unless (typep window 'cef-window)
    (return-from ffi-window-unshow-buffer (call-next-method)))
  (cond
    ((member buffer (nyxt::pane-buffers window))
     (let* ((replacement (background-buffer))
            (panes (substitute replacement buffer (nyxt::pane-buffers window))))
       (setf (nyxt::pane-buffers window) panes)
       (ffi-window-set-panes window panes (nyxt::pane-weights window))
       (nyxt::apply-page-container window)))
    ((eq buffer (buffer window))
     (ffi-window-set-buffer window (background-buffer) :focus nil)))
  buffer)

(defmethod ffi-window-set-buffer ((window cef-window)
                                  (buffer cef-buffer)
                                  &key (focus t))
  (cond
    ((member buffer (nyxt::pane-buffers window))
     nil)
    ((nyxt::pane-buffers window)
     (let* ((focused (buffer window))
            (index (or (position focused (nyxt::pane-buffers window)) 0))
            (panes (copy-list (nyxt::pane-buffers window))))
       (setf (nth index panes) buffer
             (nyxt::pane-buffers window) panes)
       (ffi-window-set-panes window panes (nyxt::pane-weights window))))
    (t
     (when (and (current-view window)
                (not (eq (current-view window) buffer)))
       (cef:remove-view window (current-view window) :kill-view-p nil))
     (unless (and (eq (current-view window) buffer)
                  (find buffer (cef:views window)))
       (cef:add-content-view window buffer :side :page))
     (setf (current-view window) buffer)))
  (unless (panel-views-p window)
    (place-panel-views window)
    (setf (panel-views-p window) t)
    (nyxt::print-status (status-buffer window))
    (ffi-print-message (message-buffer window) "Ready."))
  (when focus (ffi-focus-buffer buffer))
  (nyxt::apply-page-container window)
  buffer)

(defmethod ffi-window-set-viewport-frame ((window cef-window)
                                          &key (enabled-p t)
                                               (top 12)
                                               (left 12)
                                               (bottom 0)
                                               (right 12)
                                               (corner-radius 6)
                                               (blur-radius 26)
                                               (tint-color "#FFFFFF")
                                               (tint-alpha 0.82)
                                               (border-color "#000000")
                                               (border-alpha 0.0))
  (when (plusp (cef:id window))
    (cef:set-viewport-frame window
                            :enabled-p enabled-p
                            :top top
                            :left left
                            :bottom bottom
                            :right right
                            :corner-radius corner-radius
                            :blur-radius blur-radius
                            :tint-color (if (stringp tint-color)
                                            (css-color-argb-alpha tint-color (or tint-alpha 0.0))
                                            (or tint-color 0))
                            :border-color (if (stringp border-color)
                                              (css-color-argb-alpha border-color (or border-alpha 0.0))
                                              (or border-color 0)))))

(defmethod ffi-height ((window cef-window))
  (assoc-value (cef:get-content-bounds window) :height))

(defmethod ffi-width ((window cef-window))
  (assoc-value (cef:get-content-bounds window) :width))

(defmethod ffi-window-fullscreen ((window cef-window) &key &allow-other-keys)
  (cef:fullscreen window))

(defmethod ffi-window-unfullscreen ((window cef-window) &key &allow-other-keys)
  (cef:unfullscreen window)
  (when-let ((buffer (and (page-fullscreen-p window) (buffer window))))
    (ps-eval :async t :buffer buffer
      (when (ps:@ document fullscreen-element)
        (ps:chain document (exit-fullscreen))))))

(defmethod ffi-window-maximize ((window cef-window) &key &allow-other-keys)
  (cef:maximize window))

(defmethod ffi-window-unmaximize ((window cef-window) &key &allow-other-keys)
  (cef:unmaximize window))

(defmethod ffi-window-active ((browser cef-browser))
  (or (find-if #'cef:is-focused (window-list))
      (call-next-method)))

(defmethod input-modifier-translator ((buffer cef-buffer) input-event-modifier-state)
  "Return a list of modifier keys understood by `keymaps:make-key'."
  (when-let ((state input-event-modifier-state))
    (mapcar (lambda (modifier) (getf (modifier-plist buffer) modifier)) state)))

(defun translate-code-string (code-string)
  "Return string representation of a keyval.
Return nil when key must be discarded, e.g. for modifiers."
  (match code-string
    ((or "ControlLeft" "ControlRight"
         "ShiftLeft" "ShiftRight"
         "MetaLeft" "MetaRight"
         "AltLeft" "AltRight")
     nil)
    ("Minus" "hyphen")
    ("Equal" "=")
    ("Space" "space")
    ("Enter" "return")
    ("Escape" "escape")
    ("Tab" "tab")
    ("Comma" ",")
    ("Period" ".")
    ("Slash" "/")
    ("Semicolon" ";")
    ("Quote" "'")
    ("BracketLeft" "[")
    ("BracketRight" "]")
    ("Backslash" "\\")
    ("Backquote" "`")
    ("Backspace" "backspace")
    ("ArrowUp" "up")
    ("ArrowDown" "down")
    ("ArrowRight" "right")
    ("ArrowLeft" "left")
    ("PageUp" "pageup")
    ("PageDown" "pagedown")
    ("Home" "home")
    ("End" "end")
    ("Insert" "insert")
    ("F1" "f1")
    ("F2" "f2")
    ("F3" "f3")
    ("F4" "f4")
    ("F5" "f5")
    ("F6" "f6")
    ("F7" "f7")
    ("F8" "f8")
    ("F9" "f9")
    ("F10" "f10")
    ("F11" "f11")
    ("F12" "f12")
    ((simple-string #\K #\e #\y key-value) (string-downcase (string key-value)))
    ((simple-string #\D #\i #\g #\i #\t digit-value) (string digit-value))
    (_ code-string)))

(defmethod on-signal-key-press-event ((sender cef-buffer) event)
  (when (string= "keyDown" (assoc-value event :type))
    (let ((modifiers (event-modifiers event))
          (key-string (translate-code-string
                       (cef:windows-key-code-to-code
                        (assoc-value event :windows-key-code)))))
      (flet ((key ()
               (keymaps:make-key :value key-string
                                 :modifiers (input-modifier-translator sender modifiers)
                                 :status :pressed)))
        (when key-string
          (or (dispatch-key-press sender event (key))
              (progn
                (when (and (null modifiers)
                           (string= key-string "escape")
                           (window sender)
                           (page-fullscreen-p (window sender)))
                  (run-buffer-thread "exit-fullscreen" sender
                    (ps-eval :async t :buffer sender
                      (when (ps:@ document fullscreen-element)
                        (ps:chain document (exit-fullscreen))))))
                nil)))))))

(defmethod on-signal-button-press-event ((sender cef-buffer) event)
  (let ((key-string (format nil "button~a" (assoc-value event :button)))
        (modifiers (input-modifier-translator sender (event-modifiers event))))
    (flet ((key ()
             (keymaps:make-key :value key-string
                               :modifiers modifiers
                               :status :pressed)))
      (when key-string
        (dispatch-pointer-press sender event (key))))))

(defmethod on-signal-scroll-event ((sender cef-buffer) event)
  (let ((key-string (format nil "button~a" (assoc-value event :button)))
        (modifiers (input-modifier-translator sender (event-modifiers event))))
    (when key-string
      (alex:appendf (key-stack sender)
                    (list (keymaps:make-key :value key-string
                                            :modifiers modifiers
                                            :status :pressed)))
      (dispatch-input-event event sender))))

(defun open-url-from-tab (buffer data)
  "Open a middle-clicked link in a new buffer.
Return T so CEF does not navigate BUFFER. A background tab stays in the
background. A foreground tab, such as Shift and middle click, is focused.
The buffer is created off the UI thread. Creating a view from this callback
re-enters CEF."
  (let ((url-string (or (assoc-value data :url) ""))
        (disposition (assoc-value data :disposition)))
    (when (and (network-buffer-p buffer)
               (not (uiop:emptyp url-string))
               (member disposition '("background-tab" "foreground-tab") :test #'string=))
      (let ((url (safe-cef-uri url-string))
            (handler (nyxt::request-resource-handler
                      buffer
                      :modifiers (when (string= disposition "foreground-tab")
                                   (input-modifier-translator buffer '(:shift))))))
        (when (and handler (not (url-empty-p url)))
          (run-thread "open-url-from-tab"
            (funcall handler :url url :buffer buffer))
          t)))))

(defun on-signal-hover (buffer data)
  (let ((url (or (assoc-value data :url) "")))
    (run-thread "hover"
      (if (uiop:emptyp url)
          (progn
            (when-let ((window (window buffer)))
              (nyxt::print-message "" window))
            (setf (url-at-point buffer) (quri:uri "")))
          (progn
            (when-let ((window (window buffer)))
              (print-url-message url window))
            (setf (url-at-point buffer) (safe-cef-uri url)))))))

(defvar *context-menu-commands-by-id* (make-hash-table)
  "Command id assigned while a context menu is open, to the command it runs.")

(defvar +menu-id-user-first+ 26500
  "CEF MENU_ID_USER_FIRST. Lower ids belong to Chromium.")

(defun populate-context-menu (buffer)
  "Append Nyxt commands to the context menu open on the UI thread."
  (clrhash *context-menu-commands-by-id*)
  (let ((next-id +menu-id-user-first+)
        (accessible-commands
          (mapcar #'name
                  (nyxt::list-commands
                   :global-p t
                   :mode-symbols (mapcar #'sera:class-name-of
                                         (sera:filter #'enabled-p (modes buffer)))))))
    (flet ((add (label command)
             (cef:menu-add-item next-id label)
             (setf (gethash next-id *context-menu-commands-by-id*) command)
             (incf next-id)))
      (maphash (lambda (label function)
                 (cond
                   ((or (and (command-p function)
                             (member (name function) accessible-commands))
                        (functionp function))
                    (add label function))
                   ((listp function)
                    (cef:menu-add-separator)
                    (loop for (command command-label) in function
                          do (add (format nil "~a: ~a" label command-label) command)))))
               nyxt::*context-menu-commands*))))

(defun run-context-menu-command (buffer data)
  (let* ((raw (assoc-value data :command-id))
         (command-id (if (realp raw) (round raw) raw))
         (command (gethash command-id *context-menu-commands-by-id*)))
    (when command
      (if (command-p command)
          (nyxt:dispatch-command command buffer)
          (run-thread "context-menu-command" (funcall command))))))
