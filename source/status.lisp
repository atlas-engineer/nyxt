;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt)

(define-class status-buffer (modable-auxiliary-buffer input-buffer)
  ((window
    nil
    :type (maybe window)
    :documentation "The `window' to which the status buffer is attached.")
   (height
    57
    :type integer
    :writer nil
    :reader height
    :export t
    :documentation "The height of the status buffer in pixels.")
   (glyph-mode-presentation-p
    nil
    :documentation "Display the modes as a list of glyphs.")
   (show-tabs-p
    t
    :documentation "Whether the status buffer lists open buffers as tabs.")
   (glyph-left (gethash "left.svg" *static-data*))
   (glyph-right (gethash "right.svg" *static-data*))
   (glyph-reload (gethash "reload.svg" *static-data*))
   (glyph-lambda (gethash "lambda.svg" *static-data*))
   (glyph-plus (gethash "plus.svg" *static-data*))
   (glyph-nosave (gethash "nosave.svg" *static-data*))
   (style
    (theme:themed-css (theme *browser*)
      '(:font-face :font-family "public sans" :font-style "normal" :font-weight
        "400" :src "url('nyxt-resource:PublicSans-Regular.woff')"
        "format('woff')")
      '(:font-face :font-family "public sans" :font-style "italic" :font-weight
        "400" :src "url('nyxt-resource:PublicSans-Italic.woff')"
        "format('woff')")
      '(:font-face :font-family "public sans" :font-style "normal" :font-weight
        "100" :src "url('nyxt-resource:PublicSans-Thin.woff')"
        "format('woff')")
      '(:font-face :font-family "public sans" :font-style "italic" :font-weight
        "100" :src "url('nyxt-resource:PublicSans-ThinItalic.woff')"
        "format('woff')")
      '(:font-face :font-family "public sans" :font-style "normal" :font-weight
        "200" :src "url('nyxt-resource:PublicSans-ExtraLight.woff')"
        "format('woff')")
      '(:font-face :font-family "public sans" :font-style "italic" :font-weight
        "200" :src "url('nyxt-resource:PublicSans-ExtraLightItalic.woff')"
        "format('woff')")
      '(:font-face :font-family "public sans" :font-style "normal" :font-weight
        "300" :src "url('nyxt-resource:PublicSans-Light.woff')"
        "format('woff')")
      '(:font-face :font-family "public sans" :font-style "italic" :font-weight
        "300" :src "url('nyxt-resource:PublicSans-LightItalic.woff')"
        "format('woff')")
      '(:font-face :font-family "public sans" :font-style "normal" :font-weight
        "500" :src "url('nyxt-resource:PublicSans-Medium.woff')"
        "format('woff')")
      '(:font-face :font-family "public sans" :font-style "italic" :font-weight
        "500" :src "url('nyxt-resource:PublicSans-MediumItalic.woff')"
        "format('woff')")
      '(:font-face :font-family "public sans" :font-style "normal" :font-weight
        "600" :src "url('nyxt-resource:PublicSans-SemiBold.woff')"
        "format('woff')")
      '(:font-face :font-family "public sans" :font-style "italic" :font-weight
        "600" :src "url('nyxt-resource:PublicSans-SemiBoldItalic.woff')"
        "format('woff')")
      '(:font-face :font-family "public sans" :font-style "normal" :font-weight
        "700" :src "url('nyxt-resource:PublicSans-Bold.woff')"
        "format('woff')")
      '(:font-face :font-family "public sans" :font-style "italic" :font-weight
        "700" :src "url('nyxt-resource:PublicSans-BoldItalic.woff')"
        "format('woff')")
      '(:font-face :font-family "public sans" :font-style "normal" :font-weight
        "800" :src "url('nyxt-resource:PublicSans-ExtraBold.woff')"
        "format('woff')")
      '(:font-face :font-family "public sans" :font-style "italic" :font-weight
        "800" :src "url('nyxt-resource:PublicSans-ExtraBoldItalic.woff')"
        "format('woff')")
      '(:font-face :font-family "public sans" :font-style "normal" :font-weight
        "900" :src "url('nyxt-resource:PublicSans-Black.woff')"
        "format('woff')")
      '(:font-face :font-family "public sans" :font-style "italic" :font-weight
        "900" :src "url('nyxt-resource:PublicSans-BlackItalic.woff')"
        "format('woff')")
      '(:font-face :font-family "dejavu sans mono" :src
        "url('nyxt-resource:DejaVuSansMono.ttf')" "format('truetype')")
      `(html
        :height "100%"
        :overflow "hidden"
        :background-color "transparent")
      `(body
        :display "flex"
        :align-items "center"
        :height "100%"
        :margin 0
        :overflow "hidden"
        :box-sizing "border-box"
        :background-color ,theme:surface-color
        :color ,theme:on-background-color
        :font-family ,theme:font-family
        :font-size "13px"
        :line-height "16px"
        :white-space "nowrap"
        :user-select "none"
        :padding 0)
      '(*
        :box-sizing "border-box")
      '("#container"
        :display "flex"
        :align-items "center"
        :flex "auto"
        :min-width "0"
        :height "28px"
        :gap "12px"
        :padding "0 8px 0 10px"
        :overflow "hidden")
      '("#controls"
        :display "flex"
        :align-items "center"
        :gap "5px"
        :flex "none")
      `("#controls button, #new-buffer"
        :display "inline-flex"
        :align-items "center"
        :justify-content "center"
        :width "28px"
        :height "28px"
        :margin 0
        :padding 0
        :overflow "hidden"
        :border-radius "7px"
        :color ,theme:on-secondary-color
        :cursor "pointer")
      '("#controls svg, #new-buffer svg"
        :display "block"
        :flex "none"
        :height "24px"
        :width "auto"
        :transform "translateY(2px)")
      `("#url"
        :display "flex"
        :align-items "center"
        :gap "5px"
        :flex "1 1 144px"
        :min-width "122px"
        :height "28px"
        :margin 0
        :padding "0 12px"
        :border-radius "7px"
        :background-color ,theme:background-color+
        :color ,theme:on-background-color
        :overflow "hidden"
        :cursor "pointer")
      `("#url > span"
        :flex "none"
        :font-size "13px"
        :font-weight "400"
        :line-height "16px"
        :color ,theme:on-background-color)
      '("#url > span:empty"
        :display "none")
      `("#url > .nosave"
        :display "inline-flex"
        :align-items "center"
        :flex "none"
        :height "22px"
        :color ,theme:action-color)
      '("#url > .nosave svg"
        :display "block"
        :height "22px"
        :width "auto")
      '("#url > .loading"
        :display "inline-flex"
        :flex-direction "row"
        :align-items "center"
        :justify-content "center"
        :flex "none"
        :gap "3px"
        :line-height "0")
      '("#url > .loading span"
        :width "4px"
        :height "4px"
        :border-radius "50%"
        :background-color "currentColor"
        :opacity "0.2"
        :animation "status-loading 1.2s ease-in-out infinite")
      '("#url > .loading span:nth-child(2)"
        :animation-delay "0.2s")
      '("#url > .loading span:nth-child(3)"
        :animation-delay "0.4s")
      '(:keyframes "status-loading"
        ("0%, 80%, 100%" :opacity "0.2")
        ("40%" :opacity "1"))
      '("#url button"
        :flex "auto"
        :min-width "0"
        :height "28px"
        :margin 0
        :padding 0
        :overflow "hidden"
        :text-overflow "ellipsis"
        :text-align "left"
        :background-color "transparent"
        :border-radius "0"
        :font-size "13px"
        :font-weight "400"
        :line-height "28px"
        :cursor "pointer")
      '("#buffers"
        :display "flex"
        :align-items "center"
        :gap "5px"
        :flex "1 1 auto"
        :min-width "0"
        :overflow "hidden")
      '("#buffers.tabs-hidden"
        :flex "none")
      '("#tabs"
        :display "flex"
        :align-items "center"
        :gap "5px"
        :flex "0 1 auto"
        :min-width "40px"
        :overflow-x "auto")
      '("#tabs::-webkit-scrollbar"
        :display "none")
      `(".tab"
        :display "inline-flex"
        :align-items "center"
        :gap "4px"
        :flex "none"
        :box-sizing "border-box"
        :max-width "40ch"
        :height "28px"
        :margin 0
        :padding "0 4px 0 12px"
        :border-radius "7px"
        :font-size "13px"
        :font-weight "400"
        :line-height "16px"
        :white-space "nowrap"
        :color ,theme:on-secondary-color
        :background-color "transparent"
        :cursor "pointer")
      `(".tab-label"
        :flex "0 1 auto"
        :min-width "0"
        :overflow "hidden"
        :text-overflow "ellipsis"
        :white-space "nowrap")
      `(".tab-close"
        :display "inline-flex"
        :align-items "center"
        :justify-content "center"
        :flex "none"
        :box-sizing "border-box"
        :width "16px"
        :height "16px"
        :margin 0
        :padding 0
        :border "none"
        :border-radius "8px"
        :background-color "transparent"
        :color "inherit"
        :font-size "11px"
        :font-weight "400"
        :line-height "16px"
        :cursor "pointer"
        :transform "translateY(1.5px)")
      '(".tab-close::before"
        :content "×"
        :display "block"
        :line-height "1"
        :transform "translateY(-1px)")
      `(".tab-close:hover"
        :background-color ,theme:secondary-color)
      `("#modes"
        :display "flex"
        :align-items "center"
        :flex "none"
        :height "28px"
        :margin 0
        :padding 0
        :overflow-x "auto"
        :background-color "transparent"
        :color ,theme:on-secondary-color
        :font-size "13px"
        :font-weight "400"
        :line-height "28px")
      '("#modes::-webkit-scrollbar"
        :display "none")
      '("#modes button"
        :height "28px"
        :margin 0
        :padding "0 5px"
        :border-radius "7px"
        :font-size "13px"
        :font-weight "400"
        :line-height "28px"
        :color "inherit"
        :background-color "transparent"
        :cursor "pointer")
      '("#modes .mode-delta"
        :display "inline-block"
        :transform "translateY(2px) scaleY(0.65)"
        :transform-origin "center")
      '(button
        :appearance "none"
        :background-color "transparent"
        :color "inherit"
        :text-decoration "none"
        :border "none"
        :border-radius "7px"
        :margin 0
        :padding 0
        :font "inherit"
        :outline "none")
      `("#controls button:hover, #new-buffer:hover, #modes button:hover"
        :background-color ,theme:secondary-color)
      `(".tab:hover"
        :background-color ,(format nil "color-mix(in srgb, ~a 60%, ~a)"
                                   theme:secondary-color
                                   theme:background-color))
      `("#url:hover"
        :background-color ,theme:background-color)
      `("button:focus-visible"
        :outline "2px solid"
        :outline-color ,theme:action-color
        :outline-offset "0")
      `(.selected-tab
        :background-color ,(format nil "color-mix(in srgb, ~a 60%, ~a)"
                                   theme:secondary-color
                                   theme:background-color)
        :color ,theme:on-secondary-color
        :font-weight "400")
      `(".selected-tab:hover"
        :background-color ,(format nil "color-mix(in srgb, ~a 60%, ~a)"
                                   theme:secondary-color
                                   theme:background-color)
        :color ,theme:on-secondary-color))))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:export-predicate-name-p t)
  (:metaclass user-class))

(defmethod include-in-buffer-list-p ((buffer status-buffer))
  "A status buffer is not one of the window's tabs."
  nil)

(defmethod focus-beacon-buffer-p ((buffer status-buffer))
  t)

(defmethod (setf height) (value (status-buffer status-buffer))
  (let ((height (max 0 value)))
    (setf (ffi-height status-buffer) height
          (slot-value status-buffer 'height) height)))

(export-always 'mode-status)
(defgeneric mode-status (status mode)
  (:method ((status status-buffer) (mode mode))
    (if (glyph-mode-presentation-p status)
        (glyph mode)
        (str:downcase (name mode))))
  (:documentation "Return a MODE `mode' string description for the STATUS
 `status-buffer'. Upon returning NIL, the mode is not displayed."))

(defun sort-modes-for-status (modes)
  "Return visible modes in MODES, with `nyxt/mode/keyscheme:keyscheme-mode'
placed first."
  (multiple-value-bind (keyscheme-mode other-modes)
      (sera:partition #'nyxt/mode/keyscheme:keyscheme-mode-p
                      (sera:filter #'visible-in-status-p modes))
    (append keyscheme-mode other-modes)))

(export-always 'format-status-modes)
(defmethod format-status-modes ((status status-buffer))
  "Render the enabled modes to HTML string.
Any `nyxt/mode/keyscheme:keyscheme-mode' is placed first.

This leverages `mode-status' which can be specialized for individual modes."
  (let ((buffer (buffer (window status))))
    (spinneret:with-html
      (:nbutton
        :buffer status
        :callback-id "status-toggle-modes"
        :text (:raw "<span class=\"mode-delta\">Δ</span>")
        :title (modes-string buffer)
        `(nyxt:toggle-modes (buffer (window ,status))))
      (loop for mode in (sort-modes-for-status (enabled-modes buffer))
            collect
            (let ((mode mode))
              (when-let ((formatted-mode (mode-status status mode)))
                (:nbutton
                  :buffer status
                  :callback-id (format nil "status-mode-~a" (name mode))
                  :text formatted-mode
                  :title (format nil "Describe ~a" mode)
                  `(describe-class :class (quote ,(name mode))))))))))

(defmethod modes-string ((buffer buffer))
  (format nil "~{~a~^~%~}" (append '("Enabled modes:")
                                   (mapcar #'princ-to-string
                                           (enabled-modes buffer)))))

(export-always 'format-status-buttons)
(defmethod format-status-buttons ((status status-buffer))
  "Render interactive buttons to HTML string."
  (spinneret:with-html
    (:nbutton
      :buffer status
      :callback-id "status-backwards"
      :text (:raw (glyph-left status))
      :title "History-Backwards"
      `(nyxt/mode/history:history-backwards (buffer (window ,status))))
    (:nbutton
      :buffer status
      :callback-id "status-forwards"
      :text (:raw (glyph-right status))
      :title "History-Forwards"
      `(nyxt/mode/history:history-forwards (buffer (window ,status))))
    (:nbutton
      :buffer status
      :id "reload"
      :callback-id "status-reload"
      :text (:raw (glyph-reload status))
      :title "Reload"
      `(nyxt:reload-current-buffer (buffer (window ,status))))
    (:nbutton
      :buffer status
      :callback-id "status-execute-command"
      :text (:raw (glyph-lambda status))
      :title "Execute-Command Menu"
      `(nyxt:execute-command (buffer (window ,status))))))

(export-always 'format-status-load-status)
(defmethod format-status-load-status ((status status-buffer))
  "Render the load status to HTML string.
By default, renders the loading mark when loading a URL."
  (let ((buffer (buffer (window status))))
    (spinneret:with-html
      (when (and (web-buffer-p buffer)
                 (eq (slot-value buffer 'status) :loading))
        (:span :class "loading" :aria-hidden "true"
               (:span) (:span) (:span))))))

(export-always 'format-status-url)
(defmethod format-status-url ((status status-buffer))
  "Format the current URL for the STATUS buffer."
  (let* ((buffer (buffer (window status)))
         (url (url buffer))
         (url-display (cond ((quri:uri-https-p url)
                             (quri:uri-host url))
                            ((quri:uri-http-p url)
                             (format nil "! ~a" (render-url url)))
                            (t (render-url url)))))
    (spinneret:with-html
      (when (nosave-buffer-p buffer)
        (:span :class "nosave" :title "This buffer leaves no browsing record."
               (:raw (glyph-nosave status))))
      (:nbutton :buffer status
                :callback-id "status-set-url"
                :text url-display
                :title (title buffer)
        `(nyxt:set-url (buffer (window ,status)))))))

(export-always 'format-status-tabs)
(defun format-internal-tab-display-text (url)
  "Return display text for internal URL tabs.
The text is the page name. A standard parser may store that name in the host,
or in the path under `page'."
  (let ((scheme (quri:uri-scheme url))
        (name (internal-page-name url)))
    (if name
        (format nil "~a:~a" scheme (symbol->param-name name))
        (let* ((path (or (quri:uri-path url) "/"))
               (host (quri:uri-host url))
               (path-display (if (and (member :nyxt-cef-status-host-as-path *features*)
                                      (or (null (quri:uri-path url))
                                          (string= (quri:uri-path url) "/"))
                                      host
                                      (not (uiop:emptyp host)))
                                 host
                                 path)))
          (format nil "~a:~a" scheme path-display)))))

(defun tab-label (buffer)
  "Return the label shown for BUFFER in the status tab strip."
  (let* ((url (url buffer))
         (tab-display-text (if (internal-url-p url)
                               (format-internal-tab-display-text url)
                               (quri:uri-domain url))))
    (if (uiop:emptyp (title buffer))
        tab-display-text
        (title buffer))))

(defmethod format-status-tabs ((status status-buffer))
  "Render the open buffers to HTML string suitable for STATUS."
  (let* ((buffers (reverse (buffer-list)))
         (shown-buffer (buffer (window status))))
    (spinneret:with-html
      (loop for buffer in buffers
            collect
            (let* ((buffer-id (id buffer))
                   (tab-label (tab-label buffer)))
              (:span
               :id (format nil "tab-~d" buffer-id)
               :class (if (eq shown-buffer buffer)
                          "selected-tab tab"
                          "tab")
               :title tab-label
               :onclick (ps:ps
                          (unless (ps:chain event target (closest ".tab-close"))
                            (nyxt/ps:lisp-eval
                             (:id (format nil "select-tab-~d" buffer-id)
                              :title "select-tab"
                              :buffer status)
                             (when-let ((target (buffer-get buffer-id)))
                               (set-current-buffer target)))))
               (:span :class "tab-label" tab-label)
               (:button
                :class "tab-close"
                :type "button"
                :title "Close buffer"
                :onclick (ps:ps
                           (ps:chain event (stop-propagation))
                           (nyxt/ps:lisp-eval
                            (:id (format nil "close-tab-~d" buffer-id)
                             :title "close-tab"
                             :buffer status)
                            (when-let ((target (buffer-get buffer-id)))
                              (delete-buffer :buffers target)))))))))))

(defmethod update-status-modes ((status status-buffer))
  "Update ONLY the modes to avoid redrawing the whole status buffer."
  (ps-eval :async t :buffer status
    (setf (ps:@ (nyxt/ps:qs document "#modes") |innerHTML|)
          (ps:lisp
           (spinneret:with-html-string (format-status-modes status))))))

(defmethod update-status-tabs ((status status-buffer))
  "Update ONLY the status tabs to avoid redrawing the whole status buffer."
  (when (show-tabs-p status)
    (ps-eval :async t :buffer status
      (setf (ps:@ (nyxt/ps:qs document "#tabs") |innerHTML|)
            (ps:lisp
             (spinneret:with-html-string (format-status-tabs status)))))))

(defmethod update-status-tab ((status status-buffer) (buffer buffer))
  "Update only BUFFER's tab in STATUS.
A title change used to redraw every tab; touching one label is O(1)."
  (when (show-tabs-p status)
    (ps-eval :async t :buffer status
      (let ((tab (nyxt/ps:qs document
                            (ps:lisp (format nil "#tab-~d" (id buffer))))))
        (when tab
          (let ((label (nyxt/ps:qs tab ".tab-label"))
                (text (ps:lisp (tab-label buffer))))
            (when label
              (setf (ps:@ label text-content) text))
            (setf (ps:@ tab title) text)))))))

(defmethod update-status-url ((status status-buffer))
  "Update ONLY the URL to avoid redrawing the whole status buffer."
  (ps-eval :async t :buffer status
    (setf (ps:@ (nyxt/ps:qs document "#url") |innerHTML|)
          (ps:lisp
           (spinneret:with-html-string
             (format-status-load-status status)
             (format-status-url status))))))

(export-always 'format-status-new-buffer)
(defmethod format-status-new-buffer ((status status-buffer))
  "Render the new-buffer button to HTML string."
  (spinneret:with-html
    (:nbutton
      :buffer status
      :id "new-buffer"
      :callback-id "status-new-buffer"
      :text (:raw (glyph-plus status))
      :title "New buffer"
      '(nyxt:make-buffer-focus))))

(export-always 'format-status)
(defmethod format-status ((status status-buffer))
  "Return a string corresponding to the body of the HTML document of STATUS.

To override all that is displayed on STATUS, redefine this method. To partially
override it, redefine methods such as `format-status-url',
`format-status-tabs', or `format-status-new-buffer'.

The tab list is omitted when `show-tabs-p' is nil."
  (let* ((buffer (buffer (window status))))
    (spinneret:with-html-string
      (:div :id "container"
            (:div :id "controls"
                  (format-status-buttons status))
            (:div :id "url"
                  (format-status-load-status status)
                  (format-status-url status))
            (:div :id "buffers"
                  :class (unless (show-tabs-p status) "tabs-hidden")
                  (when (show-tabs-p status)
                    (:div :id "tabs"
                          (format-status-tabs status)))
                  (format-status-new-buffer status))
            (:div :id "modes"
                  :title (modes-string buffer)
                  (format-status-modes status))))))

(defmethod show-selected-tab ((status status-buffer))
  "Scroll the selected tab into view and let the wheel scroll the tab bar.
The wheel listener is installed once per rendered status document; the
tabs container is looked up when a wheel event fires, so tab redraws
that replace its children do not detach it (issue #3556)."
  (ps-eval :async t :buffer status
    (let ((selected-tab
            (ps:aref
             (ps:chain document
                       (get-elements-by-class-name "selected-tab")) 0)))
      (if selected-tab
          (ps:chain selected-tab
                    (scroll-into-view (ps:create inline "center"
                                                 behavior "smooth")))))
    (unless (ps:@ window nyxt-tabs-wheel-listener-p)
      (setf (ps:@ window nyxt-tabs-wheel-listener-p) t)
      (ps:chain document
                (add-event-listener
                 "wheel"
                 (lambda (event)
                   (let ((tabs (nyxt/ps:qs document "#tabs")))
                     (when (and tabs
                                (or (ps:chain tabs
                                              (contains (ps:@ event target)))
                                    (= (ps:@ event target) tabs)))
                       (ps:chain event (prevent-default))
                       (let* ((dy (ps:@ event delta-y))
                              (dx (ps:@ event delta-x))
                              (delta (cond ((> dy 0) dy)
                                           ((< dy 0) dy)
                                           (t dx))))
                         (setf (ps:@ tabs scroll-left)
                               (+ (ps:@ tabs scroll-left) delta))))))
                 (ps:create :passive false))))))

(defmethod print-status ((status-buffer status-buffer))
  (sera:synchronized ((lisp-url-callbacks status-buffer))
    (clrhash (lisp-url-callbacks status-buffer)))
  (ffi-print-status status-buffer (format-status status-buffer))
  (show-selected-tab status-buffer))

(define-command toggle-status-buffer-tabs ((window window))
  "Toggle the buffer tabs in WINDOW's status buffer."
  (let ((status (status-buffer window)))
    (setf (show-tabs-p status) (not (show-tabs-p status)))
    (print-status status)
    (show-tabs-p status)))

(defun install-status-handlers (window)
  "Redraw WINDOW's status buffer when the page it shows changes.
See `define-setf-handler'."
  (let ((status-buffer (status-buffer window)))
    (define-setf-handler modable-buffer modes status-buffer
      (lambda (buffer) (when (eq buffer (buffer window))
                         (print-status status-buffer))))
    (define-setf-handler mode enabled-p status-buffer
      (lambda (mode) (when (eq (buffer mode) (buffer window))
                       (print-status status-buffer))))
    (define-setf-handler document-buffer url status-buffer
      (lambda (_) (declare (ignore _))
        (print-status status-buffer)))
    (define-setf-handler document-buffer title status-buffer
      (lambda (buffer) (update-status-tab status-buffer buffer)))
    (define-setf-handler window buffer status-buffer
      (lambda (_) (declare (ignore _))
        (update-status-url status-buffer)
        (update-status-modes status-buffer)
        (update-status-tabs status-buffer)
        (show-selected-tab status-buffer)))
    (define-setf-handler network-buffer status status-buffer
      (lambda (buffer) (when (eq buffer (buffer window))
                         (print-status status-buffer))))
    (define-setf-handler browser buffers status-buffer
      (lambda (_) (declare (ignore _))
        (print-status status-buffer)))))
