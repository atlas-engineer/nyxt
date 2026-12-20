;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt)

(hooks:define-hook-type keymaps-buffer
    (function ((list-of keymaps:keymap) buffer)
              (values &optional (list-of keymaps:keymap) buffer))
  "Hook to modify keymaps.
Get a list of `nkeymaps:keymap's and `buffer' and return a new list and buffer.")
(export-always '(hook-keymaps-buffer))
(hooks:define-hook-type url->url (function (quri:uri) quri:uri)
  "Hook getting a `quri:uri' and returning same/another one. ")

(export-always 'renderer-buffer)
(defclass renderer-buffer ()
  ()
  (:metaclass interface-class)
  (:documentation "Renderer-specific buffer objects.
Should be redefined by the renderer."))

(defvar %default-modes '(base-mode)
  "The default modes for unspecialized buffers.
This is useful when there is no current buffer.")

(define-class buffer (renderer-buffer)
  ((default-modes
    %default-modes
    :accessor nil
    :type (list-of symbol)
    :documentation "The symbols of the modes to instantiate on buffer creation.
The mode instances are stored in the `modes' BUFFER slot.

The default modes returned by this method are appended to the default modes
inherited from the superclasses.")
   (id
    (new-id)
    :type unsigned-byte
    :documentation "Unique identifier for a buffer.")
   (key-stack
    '()
    :documentation "A stack of the key chords a user has pressed.")
   (last-access
    (time:now)
    :export nil
    :documentation "Timestamp when the buffer was last switched to.")
   (last-key
    nil
    :export nil
    :type (or null keymaps:key)
    :documentation "Last pressed key.")
   (url (quri:uri ""))
   (url-at-point (quri:uri ""))
   (title "")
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
      '(:font-face :font-family "dejavu sans mono"
        :src "url('nyxt-resource:DejaVuSansMono.ttf')" "format('truetype')")
      '(*
        :box-sizing border-box)
      `(body
        :background-color ,theme:background-color
        :color ,theme:on-background-color
        :font-family ,theme:font-family
        :font-size "17px"
        :line-height "24px"
        :margin "0"
        :padding "24px"
        :padding-left "12px"
        :padding-top "2px"
        :padding-bottom "128px")
      '("body:has(> .mode-menu)"
        :padding-top "0")
      '(ul
        :margin-top "0"
        :margin-bottom "0")
      '("ul li::marker"
        :font-size "0.75em")
      '("details > *"
        :margin-left "18px")
      '("details > ul"
        :margin-left "inherit")
      '("details summary"
        :margin-left "inherit"
        :margin-bottom "8px"
        :cursor "pointer")
      '("summary::-webkit-details-marker"
        :padding-bottom "4px")
      '("details > summary"
        :list-style-type "none")
      '("details > summary::-webkit-details-marker"
        :display "none")
      '("details > summary::before"
        :font-weight "bold"
        :content "+"
        :margin-right "5px"
        :display "inline-block")
      '("details[open] > summary::before"
        :content "−")
      '(.section
        :margin-top "2em")
      `("h1,h2,h3,h4,h5,h6"
        :font-family "public sans"
        :color ,theme:heading-color)
      `(h1
        :margin "37px 0 24px"
        :font-size "37px"
        :font-weight "600"
        :line-height "55px"
        :color ,theme:on-background-color)
      '("h1:first-of-type"
        :margin-top "0")
      ;; Name over detail. 7 + 24 + 17 + 7 = 55, so every row is one height.
      ;; The row runs 17px past the text, and a hairline sits on the text edge.
      '(ul.list
        :list-style "none"
        :margin "0 -17px"
        :padding "0")
      '("ul.list > li"
        :position "relative"
        :height "55px"
        :margin "0"
        :padding "0")
      `("ul.list > li:not(:last-child)::after"
        :content ""
        :position "absolute"
        :right "17px"
        :bottom "0"
        :left "17px"
        :height "1px"
        :background-color ,theme:background-color-)
      `("ul.list a"
        :display "block"
        :box-sizing "border-box"
        :height "55px"
        :padding "7px 17px"
        :border-radius "7px"
        :text-decoration "none"
        :color ,theme:on-background-color)
      `("ul.list a:hover"
        :background-color ,theme:background-color-
        :opacity "1")
      `("ul.list a:focus-visible"
        :outline "2px solid"
        :outline-color ,theme:action-color
        :outline-offset "2px"
        :opacity "1")
      '("ul.list a span"
        :display "block"
        :white-space "nowrap"
        :overflow "hidden"
        :text-overflow "ellipsis")
      '("ul.list a span:first-of-type"
        :height "24px"
        :font-size "17px"
        :line-height "24px")
      `("ul.list a span:last-of-type"
        :height "17px"
        :font-size "11px"
        :line-height "17px"
        :color ,theme:primary-color)
      `(hr
        :background-color ,theme:secondary-color
        :color ,theme:on-secondary-color
        :height "2px"
        :border-radius "2px"
        :border-width "0")
      '(button
        :background "transparent"
        :color "inherit"
        :border "none"
        :padding 0
        :font "inherit"
        :outline "inherit")
      `(.button
        :appearance "menulist-button"
        :background-color ,theme:primary-color
        :color ,theme:on-primary-color
        :display "inline-block"
        :text-decoration "none"
        :border-radius "4px"
        :border-color ,theme:primary-color
        :border-style "solid"
        :border-width "0.2em"
        :padding "0.2em"
        :margin "0.2em")
      `(select.button
        :appearance auto
        :background-color ,theme:primary-color
        :color ,theme:on-primary-color)
      `(code
        :font-family ,theme:monospace-font-family
        :font-size "0.9rem")
      `(.code-select
        :position "absolute"
        :top "8px"
        :right "8px"
        :height "24px"
        :padding "0 8px"
        :margin "0"
        :border "none"
        :border-radius "6px"
        :background-color ,theme:background-color
        :color ,theme:primary-color
        :font-size "11px"
        :line-height "17px")
      `(".code-select:hover"
        :background-color ,theme:background-color-
        :color ,theme:action-color)
      '((:and .button :hover)
        :cursor "pointer"
        :opacity 0.8)
      `((:and .button (:or :visited :active))
        :color ,theme:background-color)
      `(.link
        :appearance none
        :text-decoration "underline"
        :display "inline"
        :color ,theme:primary-color)
      '(".link:hover"
        :opacity 0.8)
      `(.action
        :color ,theme:action-color)
      `(.button.action
        :background-color ,theme:action-color
        :color ,theme:on-action-color
        :border-color ,theme:action-color+)
      `(.warning
        :color ,theme:warning-color)
      `(.button.warning
        :background-color ,theme:warning-color
        :color ,theme:on-warning-color
        :border-color ,theme:warning-color+)
      `(.success
        :color ,theme:success-color)
      `(.button.success
        :background-color ,theme:success-color
        :color ,theme:on-success-color
        :border-color ,theme:success-color+)
      `(.highlight
        :color ,theme:highlight-color)
      `(.button.highlight
        :background-color ,theme:highlight-color
        :color ,theme:on-highlight-color
        :border-color ,theme:highlight-color+)
      `(.plain
        :color ,theme:on-background-color
        :background-color ,theme:background-color)
      `(.input
        :appearance "textfield"
        :display "inline-block"
        :color "black"
        :background-color "white"
        :border "0.2em" solid ,theme:secondary-color
        :border-radius "4px"
        :outline "none"
        :padding "0.2em"
        :margin "0.2em")
      `(a
        :color ,theme:primary-color)
      `("a:hover"
        :opacity 0.8)
      `(pre
        :font-family ,theme:monospace-font-family
        :font-size "0.9rem"
        :border-radius "8px"
        :overflow "auto"
        :padding "12px")
      '("table"
        :border-radius "2px"
        :border-spacing "0"
        :width "100%")
      `("pre, p code"
        :color ,theme:on-background-color
        :background-color ,theme:background-color-)
      '("a code"
        :text-decoration underline)
      `("table, th, td"
        :border-color ,theme:primary-color
        :border-width "1px"
        :border-style "solid"
        :background-color ,theme:background-color
        :color ,theme:on-background-color)
      '("td, th"
        :padding "6px")
      `(th
        :background-color ,theme:primary-color
        :color ,theme:on-primary-color
        :text-align "left")
      '("th:first-of-type"
        :border-top-left-radius "1px")
      '("th:last-of-type"
        :border-top-right-radius "1px")
      '("tr:last-of-type td:first-of-type"
        :border-bottom-left-radius "2px")
      '("tr:last-of-type td:last-of-type"
        :border-bottom-right-radius "2px")
      '("table.resizable-table th"
        :resize "horizontal"
        :overflow "auto")
      `("::selection"
        :color ,theme:on-action-color
        :background-color ,theme:action-color)
      `(".mode-menu"
        :position "sticky"
        :z-index "2"
        :top "24px"
        :box-sizing "border-box"
        :margin "0 -24px 24px"
        :padding "4px 22px 0"
        :overflow-anchor "none"
        :background-color "transparent"
        :background-image ,(format nil "linear-gradient(~a, ~a), ~
                                               linear-gradient(~a, ~a), ~
                                               linear-gradient(~a, ~a)"
                                   theme:background-color theme:background-color
                                   theme:background-color theme:background-color
                                   theme:background-color theme:background-color)
        :background-size "100% 7px, 17px 100%, 17px 100%"
        :background-position "top, left, right"
        :background-repeat "no-repeat")
      `(".mode-menu-bar"
        :display "flex"
        :align-items "center"
        :flex-wrap "nowrap"
        :box-sizing "border-box"
        :width "100%"
        :padding "7px"
        :overflow-x "auto"
        :white-space "nowrap"
        :background-color ,(format nil "color-mix(in srgb, ~a 82%, transparent)"
                                   theme:background-color-)
        :backdrop-filter "saturate(180%) blur(20px)"
        :-webkit-backdrop-filter "saturate(180%) blur(20px)"
        :border-radius "7px"
        :scrollbar-width "none")
      `(".mode-menu-bar > button.button"
        :appearance "none"
        :display "inline-flex"
        :align-items "center"
        :flex "none"
        :box-sizing "border-box"
        :height "32px"
        :margin "0"
        :padding "0 11px"
        :border "none"
        :border-radius "7px"
        :background-color "transparent"
        :color ,theme:on-background-color
        :font-size "17px"
        :font-weight "400"
        :line-height "24px"
        :cursor "pointer"
        :opacity "1")
      `(".mode-menu-bar > button.binding"
        :padding-right "7px"
        :border-radius "7px 0 0 7px"
        :color ,theme:primary-color
        :font-size "11px"
        :line-height "17px")
      `(".mode-menu-bar > button.command"
        :padding-left "7px"
        :margin-right "17px"
        :border-radius "0 7px 7px 0")
      `(".mode-menu-bar > button.button:hover"
        :background-color ,theme:background-color
        :opacity "1")
      `(".mode-menu-bar > button.binding:hover + button.command"
        :background-color ,theme:background-color
        :opacity "1")
      `(".mode-menu-bar > button.binding:has(+ button.command:hover)"
        :background-color ,theme:background-color
        :opacity "1")
      `(".mode-menu-bar > button.button:focus-visible"
        :outline "2px solid"
        :outline-color ,theme:action-color
        :outline-offset "2px")
      '(".mode-menu-bar::-webkit-scrollbar"
        :display "none")
      '("dl"
        :display "grid"
        :grid-template-columns "max-content auto"
        :row-gap "10px"
        :column-gap "10px")
      `("dt"
        :grid-column-start 1
        :padding "4px"
        :padding-left "8px"
        :padding-right "8px"
        :border-radius "8px"
        :font-weight "bold"
        :background-color ,theme:background-color-)
      '("dd"
        :margin-inline-start "0"
        :grid-column-start 2)
      '("dd pre"
        :margin-top "0"
        :margin-bottom "0")
      '(".nsection-anchor"
        :display "none")
      '(".nsection-summary:hover .nsection-anchor"
        :display "inline-block")))
   (buffer-delete-hook
    (make-instance 'hook-buffer)
    :type hook-buffer
    :documentation "Hook run before `buffer-delete'.
The handlers take the buffer as argument."))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:export-predicate-name-p t)
  (:metaclass user-class)
  (:documentation "A buffer is the fundamental unit of displayed content.
Buffers result from the computations of a web renderer, which generates a visual
representation of HTML documents.

Rendered URLs or the Nyxt's manual qualify as examples.  Buffers are fully
separated from one another, so that each has its own behavior and settings."))

(defmethod request-resource-hook ((buffer buffer))
  "A method to not error out if the buffer has no `request-resource-hook'.

Useful in FFI functions where we usually specialize things against
`renderer-buffer', not knowing the exact class of those."
  nil)

(defmethod initialize-instance :after ((buffer buffer) &key &allow-other-keys)
  "Dummy method to allow forwarding other key arguments."
  buffer)

(define-class modable-buffer (buffer)
  ((modes
    '()
    :documentation "The list of mode instances.
Modes are instantiated over the result of the `default-modes' method, with
`customize-instance' and not in the initform so that the instantiation form can
access the initialized buffer.")
   (page-mode
    nil
    :documentation "A single mode enabled for internal pages.
This slot stores the mode enabled by internal pages. When the user navigates
away from the internal page, this mode is disabled.")
   (enable-mode-hook
    (make-instance 'hook-mode)
    :type hook-mode
    :documentation "Hook run on mode enabling, after the mode-specific hook.")
   (disable-mode-hook
    (make-instance 'hook-mode)
    :type hook-mode
    :documentation "Hook run on mode disabling, after the mode-specific hook."))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:export-predicate-name-p t)
  (:metaclass user-class)
  (:documentation "A buffer whose behavior can be modified with `mode's."))

(defmethod enable-page-mode ((modable-buffer modable-buffer) mode)
  (unless (eq mode (page-mode modable-buffer))
    (disable-page-mode modable-buffer))
  (when mode
    (enable-modes* mode modable-buffer)
    (setf (page-mode modable-buffer) mode)))

(defmethod disable-page-mode ((modable-buffer modable-buffer))
  (when-let ((old-mode (page-mode modable-buffer)))
    (disable-modes* old-mode modable-buffer)
    (setf (modes modable-buffer)
          (remove old-mode (modes modable-buffer) :key #'name))
    (setf (page-mode modable-buffer) nil)))

(defmethod keyscheme ((buffer buffer))
  keyscheme:cua)

(defmethod (setf keyscheme) (value (buffer buffer))
  value)

(defmethod forward-input-events-p ((buffer buffer))
  nil)

(defmethod (setf forward-input-events-p) (value (buffer buffer))
  value)

(defmethod modes ((buffer buffer))
  "Return the modes active in BUFFER.

Non-`modable-buffer's never have modes.
The default specialization on `buffer' is useful to be able to call the method
regardless of the buffer, with a meaningful result."
  '())

(export-always 'enabled-modes)
(defmethod enabled-modes ((buffer modable-buffer))
  "Only return enabled modes."
  (sera:filter #'enabled-p (modes buffer)))

(defmethod enabled-modes ((buffer buffer))
  "Unless a modable buffer, return NIL for modes."
  nil)

(define-class input-buffer (buffer)
  ((keyscheme
    keyscheme:cua
    :documentation "The keyscheme that will be used for all modes.")
   (current-keymaps-hook
    (make-instance 'hook-keymaps-buffer
                   :combination #'hooks:combine-composed-hook)
    :type hook-keymaps-buffer
    :documentation "Hook run as a return value of `current-keymaps'.")
   (conservative-word-move
    t
    :documentation "If non-nil, the cursor moves to the end
(resp. beginning) of the word when `move-forward-word'
(resp. `move-backward-word') is called.")
   (forward-input-events-p
    nil
    :documentation "When non-nil, keyboard events are
forwarded to the renderer when no binding is found.  Pointer
events (e.g. mouse events) are not affected by this, they are always
forwarded when no binding is found.")
   (last-event
    nil
    :type t
    :export nil
    ;; TODO: Store multiple events?  Maybe when implementing keyboard macros.
    :documentation "The last event received in the current buffer.")
   (lisp-url-callbacks
    (sera:dict)
    :type hash-table
    :export nil
    :documentation "The index of callbacks for `lisp://' URLs.
They are populated by the `nyxt/ps:lisp-eval' Parenscript macro.

It's part of `input-buffer' since any (even offline) buffer that can be clicked
on may want to have dynamic interactions."))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:export-predicate-name-p t)
  (:metaclass user-class)
  (:documentation "A buffer in which the user can input."))

(defmethod keyscheme ((buffer buffer))
  "Return the default keyscheme for non-input buffers."
  keyscheme:cua)

(define-class auxiliary-buffer (buffer)
  ()
  (:export-class-name-p t)
  (:export-predicate-name-p t)
  (:metaclass user-class)
  (:documentation "A strip that shares the window with the page.
The status buffer, the message buffer, and the prompt buffer are auxiliary buffers."))

(define-class modable-auxiliary-buffer (modable-buffer auxiliary-buffer)
  ()
  (:export-class-name-p t)
  (:export-predicate-name-p t)
  (:metaclass user-class)
  (:documentation "An auxiliary strip with its own modes.
Page modes such as `base-mode' and `document-mode' are left off.
The status buffer, the message buffer, and the prompt buffer are instances."))

(defmethod default-modes :around ((buffer modable-auxiliary-buffer))
  (set-difference (call-next-method)
                  (list (sym:resolve-symbol :document-mode :mode)
                        (sym:resolve-symbol :base-mode :mode))))

(define-class document-buffer (buffer)
  ((document-model-delta-threshold
    10
    :documentation "Kept for configuration. The `document-model' is refreshed
when the page reports a DOM change, not by recounting elements."
    :export nil)
   (document-model
    nil
    :reader nil                         ; We use a custom reader.
    :writer t
    :export t
    :type (or null plump:node)
    :documentation "A parsed representation of the rendered buffer.
Computed by `plump:parse', see `update-document-model' for details.")
   (document-model-lock
    (bt:make-recursive-lock "document-model")
    :export nil
    :documentation "Serializes document-model reads and rebuilds on BUFFER.
A finished load starts that rebuild while the next browsing command may
already ask for the model.")
   (keep-search-marks-p
    t
    :type boolean
    :documentation "Whether to keep search marks after exiting the prompt
buffer.")
   (scroll-distance
    32
    :type integer
    :documentation "The distance in pixels for `scroll-down' or `scroll-up'.")
   (smooth-scrolling
    nil
    :documentation "Whether to scroll smoothly.")
   (horizontal-scroll-distance
    50
    :type integer
    :documentation "The distance in pixels for `scroll-left' or `scroll-right'.")
   (zoom-ratio
    nil
    :type (or null float)
    :reader t
    :export t
    :documentation "The current zoom ratio as per `ffi-buffer-zoom-ratio'.
It is an implementation detail and must not be set by the user.")
   (zoom-ratio-step
    0.1
    :type float
    :documentation "The step size for zooming in and out.")
   (page-scroll-ratio
    0.90
    :type float
    :documentation "The ratio of the page to scroll.
A value of 0.95 means that the bottom 5% will be the top 5% when scrolling
down."))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:export-predicate-name-p t)
  (:metaclass user-class)
  (:documentation "Buffers holding structured documents."))

(define-class context-buffer (buffer)
  ((download-directory
    (make-instance 'download-directory)
    :type download-directory
    :documentation "Directory where downloads will be stored.")
   (download-engine
    :initform :renderer
    :type symbol
    :documentation "Select a download engine to use, such as `:lisp' or
`:renderer'."))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:export-predicate-name-p t)
  (:metaclass user-class)
  (:documentation "A buffer that holds buffer-specific settings (see its slots).

Global settings should be stored in `browser' instead.

Conceptually, it's similar to \"private windows\" in popular browsers but the
scope is that of buffers."))

(defmethod print-object ((buffer buffer) stream)
  (print-unreadable-object (buffer stream :type t)
    (format stream "~a ~a" (id buffer) (url buffer))))

(defmethod (setf url) :around (value (buffer document-buffer))
  (declare (ignore value))
  (call-next-method)
  (when-let ((window (window buffer)))
    (set-window-title window)))
(defmethod (setf title) :around (value (buffer document-buffer))
  (declare (ignore value))
  (call-next-method)
  (when-let ((window (window buffer)))
    (set-window-title window)))

(export-always 'default-modes)
(defgeneric default-modes (buffer)
  (:method-combination append)
  ;; TODO: Add a warning method when passing NIL to guard the current buffer not
  ;; bound errors?
  (:method append ((buffer t))
    %default-modes)
  (:method append ((buffer buffer))
    (slot-value buffer 'default-modes))
  (:method :around ((buffer buffer))
    "Remove the duplicates from the `default-modes' and normalize them.
This allows setting modes as :DARK-MODE or 'EMACS-MODE in whatever package, and
Nsymbols will find the proper symbol, unless duplicate."
    (mapcar (alex:rcurry #'resolve-user-symbol :mode (list-all-packages))
            (remove-duplicates (call-next-method)
                               ;; Modes at the beginning of the list have higher
                               ;; priority.
                               :from-end t)))
  (:documentation "BUFFER's default modes. `append's all the methods applicable
to BUFFER to get the full list of modes."))

(define-class network-buffer (buffer)
  ((status
    :unloaded
    :type (member :loading :finished :unloaded :failed)
    :export nil
    :documentation "The status of the buffer.
- `:loading' when loading a web resource.
- `:finished' when done loading a web resource.
- `:unloaded' for buffers that have not been loaded yet, like
  session-restored buffers, dead buffers or new buffers that haven't started the
  loading process yet.")
   (buffer-load-hook
    (make-instance 'hook-url->url
                   :combination #'hooks:combine-composed-hook)
    :type hook-url->url
    :accessor nil
    :export nil
    :documentation "Hook run in `buffer-load' before loading.
The handlers take the URL going to be loaded as argument and must return a
(possibly new) URL.")
   (buffer-loaded-hook
    (make-instance 'hook-buffer)
    :type hook-buffer
    :documentation "Hook run on `on-signal-load-finished'.
The handlers take the buffer as argument.")
   (request-resource-keyscheme-map
    (define-keyscheme-map "request-resource" ()
      keyscheme:default
      (list
       "C-button1" 'request-resource-open-url
       "button2" 'request-resource-open-url
       "C-shift-button1" 'request-resource-open-url-focus
       "shift-button2" 'request-resource-open-url-focus)
      #+darwin keyscheme:cua
      #+darwin
      (list
       "S-button1" 'request-resource-open-url
       "S-shift-button1" 'request-resource-open-url-focus))
    :documentation "Looked up when `request-resource-hook' handlers run.  The
keymap takes functions whose key arguments are `:url' and `:buffer'.")
   (request-resource-hook
    (make-instance 'hook-resource
                   :combination #'combine-composed-hook-until-nil)
    :type hook-resource
    :documentation "Hook run on every resource load.
The handlers are composed, passing a `request-data'
until one of them returns nil or all handlers apply successfully.

Newest hook is run first.
If a `request-data' object is returned, it gets passed to other handlers
or right to the renderer if there are no more handlers.
If nil is returned, stop the hook and cancel the resource load.

The current buffer URL should not be relied upon.  With WebKitGTK, it is the
same as (url REQUEST-DATA).  If you need to access the URL before this request,
inspect the document-mode history.

Example:

\(defmethod configure-instance ((buffer buffer))
  (reduce #'hooks:add-hook
          '(old-reddit-handler auto-proxy-handler)
          :initial-value (request-resource-hook buffer)))"))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:export-predicate-name-p t)
  (:metaclass user-class)
  (:documentation "Buffers that must interact with resources over the network."))

(define-class web-buffer
    (context-buffer network-buffer modable-buffer document-buffer input-buffer)
  ((keywords
    nil
    :reader nil
    :writer t
    :documentation "The keywords parsed from the current web buffer.")
   (visible-snapshot
    nil
    :type (or null vector)
    :documentation "Lossy WebP of the page currently on screen.
NIL until a capture succeeds. Refreshed when the page finishes loading.")
   (document-snapshot
    nil
    :type (or null vector)
    :documentation "Lossy WebP of the whole document, scaled to fit.
NIL until a capture succeeds. Cleared when a load starts."))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:export-predicate-name-p t)
  (:metaclass user-class)
  (:documentation "Buffer for browsing the web."))

(define-class nosave-buffer (web-buffer)
  ()
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:export-predicate-name-p t)
  (:metaclass user-class)
  (:documentation "A `web-buffer' that leaves no browsing record.
`history-mode' stays off, so visits are not recorded. Cookies and site data
are kept apart from other buffers."))

(defmethod customize-instance :after
    ((buffer buffer) &key (browser *browser*) no-hook-p
     &allow-other-keys)
  "Finalize buffer.
Return the created buffer."
  (unless (or no-hook-p (not browser))
    (hooks:run-hook (buffer-before-make-hook browser) buffer))
  buffer)

(defmethod customize-instance :after
    ((buffer modable-buffer)
     &key (browser *browser*) no-hook-p extra-modes
     &allow-other-keys)
  "Finalize instantiation of modable BUFFER.
In particular,
- Run `buffer-make-hook';
- `enable' the modes from the `modes' slot, `default-modes', and the
EXTRA-MODES
- Run `buffer-after-make-hook'."
  (unless no-hook-p
    (hooks:run-hook (buffer-make-hook browser) buffer))
  (mapc #'enable (modes buffer))
  (enable-modes* (append (reverse (default-modes buffer))
                         (uiop:ensure-list extra-modes))
                 buffer)
  (unless no-hook-p
    (hooks:run-hook (buffer-after-make-hook browser) buffer))
  buffer)

(defmethod customize-instance :after ((buffer context-buffer)
                                      &key &allow-other-keys)
  "Finalize buffer.
Return the created buffer."
  (buffer-set (id buffer) buffer)
  buffer)

(export-always 'buffer-navigation-id)
(defun buffer-navigation-id (buffer)
  "Return BUFFER's current navigation identity, or NIL.
A document read that finishes after this identity changes belongs to an
earlier page and must not replace the current model.
This is a function, because a method on `buffer' is more specific than a
method on the CEF buffer class."
  (let* ((package (find-package "NYXT/RENDERER/CEF"))
         (slot (and package (find-symbol "LOAD-GENERATION" package))))
    (when (and slot (slot-exists-p buffer slot) (slot-boundp buffer slot))
      (slot-value buffer slot))))

(defun assign-nyxt-identifiers (node &optional (counter 0))
  "Number NODE and its descendants in the document model.
The walk matches the live page: shadow children, then light children.
Existing identifiers stay, so a pierced CDP tree keeps the ids already on the page."
  (when (plump:element-p node)
    (unless (plump:has-attribute node "nyxt-identifier")
      (setf (plump:attribute node "nyxt-identifier") (princ-to-string counter)))
    (incf counter)
    (when (plump:has-attribute node "nyxt-shadow-root")
      (let ((shadow (find "shadow-root" (plump:children node)
                          :key (lambda (child)
                                 (and (plump:element-p child) (plump:tag-name child)))
                          :test #'string=)))
        (when shadow
          (setf counter (assign-nyxt-identifiers shadow counter))))))
  (when (plump:nesting-node-p node)
    (loop for child across (plump:children node)
          unless (and (plump:element-p child)
                      (string= (plump:tag-name child) "shadow-root"))
            do (setf counter (assign-nyxt-identifiers child counter))))
  counter)

(defun live-nyxt-identifier-present-p (buffer element)
  "Return true when ELEMENT's `nyxt-identifier' is already on BUFFER's page."
  (when-let ((id (ignore-errors (nyxt/dom:get-nyxt-id element))))
    (unless (uiop:emptyp id)
      (eq t (ps-eval :buffer buffer
              (not (null (nyxt/ps:rqs-nyxt-id document (ps:lisp id)))))))))

(defun ensure-live-nyxt-identifier (buffer element)
  "Stamp BUFFER's live page when ELEMENT's identifier is not already there.
Hints stamp the elements they draw. A later click can use that identifier
without walking the rest of the page."
  (unless (live-nyxt-identifier-present-p buffer element)
    (ensure-live-nyxt-identifiers buffer)))

(export-always 'ensure-live-nyxt-identifiers)
(defun ensure-live-nyxt-identifiers (buffer)
  "Stamp BUFFER's live elements with the same identifiers as the document model.
Commands that find a page node by `nyxt-identifier' call this first. Ordinary
document reads do not, because walking every node is the slow part of a large page.
A page that is already stamped and unchanged is left alone.
The same walk records each stamped element in `window.nyxtElementsById', so a
later mark can find the node without querying the page again."
  (ps-eval :buffer buffer
    (defun nyxt-identifier-children (node)
      (if (and (ps:@ node shadow-root)
               (ps:@ node shadow-root children))
          (ps:chain *array
                    (from (ps:@ node shadow-root children))
                    (concat (ps:chain *array
                                      (from (ps:@ node children)))))
          (ps:@ node children)))
    (defun remember-nyxt-identifier (node)
      (when (and node (ps:@ node has-attribute)
                 (ps:chain node (has-attribute "nyxt-identifier")))
        (setf (ps:getprop (ps:@ window nyxt-elements-by-id)
                          (ps:chain node (get-attribute "nyxt-identifier")))
              node)
        (let ((children (nyxt-identifier-children node)))
          (when children
            (dolist (child children)
              (remember-nyxt-identifier child))))))
    (if (and (ps:@ document body)
             (ps:chain document body (has-attribute "nyxt-identifier"))
             (ps:@ window nyxt-model-observer)
             (not (ps:@ window nyxt-model-dirty)))
        (unless (ps:@ window nyxt-elements-by-id)
          (setf (ps:@ window nyxt-elements-by-id) (ps:create))
          (remember-nyxt-identifier (ps:@ document body)))
        (progn
          (defvar nyxt-identifier-counter 0)
          (setf (ps:@ window nyxt-elements-by-id) (ps:create))
          (defun add-nyxt-identifiers (node)
            (when (and node (ps:@ node has-attribute))
              (let ((id (ps:stringify nyxt-identifier-counter)))
                (ps:chain node (set-attribute "nyxt-identifier" id))
                (setf (ps:getprop (ps:@ window nyxt-elements-by-id) id) node))
              (incf nyxt-identifier-counter)
              (let ((children (nyxt-identifier-children node)))
                (when children
                  (dolist (child children)
                    (add-nyxt-identifiers child))))
              (when (ps:@ node shadow-root)
                (ps:chain node (set-attribute "nyxt-shadow-root" ""))))
            nyxt-identifier-counter)
          (when (ps:@ document body)
            (setf nyxt-identifier-counter
                  (add-nyxt-identifiers (ps:chain document body))))))))

(export-always 'update-document-model)
(defun update-document-model (&key buffer)
  "Update BUFFER's `document-model' as to include Nyxt identifiers."
  (bt:with-recursive-lock-held ((document-model-lock buffer))
    (let ((generation (buffer-navigation-id buffer)))
      (when-let ((dom (or (ffi-buffer-document-model buffer)
                          (when-let ((body-json (nyxt/dom::get-document-body-json buffer)))
                            (nyxt/dom::named-json-parse body-json)))))
        (let ((body (clss:select "body" dom)))
          (assign-nyxt-identifiers (if (plusp (length body))
                                       (aref body 0)
                                       dom)))
        (setf (gethash dom nyxt/dom::*dom-buffers*) buffer)
        (unless (or (uiop:emptyp (plump:text dom))
                    (and generation
                         (not (eql generation (buffer-navigation-id buffer)))))
          (setf (document-model buffer) dom)
          (watch-document-model buffer)
          (when (web-buffer-p buffer)
            (setf (keywords buffer)
                  (analysis:extract-keywords
                   (str:join " "
                             (map 'list #'plump:text
                                  (clss:select "p" dom)))))))))))

(defun watch-document-model (buffer)
  "Mark BUFFER's page dirty when its DOM changes.
Nyxt's own hint overlay and identifier attributes do not dirty the model."
  (ps-eval :buffer buffer
    (defun nyxt-model-hint-node-p (node)
      (and node
           (or (= (ps:@ node id) "nyxt-hints")
               (and (ps:@ node parent-element)
                    (ps:chain node (closest "#nyxt-hints"))))))
    (defun nyxt-model-hint-mutation-p (record)
      (when (nyxt-model-hint-node-p (ps:@ record target))
        (return-from nyxt-model-hint-mutation-p t))
      (when (= (ps:@ record type) "childList")
        (let ((nodes (ps:chain *array (from (ps:@ record added-nodes))
                               (concat (ps:chain *array (from (ps:@ record removed-nodes))))))
              (hint-only t))
          (ps:dolist (node nodes)
            (unless (nyxt-model-hint-node-p node)
              (setf hint-only nil)))
          (and hint-only (> (ps:@ nodes length) 0)))))
    (when (ps:@ window nyxt-model-observer)
      (ps:chain window nyxt-model-observer (disconnect)))
    (setf (ps:@ window nyxt-model-dirty) nil)
    (setf (ps:@ window nyxt-model-observer)
          (ps:new (|MutationObserver|
                   (lambda (records)
                     (ps:dolist (record records)
                      (unless (or (nyxt-model-hint-mutation-p record)
                                  (and (= (ps:@ record type) "attributes")
                                       (or (= (ps:@ record attribute-name) "nyxt-identifier")
                                           (= (ps:@ record attribute-name) "nyxt-hint")
                                           (= (ps:@ record attribute-name) "nyxt-hintable")
                                           (= (ps:@ record attribute-name) "nyxt-shadow-root")
                                           (and (= (ps:@ record attribute-name) "style")
                                                (eq (ps:@ record target)
                                                    (ps:@ document document-element))))))
                        (setf (ps:@ window nyxt-model-dirty) t)
                        (return)))))))
    (ps:chain window nyxt-model-observer
              (observe (ps:@ document document-element)
                       (ps:create "subtree" t
                                  "childList" t
                                  "characterData" t
                                  "attributes" t)))
    (setf (ps:@ window nyxt-model-dirty) nil)))

(defun document-model-dirty-p (buffer)
  "Return true when BUFFER's page has changed since the document model was read.
A page with no observer is dirty, so the next read rebuilds the model.
Pending mutations are drained first, because the observer callback runs later."
  (not (eq t (ps-eval :buffer buffer
               (progn
                 (when (ps:@ window nyxt-model-observer)
                   (ps:dolist (record (ps:chain window nyxt-model-observer (take-records)))
                     (unless (or (nyxt-model-hint-mutation-p record)
                                 (and (= (ps:@ record type) "attributes")
                                      (or (= (ps:@ record attribute-name) "nyxt-identifier")
                                          (= (ps:@ record attribute-name) "nyxt-hint")
                                          (= (ps:@ record attribute-name) "nyxt-hintable")
                                          (= (ps:@ record attribute-name) "nyxt-shadow-root")
                                          (and (= (ps:@ record attribute-name) "style")
                                               (eq (ps:@ record target)
                                                   (ps:@ document document-element))))))
                       (setf (ps:@ window nyxt-model-dirty) t))))
                 (and (ps:@ window nyxt-model-observer)
                      (not (ps:@ window nyxt-model-dirty))))))))

(export-always 'dead-buffer-p)
(defun dead-buffer-p (buffer)
  "Return non-nil when BUFFER has been removed from the browser."
  (not (buffer-get (id buffer))))

(defmethod document-model ((buffer buffer) &key use-cached-p)
  (declare (ignore use-cached-p))
  nil)

(defmethod document-model ((buffer document-buffer) &key use-cached-p)
  "A wraparound accessor to BUFFER's `document-model'.

When the page has changed since the model was read, runs `update-document-model'."
  (if (or use-cached-p
          (dead-buffer-p buffer)
          (and (slot-exists-p buffer 'status)
               (not (eq (status buffer) :finished))))
      (slot-value buffer 'document-model)
      (bt:with-recursive-lock-held ((document-model-lock buffer))
        (let ((value (slot-value buffer 'document-model)))
          (if (and value (not (document-model-dirty-p buffer)))
              value
              (progn
                (update-document-model :buffer buffer)
                (slot-value buffer 'document-model)))))))

(defmethod keywords ((buffer buffer))
  nil)

(defmethod keywords ((buffer web-buffer))
  "Return the terms that best describe the contents of BUFFER.
They are parsed when the page's document is read. NIL until then, and when
the page has none."
  (slot-value buffer 'keywords))

(define-class keyword-source (prompter:source)
  ((prompter:name "Keywords")
   (buffer
    nil
    :type (maybe buffer))
   (prompter:enable-marks-p t)
   (prompter:constructor (lambda (source)
                           (when (buffer source)
                             (mapcar #'first (nyxt::keywords (buffer source)))))))
  (:export-class-name-p t)
  (:documentation "Source listing the keywords for source `buffer'."))

(defun load-failed-p (buffer)
  "Only `network-buffer' loads can fail."
  (and (network-buffer-p buffer)
       (eq (slot-value buffer 'status) :failed)))

(hooks:define-hook-type buffer (function (buffer))
  "Hook acting on `buffer's.")

(define-command make-buffer (&rest args &key (title "") modes
                             (url (if *browser*
                                      (default-new-buffer-url *browser*)
                                      (quri:uri (nyxt-url 'new))))
                             (load-url-p t) (buffer-class 'web-buffer)
                             &allow-other-keys)
  "Create a new buffer.
MODES is a list of mode symbols.
If URL is empty, the `default-new-buffer-url' browser slot is used instead.
To load nothing, set it to 'about:blank'.
LOAD-URL-P controls whether to load URL right at buffer creation."
  (let* ((default-url (if *browser*
                          (default-new-buffer-url *browser*)
                          (quri:uri (nyxt-url 'new))))
         (url (url (if (url-empty-p url) default-url url)))
         (buffer (apply #'make-instance buffer-class
                        :title title
                        :url url
                        :extra-modes modes
                        args)))
    (when load-url-p
      (ffi-buffer-load buffer url))
    buffer))

(define-command make-buffer-focus (&key (url (default-new-buffer-url *browser*)))
  "Switch to a new buffer.
See `make-buffer'."
  (let ((buffer (make-buffer :url url)))
    (set-current-buffer buffer)
    buffer))

(define-command make-nosave-buffer (&rest args &key &allow-other-keys)
  "Create a buffer that leaves no browsing record."
  (apply #'make-buffer :buffer-class 'nosave-buffer args))

(define-command make-nosave-buffer-focus (&key (url (default-new-buffer-url *browser*)))
  "Switch to a new buffer that leaves no browsing record."
  (let ((buffer (make-nosave-buffer :url url)))
    (set-current-buffer buffer)
    buffer))

(-> add-to-recent-buffers (buffer) *)
(defun add-to-recent-buffers (buffer)
  "Push BUFFER to the front of `recent-buffers'.
The notion of first element is dictated by `containers:first-item'."
  (when (include-in-buffer-list-p buffer)
    (containers:delete-item (recent-buffers *browser*) buffer)
    (containers:insert-item (recent-buffers *browser*) buffer)))

(export-always 'include-in-buffer-list-p)
(defgeneric include-in-buffer-list-p (buffer)
  (:method ((buffer buffer)) t)
  (:documentation "Whether BUFFER should be included in the buffer list."))

(export-always 'buffer-list)
(defun buffer-list ()
  "Order is stable."
  (sort (remove-if-not #'include-in-buffer-list-p
                       (alex:hash-table-values (buffers *browser*)))
        #'>
        :key #'id))

(export-always 'internal-buffers)
(defun internal-buffer-list (&key (all nil))
  ;; Note that the `buffers' slot only keeps track of "main" buffers.
  (append (sera:filter #'internal-url-p (buffer-list))
          (when all
            (alex:flatten (loop for window in (window-list)
                                collect (active-prompt-buffers window)
                                collect (status-buffer window)
                                collect (message-buffer window)
                                collect (panel-buffers window))))))

(defun buffer-get (id)
  "Get the `buffer' with the corresponding ID."
  (or (gethash id (slot-value *browser* 'buffers))
      (find-if
       (lambda (prompt-buffer) (eql (id prompt-buffer) id))
       (mapcan
        #'active-prompt-buffers
        (alexandria:hash-table-values (windows *browser*))))))

(defun buffer-set (id buffer)
  "Ensure that entry ID->BUFFER belongs to `buffers' hash table."
  (when *browser*
    ;; Mutate state of the hash table.
    (setf (gethash id (slot-value *browser* 'buffers)) buffer)
    ;; Notify `buffers' of the new hash table state. Useful, for example, to
    ;; update the status buffer.
    (setf (buffers *browser*) (buffers *browser*))))

(-> drop-buffer-setf-handlers (buffer) t)
(defun drop-buffer-setf-handlers (buffer)
  "Drop `define-setf-handler' handlers for BUFFER and its modes."
  (remove-setf-handlers buffer)
  (mapc #'remove-setf-handlers (modes buffer)))

(defun buffer-delete (id)
  "Remove `buffers' hash table entry matching key ID.
Handlers from `define-setf-handler' on that buffer and its modes are dropped.

This is a low-level function.  See `buffer-delete' and `delete-buffer'."
  ;; Mutate state of the hash table.
  (when *browser*
    (when-let ((buffer (gethash id (slot-value *browser* 'buffers))))
      (drop-buffer-setf-handlers buffer))
    (remhash id (slot-value *browser* 'buffers))
    ;; Notify `buffers' of the new hash table state. Useful, for example, to
    ;; update the status buffer.
    (setf (buffers *browser*) (buffers *browser*))))

(export-always 'window-list)
(defun window-list ()
  "Return a list of all the open `windows'."
  (when *browser*
    (alex:hash-table-values (windows *browser*))))

(defmethod window ((buffer buffer))
  "Get the window containing a buffer."
  (or (window-showing-buffer buffer)
      (find buffer (alex:hash-table-values (windows *browser*))
            :key #'buffer)))

(defun background-buffer ()
  "Return unshown buffers sorted by `last-access', when applicable.
If none exist, make a new buffer."
  (if-let ((unshown (set-difference (buffer-list)
                                    (mapcan (lambda (window)
                                              (copy-list (window-page-buffers window)))
                                            (window-list)))))
    (first (sort-by-time unshown))
    (make-buffer)))

(define-command copy-url (buffer)
  "Save BUFFER URL to clipboard."
  (echo "~s copied to clipboard."
        (copy-to-clipboard (render-url (url buffer)))))

(define-command copy-title (buffer)
  "Save BUFFER page title to clipboard."
  (echo "~a copied to clipboard."
        (copy-to-clipboard (title buffer))))

(define-class buffer-source (prompter:source)
  ((prompter:name "Buffer list")
   (buffer
    nil
    :type (maybe buffer))
   (prompter:constructor
    (lambda (source)
      (let ((origin (or (buffer source)
                        (when-let ((win (current-window)))
                          (buffer win)))))
        (if origin
            (cons origin (remove origin (buffer-list)))
            (buffer-list)))))
   (prompter:filter-preprocessor #'prompter:filter-exact-matches)
   (prompter:enable-marks-p t)
   (prompter:actions-on-return (list (lambda-unmapped-command set-current-buffer)
                                     (lambda-mapped-command ffi-buffer-delete)
                                     'reload-buffers))
   (prompter:actions-on-current-suggestion-enabled-p t)
   (prompter:actions-on-current-suggestion
    (lambda-command set-current-buffer* (buffer)
      "Set current BUFFER for the active window."
      (set-current-buffer buffer :focus nil)))
   (prompter:destructor
    (lambda (prompter source)
      (when-let ((origin (buffer source)))
        (unless (or (prompter:returned-p prompter)
                    (and (window origin)
                         (eq origin (buffer (window origin)))))
          (set-current-buffer origin)))))
   (prompter:active-attributes-keys
    '("Title" "URL" "Keywords")
    :accessor nil))
  (:export-class-name-p t)
  (:metaclass user-class)
  (:documentation "Source for choosing one (or several) of the open buffers.

The `prompter:actions-on-current-suggestion' are set up to preview/switch to the
buffer currently chosen as suggestion."))

(defun buffer-keyword-line (buffer)
  "Return BUFFER's stored keywords on one line, or the empty string."
  (format nil "~{~a~^ ~}"
          (mapcar #'first (keywords buffer))))

(defmethod prompter:object-attributes ((buffer buffer) (source prompter:source))
  (declare (ignore source))
  `(("Title" ,(title buffer) (:width 3))
    ("URL" ,(render-url (url buffer)) (:width 2))
    ,@(when (web-buffer-p buffer)
        `(("Keywords" ,(buffer-keyword-line buffer) (:width 2))))
    ("ID" ,(id buffer) (:width 1))))

(define-command switch-buffer (buffer)
  "Switch buffer using fuzzy completion."
  (prompt
   :prompt "Switch to buffer"
   :sources (make-instance 'buffer-source :buffer buffer)))

(define-command switch-buffer-domain (buffer &key domain)
  "Switch to buffer sharing the same domain as BUFFER."
  (let ((domain (or domain (quri:uri-domain (url buffer)))))
    (prompt
     :prompt "Switch to buffer in current domain"
     :sources (make-instance 'buffer-source
                             :buffer buffer
                             :constructor
                             (sera:filter (match-domain domain)
                                          (sort-by-time (buffer-list)))))))

(flet ((delete-all (buffers &optional predicate)
         (mapcar #'ffi-buffer-delete
                 (sera:filter (or predicate #'identity) buffers))))
  (define-command delete-buffer
      (&key
       (buffers
        (prompt
         :prompt "Delete buffer(s)"
         :sources (make-instance
                   'buffer-source
                   :enable-marks-p t
                   :actions-on-current-suggestion-enabled-p nil
                   :actions-on-return
                   (list
                    (lambda-mapped-command ffi-buffer-delete)
                    (lambda-command buffer-delete-duplicates* (buffers)
                      "Delete all buffers with same URLs, except selected."
                      (delete-all
                       (set-difference (buffer-list) buffers)
                       (lambda (buffer)
                         (member (url buffer) buffers
                                 :key #'url :test #'quri:uri-equal))))
                    (lambda-command buffer-delete-same-host* (buffers)
                      "Delete all the buffers with the same website open."
                      (delete-all
                       (buffer-list)
                       (lambda (buffer)
                         (member (quri:uri-host (url buffer))
                                 (mapcar #'url buffers)
                                 :key #'quri:uri-host
                                 :test #'string-equal))))
                    (lambda-command buffer-delete-same-url* (buffers)
                      "Delete all the buffers with the same page open."
                      (delete-all
                       (buffer-list)
                       (lambda (buffer)
                         (member (url buffer) buffers
                                 :key #'url :test #'quri:uri-equal)))))))
        buffers-supplied-p))
    "Query the buffer(s) to delete.

BUFFERS should be a list of `buffer's."
    (when buffers-supplied-p
      (delete-all (uiop:ensure-list buffers)))))

(define-command delete-all-buffers ()
  "Delete all buffers, with confirmation."
  (if-confirm ((format nil "Delete ~a buffer(s)?" (length (buffer-list))))
      (mapcar #'ffi-buffer-delete (buffer-list))))

(define-command delete-current-buffer (buffer)
  "Delete BUFFER and switch to the last visited one.
If no other buffers exist, load the start page."
  (ffi-buffer-delete buffer))

(define-command delete-other-buffers (buffer)
  "Delete all buffers except BUFFER."
  (let ((buffers-to-delete (remove buffer (buffer-list))))
    (if-confirm ((format nil "Delete ~a buffer(s)?" (length buffers-to-delete)))
        (mapcar #'ffi-buffer-delete buffers-to-delete))))

;; Useful to be used by prompt buffer actions, since they take a list as
;; argument.
(export-always 'buffer-load*)
(defun buffer-load* (url-list buffer)
  "Load first element of URL-LIST in BUFFER and the rest in new buffers."
  (mapc (lambda (url) (make-buffer :url (url url))) (rest url-list))
  (when buffer
    (ffi-buffer-load buffer (url (first url-list)))))

(defun source-buffer-load-action (source)
  (lambda-command buffer-load-in-source* (url-list)
    "Load URL-LIST starting in SOURCE's buffer."
    (buffer-load* url-list (buffer source))))

(define-class global-history-source (prompter:source)
  ((prompter:name "Global history")
   (buffer
    nil
    :type (maybe buffer))
   (prompter:constructor (recent-distinct-history-entries 512 *browser*))
   (prompter:enable-marks-p t)
   (prompter:filter-preprocessor #'prompter:filter-exact-matches))
  (:export-class-name-p t)
  (:metaclass user-class)
  (:documentation "Source listing the latest distinct URLs in history.
Offers at most 512 URLs, newest first.
Loads the entry with default `prompter:actions-on-return'."))

(defmethod initialize-instance :after ((source global-history-source)
                                       &key (actions-on-return nil actions-supplied-p)
                                       &allow-other-keys)
  (declare (ignore actions-on-return))
  (unless actions-supplied-p
    (setf (slot-value source 'prompter:actions-on-return)
          (list (source-buffer-load-action source)))))

(define-class url-or-query ()
  ((data
    ""
    :type string
    :documentation "A string to be resolved to a URL via `url'.")
   (kind
    :initarg nil
    :type (maybe keyword)
    :documentation "A keyword that classifies `data' based on its content.
One of `:url' or `:search-query'.")
   (search-engine
    :type (maybe search-engine)
    :documentation "Applicable when `kind' is `:search-query'.")
   (search-query
    :initarg nil
    :type (maybe string)
    :documentation "Applicable when `kind' is `:search-query'."))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:documentation "Helper structure that resolves user input to a URL.

Determine whether a valid https URL, local file or a search engine query is
requested.  When the first word of `data' matches the `shortcut' of a
`search-engine', then it is interpreted as a search engine query."))

(defmethod print-object ((query url-or-query) stream)
  (print-unreadable-object (query stream :type t)
    (format stream "~a" (data query))))

(defmethod initialize-instance :after ((query url-or-query)
                                       &key &allow-other-keys)
  (with-slots (data kind search-engine search-query) query
    (setf data (str:trim data))
    (cond ((str:blankp data) t)
          ((valid-url-p data :check-tld-p nil) (setf kind :url))
          ((ignore-errors (valid-url-p (str:concat "https://" data)
                                       :check-tld-p t))
           (setf kind :url
                 data (str:concat "https://" data)))
          ((let ((path (ignore-errors (uiop:parse-native-namestring data))))
             (and path
                  (not (wild-pathname-p path))
                  (ignore-errors (uiop:file-exists-p path))))
           (setf kind :url
                 data (str:concat "file://" (uiop:native-namestring data))))
          (t
           (let* ((terms (sera:tokens data))
                  (explicit-engine
                    (find (first terms) (search-engines *browser*)
                          :key #'shortcut :test #'string-equal))
                  (engine (or explicit-engine
                              (default-search-engine *browser*))))
             (when engine
               (setf kind :search-query
                     search-engine engine)
               (if explicit-engine
                   (setf search-query (str:join " " (rest terms)))
                   (setf search-query data
                         data (format-query data engine)))))))))

(export-always 'search-suggestions)
(defmethod search-suggestions ((query url-or-query))
  (with-slots (search-engine search-query) query
    (when search-engine
      (let ((suggestions (suggestions search-query search-engine)))
        (mapcar (lambda (suggestion)
                  (make-instance 'url-or-query
                                 :data (format-query suggestion search-engine)))
                ;; Ensure that search-query is the first suggestion.
                (if (string-equal search-query (first suggestions))
                    suggestions
                    (append (list search-query) suggestions)))))))

(defmethod url ((query url-or-query))
  (with-slots (data kind search-engine search-query) query
    (quri:uri (if (and (eq :search-query kind) search-engine)
                  (format-url search-query search-engine)
                  data))))

(define-class url-or-query-source (prompter:source)
  ((prompter:name "Suggestions")
   (buffer
    nil
    :type (maybe buffer))
   (prompter:filter-preprocessor nil)
   (prompter:filter-postprocessor
    (lambda (suggestions source input)
      (declare (ignore suggestions source))
      (let ((query (make-instance 'url-or-query :data input)))
        (if (and (eq :search-query (kind query))
                 (search-engine-suggestions-p *browser*))
            (progn
              (sleep 0.15)
              (or (remove (search-query query)
                          (search-suggestions query)
                          :key #'search-query
                          :test #'string-equal)
                  '()))
            '()))))
   (prompter:filter nil))
  (:export-class-name-p t)
  (:metaclass user-class)
  (:documentation "Search-engine completions for the current input.
The typed URL or search is a separate source. See `url-or-query'."))

(defmethod initialize-instance :after ((source url-or-query-source)
                                       &key (actions-on-return nil actions-supplied-p)
                                       &allow-other-keys)
  (declare (ignore actions-on-return))
  (unless actions-supplied-p
    (setf (slot-value source 'prompter:actions-on-return)
          (list (source-buffer-load-action source)))))

(defmethod prompter:object-attributes ((query url-or-query)
                                       (source prompter:source))
  (declare (ignore source))
  (with-slots (data kind search-engine search-query) query
    `(("Input" ,(or search-query data) (:width 5))
      ("Type" ,(cond ((null kind) "")
                     ((eq kind :search-query)
                      (if search-engine (name search-engine) ""))
                     (t kind))
              (:width 2)))))

(export-always 'url-sources)
(defmethod url-sources ((buffer buffer) actions-on-return)
  "Return list of `set-url' sources.
The returned sources should have `url' or `prompter:actions-on-return' methods
specified for their contents.
The search for the typed text is first, so it is ready while history and
completions are still loading."
  (let ((actions-on-return (uiop:ensure-list actions-on-return)))
    (append
     (list (make-instance 'prompter:source
                          :name "URL or search query"
                          :filter-preprocessor
                          (lambda (suggestions source input)
                            (declare (ignore suggestions source))
                            (let ((input (str:trim input)))
                              (unless (str:blankp input)
                                (list (make-instance 'url-or-query :data input)))))
                          :filter nil
                          :actions-on-return actions-on-return)
           (make-instance 'url-or-query-source
                          :buffer buffer
                          :actions-on-return actions-on-return)
           (make-instance 'global-history-source
                          :buffer buffer
                          :actions-on-return actions-on-return))
     (mappend (rcurry #'url-sources (uiop:ensure-list actions-on-return))
              (enabled-modes buffer)))))

(define-command set-url (buffer &key default-action)
  "Set the URL for BUFFER, completing with history.
The prompt starts with a `composite-source', the top suggestions from each
source, so a result can be chosen without moving through every source.
When the input is a search, the first suggestion searches for that text and
is ready before history and search completions."
  (let* ((history (set-url-history *browser*))
         (load-in-buffer (lambda-command buffer-load-in-target* (suggestions)
                           "Load URL(s) starting in BUFFER."
                           (buffer-load* suggestions buffer)))
         (actions-on-return
           (list load-in-buffer
                 (lambda-command copy-url* (suggestions)
                   "Copy the URL of the chosen suggestion."
                   (copy-to-clipboard
                    (render-url (url (first suggestions))))))))
    (when default-action
      (pushnew default-action actions-on-return))
    (prompt :prompt "Open URL"
            :input (render-url (url buffer))
            :history history
            :composite-source-p t
            :sources (url-sources buffer actions-on-return))
    buffer))

(define-command set-url-new-buffer (buffer)
  "Set the URL in a new BUFFER, completing with history."
  (set-url buffer
           :default-action
           (lambda-command new-buffer-load* (suggestion-values)
             "Load URL(s) in new buffer(s)."
             (mapc (lambda (suggestion) (make-buffer :url (url suggestion)))
                   (rest suggestion-values))
             (make-buffer-focus :url (url (first suggestion-values))))))

(define-command reload-current-buffer (buffer)
  "Reload BUFFER.
Return it."
  (ffi-buffer-reload buffer))

(define-command reload-buffers
    (&optional (buffers
                (prompt
                 :prompt "Reload buffer(s)"
                 :sources (make-instance 'buffer-source :enable-marks-p t))))
  "Prompt for BUFFERS to be reloaded.
Return BUFFERS."
  (mapcar #'ffi-buffer-reload (alex:ensure-list buffers))
  buffers)

(define-command switch-buffer-previous (buffer &key (offset 1))
  "Switch to the previous buffer."
  (let ((buffer-list (buffer-list)))
    (when buffer-list
      (set-current-buffer (nth (mod (+ offset (or (position buffer buffer-list) 0))
                                    (length buffer-list))
                               buffer-list)))))

(define-command switch-buffer-next (buffer &key (offset 1))
  "Switch to the next buffer."
  (switch-buffer-previous buffer :offset (- offset)))

(define-command switch-buffer-last ()
  "Switch to the last visited buffer.

The buffer with the most recent access time is returned."
  (when-let ((buffer (second (sort-by-time (buffer-list)))))
    (set-current-buffer buffer)))

(define-command open-inspector (buffer)
  "Open the inspector, a graphical tool to inspect BUFFER."
  (ffi-inspector-show buffer)
  buffer)

(defmethod nyxt/dom:click-element :before ((buffer buffer) element)
  (ensure-live-nyxt-identifier buffer element))

(defmethod nyxt/dom:focus-select-element :before ((buffer buffer) element)
  (ensure-live-nyxt-identifier buffer element))

(defmethod nyxt/dom:check-element :before ((buffer buffer) element &key value)
  (declare (ignore value))
  (ensure-live-nyxt-identifier buffer element))

(defmethod nyxt/dom:toggle-details-element :before ((buffer buffer) element)
  (ensure-live-nyxt-identifier buffer element))

(defmethod nyxt/dom:select-option-element :before ((buffer buffer) element parent)
  (declare (ignore parent))
  (ensure-live-nyxt-identifier buffer element))

(defmethod nyxt/dom:scroll-to-element :before ((buffer buffer) element)
  (ensure-live-nyxt-identifier buffer element))

(defmethod nyxt/dom:set-caret-on-start :before ((buffer buffer) element)
  (ensure-live-nyxt-identifier buffer element))
