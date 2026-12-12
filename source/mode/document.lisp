;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(nyxt:define-package :nyxt/mode/document
  (:documentation "Package for `document-mode', mode to interact with structured documents."))
(in-package :nyxt/mode/document)

(define-mode document-mode ()
  "Mode to interact with structured documents.
This is typically for HTML pages, but other formats could be supported too.
It does not assume being online.

Important pieces of functionality are:
- Page scrolling and zooming.
- QR code generation.
- Page source.
- Buffer content summarization.
- Heading navigation.
- Frame selection."
  ((visible-in-status-p nil)
   (keyscheme-map
    (define-keyscheme-map "document-mode" ()
      keyscheme:default
      (list
       "C-M-Z" 'nyxt/mode/passthrough:passthrough-mode
       "C-M-c" 'open-inspector
       "C-C" 'open-inspector
       "C-p" 'print-buffer
       "C-+" 'zoom-page
       "C-=" 'zoom-page              ; Because + shifted = on QWERTY.
       "C-button4" 'zoom-page
       "C-hyphen" 'unzoom-page
       "C-button5" 'unzoom-page
       "C-0" 'reset-page-zoom
       "M-left" 'nyxt/mode/history:history-backwards
       "M-right" 'nyxt/mode/history:history-forwards
       "M-[" 'nyxt/mode/history:history-backwards
       "M-]" 'nyxt/mode/history:history-forwards)
      keyscheme:cua
      (list
       "C-M-s" 'select-frame-new-buffer
       "C-h" 'jump-to-heading
       "C-M-h" 'jump-to-heading-buffers
       "C-c" 'copy
       "C-v" 'paste
       "M-v" 'paste-from-clipboard-ring
       "C-x" 'cut
       "C-a" 'select-all
       "C-z" 'undo
       "C-Z" 'redo
       "C-down" 'scroll-to-bottom
       "C-up" 'scroll-to-top
       ;; Leave SPACE, END, HOME and arrow keys unbound for the renderer
       "keypadleft" 'scroll-left
       "keypadright" 'scroll-right
       "keypadup" 'scroll-up
       "keypaddown" 'scroll-down
       "keypadhome" 'scroll-to-top
       "keypadend" 'scroll-to-bottom
       "keypadpageup" 'scroll-page-up
       "keypadprior" 'scroll-page-up
       "keypadnext" 'scroll-page-down
       "C-u C-o" 'edit-with-external-editor)
      #+darwin keyscheme:cua
      #+darwin
      (list
       "S-c" 'copy
       "S-v" 'paste
       "S-x" 'cut
       "S-a" 'select-all
       "S-z" 'undo
       "S-Z" 'redo
       "S-p" 'print-buffer
       "S-+" 'zoom-page
       "S-=" 'zoom-page
       "S-hyphen" 'unzoom-page
       "S-0" 'reset-page-zoom
       "S-M-c" 'open-inspector
       "S-M-i" 'open-inspector
       "S-M-u" 'view-source
       "S-[" 'nyxt/mode/history:history-backwards
       "S-]" 'nyxt/mode/history:history-forwards)
      keyscheme:emacs
      (list
       "C-c C-s" 'select-frame-new-buffer
       "C-." 'jump-to-heading
       "C-M-." 'jump-to-heading-buffers
       "C-g" 'nothing              ; Emacs users may hit C-g out of habit.
       "M-w" 'copy
       "C-y" 'paste
       "M-y" 'paste-from-clipboard-ring
       "C-w" 'cut
       "C-x h" 'select-all
       "C-/" 'undo
       "C-?" 'redo ; / shifted on QWERTY
       "C-x C-+" 'zoom-page
       "C-x C-=" 'zoom-page ; Because + shifted = on QWERTY.
       "C-x C-hyphen" 'unzoom-page
       "C-x C-0" 'reset-page-zoom
       "C-p" 'scroll-up
       "C-n" 'scroll-down
       "M-<" 'scroll-to-top
       "M->" 'scroll-to-bottom
       "M-v" 'scroll-page-up
       "C-v" 'scroll-page-down
       "C-c C-e" 'nyxt/mode/input-edit:input-edit-mode
       "C-u C-x C-f" 'edit-with-external-editor
       "C-b" 'nyxt/mode/history:history-backwards
       "C-f" 'nyxt/mode/history:history-forwards)
      keyscheme:vi-normal
      (list
       "g F" 'select-frame-new-buffer
       "g h" 'jump-to-heading
       "g H" 'jump-to-heading-buffers
       "y y" 'copy
       "p" 'paste
       ;; Debatable: means "insert after cursor" in Vi(m).
       "P" 'paste-from-clipboard-ring
       "d d" 'cut
       "u" 'undo
       "C-r" 'redo
       "+" 'zoom-page
       "z i" 'zoom-page
       "hyphen" 'unzoom-page
       "z o" 'unzoom-page
       "0" 'reset-page-zoom
       "z z" 'reset-page-zoom
       "h" 'scroll-left
       "l" 'scroll-right
       "k" 'scroll-up
       "j" 'scroll-down
       "g g" 'scroll-to-top
       "G" 'scroll-to-bottom
       "C-b" 'scroll-page-up
       "shift-space" 'scroll-page-up
       "pageup" 'scroll-page-up
       "C-f" 'scroll-page-down
       "space" 'scroll-page-down
       "pagedown" 'scroll-page-down
       "H" 'nyxt/mode/history:history-backwards
       "L" 'nyxt/mode/history:history-forwards)))))

(define-configuration document-buffer
  ((default-modes (cons 'document-mode %slot-value%))))

(export-always 'active-element-tag)
(defun active-element-tag (buffer)
  "The name of the active element in BUFFER."
  (ps-eval :buffer buffer (ps:@ (nyxt/ps:active-element document) tag-name)))

(export-always 'input-tag-p)
(-> input-tag-p ((or string null)) boolean)
(defun input-tag-p (tag)
  "Whether TAG is inputtable."
  (or (string= tag "INPUT")
      (string= tag "TEXTAREA")))

(define-command paste (buffer)
  "Paste from clipboard into active element."
  (ffi-buffer-paste buffer))

(define-class ring-source (prompter:source)
  ((prompter:name "Clipboard ring")
   (buffer :initarg :buffer :accessor buffer :initform nil)
   (ring :initarg :ring :accessor ring :initform nil)
   (prompter:filter-preprocessor #'prompter:filter-exact-matches)
   (prompter:constructor
    (lambda (source)
      (containers:container->list (ring source)))))
  (:export-class-name-p t)
  (:metaclass user-class)
  (:documentation "Source for previous clipboard contents.
Only includes the strings that were pasted/copied inside Nyxt."))

(define-command paste-from-clipboard-ring (buffer)
  "Show `*browser*' clipboard ring and paste selected entry into BUFFER."
  (ring-insert-clipboard (clipboard-ring *browser*))
  (prompt :prompt "Paste from ring"
          :sources (make-instance
                    'ring-source
                    :buffer buffer
                    :ring (clipboard-ring *browser*)
                    :actions-on-return
                    (lambda-command paste* (ring-items)
                      (ffi-buffer-paste buffer (first ring-items))))))

(define-command copy (buffer)
  "Copy selected text to clipboard."
  (ffi-buffer-copy buffer))

(define-command cut (buffer)
  "Cut the selected text in BUFFER."
  (ffi-buffer-cut buffer))

(define-command undo (buffer)
  "Undo the last editing action."
  (ffi-buffer-undo buffer))

(define-command redo (buffer)
  "Redo the last editing action."
  (ffi-buffer-redo buffer))

(define-command select-all (buffer)
  "Select all the text in the text field."
  (ffi-buffer-select-all buffer))

(define-internal-page show-url-qrcode (&key (url ""))
    (:title "*Buffer URL QR code*")
  "Display the QR code containing URL.
URL is a string."
  (unless (stringp url)
    (error "Expected a URL string, got ~s." url))
  (let ((png-bytes (when (plusp (length url))
                     (let ((stream (flex:make-in-memory-output-stream)))
                       (cl-qrencode:encode-png-stream url stream)
                       (flex:get-output-stream-sequence stream)))))
    (spinneret:with-html-string
      (:nstyle
        '(h1
          :margin "0")
        '(.url
          :max-width "80ch"
          :margin "17px 0 0"
          :font-size "17px"
          :line-height "24px"
          :overflow-wrap "anywhere")
        '(img
          :display "block"
          :width "222px"
          :height "auto"
          :margin-top "37px"
          :border-radius "7px"
          :image-rendering "pixelated"))
      (:h1 "QR code")
      (if png-bytes
          (progn
            (:p :class "url" url)
            (:img :src (str:concat "data:image/png;base64,"
                                   (cl-base64:usb8-array-to-base64-string png-bytes))
                  :alt url))
          (:p :class "url" "No URL to encode.")))))

(define-command-global show-url-qrcode (buffer)
  "Display the QR code containing the URL of BUFFER in a new page."
  (buffer-load-internal-page-focus 'show-url-qrcode :url (quri:render-uri (url buffer))))

(export-always 'get-url-source)
(-> get-url-source (t) (values string &optional))
(defun get-url-source (url)
  "Return the HTML source of the buffer open at URL."
  (let* ((url (url url))
         (buffer (find url (buffer-list) :test #'quri:uri= :key #'url)))
    (unless buffer
      (echo-warning "No buffer loaded URL: ~a" url)
      (return-from get-url-source (format nil "No buffer loaded URL: ~a" url)))
    (let ((dom (if (web-buffer-p buffer)
                   (when-let ((model (document-model buffer)))
                     (nyxt/dom:copy model))
                   (handler-case (plump:parse (ffi-buffer-get-document buffer))
                     (error () nil)))))
      (unless dom
        (return-from get-url-source
          (handler-case (or (ffi-buffer-get-document buffer) "")
            (error () ""))))
      (loop for e across (clss:select "[nyxt-identifier]" dom)
            do (plump:remove-attribute e "nyxt-identifier"))
      (map nil #'plump:remove-child (reverse (clss:select ".nyxt-hint" dom)))
      (handler-bind ((plump:invalid-xml-character #'abort))
        (plump:serialize dom nil)))))

(-> source-url (t) (values string &optional))
(defun source-url (url)
  "Return the page URL embedded in a `nyxt-source' URL.
The page URL is the text after the scheme colon, so its query is preserved."
  (let ((spec (if (stringp url) url (render-url url))))
    (if-let ((colon (position #\: spec)))
      (subseq spec (1+ colon))
      spec)))

(define-internal-scheme "nyxt-source"
    (lambda (url)
      (values (get-url-source (source-url url)) "text/plain")))

(define-command-global view-source (buffer &key (url (url buffer)))
  "View source of the URL (by default BUFFER's page) in a separate buffer."
  (make-buffer-focus :url (quri:make-uri :scheme "nyxt-source"
                                         :path (render-url (url url)))))

(define-command scroll-to-top (buffer &key (smooth-p (smooth-scrolling buffer)))
  "Scroll to the top of BUFFER."
  (ps-eval :buffer buffer
    (ps:chain window
              (scroll-by (ps:create top (- (ps:chain document document-element scroll-height))
                                    behavior (ps:lisp (if smooth-p "smooth" "instant")))))))

(define-command scroll-to-bottom (buffer &key (smooth-p (smooth-scrolling buffer)))
  "Scroll to the bottom of BUFFER."
  (ps-eval :buffer buffer
    (ps:chain window
              (scroll-by (ps:create top (ps:chain document document-element scroll-height)
                                    behavior (ps:lisp (if smooth-p "smooth" "instant")))))))

(define-command scroll-down (buffer &key (y-pixels (scroll-distance buffer))
                             (smooth-p (smooth-scrolling buffer)))
  "Scroll down BUFFER.
The amount scrolled is determined by the buffer's `scroll-distance'."
  (ps-eval :buffer buffer
    (ps:chain window
              (scroll-by (ps:create top (ps:lisp y-pixels)
                                    behavior (ps:lisp (if smooth-p "smooth" "instant")))))))

(define-command scroll-up (buffer &key (y-pixels (scroll-distance buffer))
                           (smooth-p (smooth-scrolling buffer)))
  "Scroll up BUFFER.
The amount scrolled is determined by the buffer's `scroll-distance'."
  (ps-eval :buffer buffer
    (ps:chain window
              (scroll-by (ps:create top (ps:lisp (- y-pixels))
                                    behavior (ps:lisp (if smooth-p "smooth" "instant")))))))

(define-command scroll-left (buffer &key (x-pixels (horizontal-scroll-distance buffer))
                             (smooth-p (smooth-scrolling buffer)))
  "Scroll left BUFFER.
The amount scrolled is determined by the buffer's `horizontal-scroll-distance'."
  (ps-eval :buffer buffer
    (ps:chain window
              (scroll-by (ps:create left (ps:lisp (- x-pixels))
                                    behavior (ps:lisp (if smooth-p "smooth" "instant")))))))

(define-command scroll-right (buffer &key (x-pixels (horizontal-scroll-distance buffer))
                              (smooth-p (smooth-scrolling buffer)))
  "Scroll right BUFFER.
The amount scrolled is determined by the buffer's `horizontal-scroll-distance'."
  (ps-eval :buffer buffer
    (ps:chain window
              (scroll-by (ps:create left (ps:lisp x-pixels)
                                    behavior (ps:lisp (if smooth-p "smooth" "instant")))))))

(define-command scroll-page-down (buffer)
  "Scroll down by one page height."
  (ps-eval :buffer buffer
    (ps:chain window (scroll-by 0 (* (ps:lisp (page-scroll-ratio buffer))
                                     (ps:@ window inner-height))))))

(define-command scroll-page-up (buffer)
  "Scroll up by one page height."
  (ps-eval :buffer buffer
    (ps:chain window (scroll-by 0 (- (* (ps:lisp (page-scroll-ratio buffer))
                                        (ps:@ window inner-height)))))))

(define-command zoom-page (buffer)
  "Zoom in BUFFER."
  (setf (ffi-buffer-zoom-ratio buffer)
        (+ (ffi-buffer-zoom-ratio buffer)
           (zoom-ratio-step buffer))))

(define-command unzoom-page (buffer)
  "Zoom out BUFFER."
  (setf (ffi-buffer-zoom-ratio buffer)
        (- (ffi-buffer-zoom-ratio buffer)
           (zoom-ratio-step buffer))))

(define-command reset-page-zoom (buffer)
  "Reset BUFFER zoom to 0."
  (setf (ffi-buffer-zoom-ratio buffer) 0.0))

(define-class heading ()
  ((inner-text "" :documentation "The inner text of the heading within the document.")
   (element nil :documentation "The header-representing element of `document-model'.")
   (buffer :documentation "The buffer to which this heading belongs.")
   (keywords :documentation "Keywords associated with this heading.")
   (scroll-position :documentation "The scroll position of the heading."))
  (:documentation "A heading representation with all the attached metadata.
The inner-text must not be modified, so that we can jump to the anchor of the same name."))

(defmethod title ((heading heading))
  (subseq (inner-text heading) 0 (position #\[ (inner-text heading))))

(-> parent-node (plump:node) (or null plump:node))
(defun parent-node (node)
  (when (plump:child-node-p node)
    (plump:parent node)))

(-> node-after (plump:node) (or null plump:node))
(defun node-after (node)
  "Return the next sibling of NODE, or of the nearest ancestor that has one."
  (loop for current = node then (parent-node current)
        while (parent-node current)
        for sibling = (plump:next-sibling current)
        when sibling
          return sibling))

(-> skipped-element-p (plump:node) boolean)
(defun skipped-element-p (node)
  (and (plump:element-p node)
       (not (null (member (plump:tag-name node)
                          '("script" "style" "noscript" "template" "svg")
                          :test #'string-equal)))))

(-> next-document-node (plump:node) (or null plump:node))
(defun next-document-node (node)
  "Return the next node in document order after NODE.
Children of script, style, and similar elements are not visited."
  (or (and (plump:nesting-node-p node)
           (not (skipped-element-p node))
           (plump:first-child node))
      (node-after node)))

(-> heading-section-text (plump:element (or null plump:element)) string)
(defun heading-section-text (heading next-heading)
  "Return the text between HEADING and NEXT-HEADING.
The walk stops at NEXT-HEADING and skips script, style, and similar elements.
NEXT-HEADING may be NIL, in which case the text runs to the end of the document."
  (str:collapse-whitespaces
   (str:trim
    (with-output-to-string (stream)
      (loop for node = (node-after heading) then (next-document-node node)
            while (and node (not (eq node next-heading)))
            when (plump:text-node-p node)
              do (write-string (plump:text node) stream)
                 (write-char #\Space stream))))))

(-> heading-keyword-lists (list) list)
(defun heading-keyword-lists (elements)
  "Return a keyword alist for each heading in ELEMENTS.
Keywords come from the text that follows that heading and stop at the next
heading. They are scored across ELEMENTS, so a term that appears under every
heading sinks."
  (analysis:extract-keywords
   (loop for (heading . rest) on elements
         collect (heading-section-text heading (first rest)))
   :limit 5))

(defun get-headings (&key buffer)
  (when-let ((dom (and buffer (document-model buffer))))
    (let ((elements (coerce (clss:ordered-select "h1, h2, h3, h4, h5, h6" dom)
                            'list)))
      (ps-labels :buffer buffer
        ((heading-scroll-position
          :buffer buffer (element)
          (let ((id (ps:lisp (nyxt/dom:get-nyxt-id element))))
            (if id
                (let ((node (nyxt/ps:rqs-nyxt-id document id)))
                  (if node
                      (ps:@ (ps:chain node (get-bounding-client-rect)) y)
                      0))
                0))))
        (loop for element in elements
              for keywords in (heading-keyword-lists elements)
              collect (make-instance 'heading
                                     :inner-text (plump:text element)
                                     :element element
                                     :buffer buffer
                                     :keywords keywords
                                     :scroll-position (heading-scroll-position element)))))))

(defun current-heading (buffer)
  (when-let* ((scroll-position (document-scroll-position buffer))
              (vertical-scroll-position (second scroll-position))
              (headings (get-headings :buffer buffer)))
    (first (sort headings
                 (lambda (h1 h2)
                   (< (abs (- (scroll-position h1) vertical-scroll-position))
                      (abs (- (scroll-position h2) vertical-scroll-position))))))))

(defun scroll-page-to-heading (heading)
  (set-current-buffer (buffer heading) :focus nil)
  (nyxt/dom:scroll-to-element (buffer heading) (element heading)))

(define-class heading-source (prompter:source)
  ((prompter:name "Headings")
   (buffer :accessor buffer :initarg :buffer)
   (prompter:filter-preprocessor #'prompter:filter-exact-matches)
   (prompter:actions-on-current-suggestion-enabled-p t)
   (prompter:actions-on-current-suggestion
    (lambda-command scroll-page-to-heading* (heading)
      "Scroll to heading."
      (scroll-page-to-heading heading)))
   (prompter:constructor (lambda (source)
                           (get-headings :buffer (buffer source))))
   (prompter:actions-on-return (lambda-unmapped-command scroll-page-to-heading))))

(defmethod prompter:object-attributes ((heading heading) (source heading-source))
  (declare (ignore source))
  `(("Title" ,(format nil "~a ~a"
                      (make-string (typecase (element heading)
                                     (nyxt/dom:h1-element 1)
                                     (nyxt/dom:h2-element 2)
                                     (nyxt/dom:h3-element 3)
                                     (nyxt/dom:h4-element 4)
                                     (nyxt/dom:h5-element 5)
                                     (nyxt/dom:h6-element 6)
                                     (t 0))
                                   :initial-element #\*)
                      (title heading)))
    ("Keywords" ,(format nil "~:{~a~^ ~}" (keywords heading)))))

(define-command jump-to-heading (buffer)
  "Jump to a particular heading, of type h1, h2, h3, h4, h5, or h6."
  (prompt :prompt "Jump to heading"
          :sources (make-instance 'heading-source :buffer buffer)))

(define-command jump-to-heading-buffers (buffer)
  "Jump to a heading (H1 to H6) among a set of buffers."
  (let ((buffers (prompt
                  :prompt "Select headings from buffers"
                  :sources (make-instance 'buffer-source
                                          :buffer buffer
                                          :enable-marks-p t
                                          :actions-on-return #'identity))))
    (prompt
     :prompt "Jump to heading"
     :sources (loop for buffer in buffers
                    collect (make-instance
                             'heading-source
                             :name (format nil "Headings: ~a" (title buffer))
                             :buffer buffer)))))

(export-always 'print-buffer)
(define-command print-buffer (buffer)
  "Print BUFFER."
  (ps-eval :buffer buffer (print)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Frame selection engine:

(define-class html-element ()
  ((body "")))

(define-class link (html-element)
  ((url "")))

(define-class image (html-element)
  ((alt "" :documentation "Alternative text for the image.")
   (url "")))

(defun frame-element-select (buffer)
  "Install a drag box in BUFFER. Drag draws it, drags inside move it, and edge drags resize it."
  (let ((overlay-style (theme:themed-css (theme *browser*)
                         `("#nyxt-overlay"
                           :position "fixed"
                           :top "0"
                           :left "0"
                           :right "0"
                           :bottom "0"
                           :opacity 0.00
                           :background ,theme:on-background-color
                           :cursor "crosshair"
                           :user-select "none"
                           :touch-action "none"
                           :z-index #.(1- (expt 2 31)))))
        (selection-rectangle-style (theme:themed-css (theme *browser*)
                                     `("#nyxt-rectangle-selection"
                                       :position "absolute"
                                       :top "0"
                                       :left "0"
                                       :width "0"
                                       :height "0"
                                       :margin "0"
                                       :box-sizing "border-box"
                                       :border "1px solid"
                                       :border-color ,theme:action-color
                                       :border-radius "4px"
                                       :background-color
                                       ,(let ((rgb (cl-colors-ng:as-rgb theme:action-color)))
                                          (format nil "rgb(~d ~d ~d / 0.18)"
                                                  (round (* 255 (cl-colors-ng:rgb-red rgb)))
                                                  (round (* 255 (cl-colors-ng:rgb-green rgb)))
                                                  (round (* 255 (cl-colors-ng:rgb-blue rgb)))))
                                       :box-shadow "0 0 0 0.5px rgba(0, 0, 0, 0.12)"
                                       :pointer-events "none"
                                       :z-index ,(1- (expt 2 30)))))
        (handle-style (theme:themed-css (theme *browser*)
                        `(".nyxt-frame-handle"
                          :position "absolute"
                          :width "8px"
                          :height "8px"
                          :margin-left "-4px"
                          :margin-top "-4px"
                          :box-sizing "border-box"
                          :background-color "#ffffff"
                          :border "1px solid"
                          :border-color ,theme:action-color
                          :border-radius "1px"
                          :box-shadow "0 0 0 0.5px rgba(0, 0, 0, 0.16)"
                          :pointer-events "none"
                          :z-index ,(expt 2 30)))))
    (ps-labels :buffer buffer :async t
      ((add-overlay
        (overlay-style selection-rectangle-style handle-style)
        "Add a drag box to the page."
        (setf (ps:@ window nyxt-frame-selection)
              (ps:create x1 0 y1 0 x2 0 y2 0
                         ready nil
                         dragging nil
                         ended 0
                         mode ""
                         ox 0 oy 0
                         sx1 0 sy1 0 sx2 0 sy2 0))
        (defun frame-box ()
          (ps:@ window nyxt-frame-selection))
        (defun add-stylesheet ()
          (unless (nyxt/ps:qs document "#nyxt-stylesheet")
            (ps:let ((style-element (ps:chain document (create-element "style"))))
              (setf (ps:@ style-element id) "nyxt-stylesheet")
              (ps:chain document head (append-child style-element)))))
        (defun add-style (style)
          (ps:let ((style-element (nyxt/ps:qs document "#nyxt-stylesheet")))
            (ps:chain style-element sheet (insert-rule style 0))))
        (defun remove-existing ()
          (dolist (id (list "nyxt-overlay" "nyxt-rectangle-selection"))
            (ps:let ((element (nyxt/ps:qs document (+ "#" id))))
              (when element
                (when (ps:@ element nyxt-resize-observer)
                  (ps:chain element nyxt-resize-observer (disconnect)))
                (ps:chain element (remove)))))
          (ps:dolist (handle (nyxt/ps:qsa document ".nyxt-frame-handle"))
            (ps:chain handle (remove))))
        (defun add-overlay ()
          (ps:let ((element (ps:chain document (create-element "div"))))
            (add-style (ps:lisp overlay-style))
            (setf (ps:@ element id) "nyxt-overlay")
            (ps:chain document body (append-child element))))
        (defun add-selection-rectangle ()
          (ps:let ((element (ps:chain document (create-element "div"))))
            (add-style (ps:lisp selection-rectangle-style))
            (setf (ps:@ element id) "nyxt-rectangle-selection")
            (ps:chain document body (append-child element))))
        (defun add-handles ()
          (add-style (ps:lisp handle-style))
          (dolist (name (list "nw" "n" "ne" "e" "se" "s" "sw" "w"))
            (ps:let ((element (ps:chain document (create-element "div"))))
              (setf (ps:@ element id) (+ "nyxt-frame-" name))
              (setf (ps:@ element class-name) "nyxt-frame-handle")
              (setf (ps:@ element style display) "none")
              (ps:chain document body (append-child element)))))
        (defun normalize ()
          (ps:let* ((frame (frame-box))
                    (left (ps:chain |Math| (min (ps:@ frame x1) (ps:@ frame x2))))
                    (right (ps:chain |Math| (max (ps:@ frame x1) (ps:@ frame x2))))
                    (top (ps:chain |Math| (min (ps:@ frame y1) (ps:@ frame y2))))
                    (bottom (ps:chain |Math| (max (ps:@ frame y1) (ps:@ frame y2)))))
            (setf (ps:@ frame x1) left
                  (ps:@ frame x2) right
                  (ps:@ frame y1) top
                  (ps:@ frame y2) bottom)))
        (defun place-handles (origin-x origin-y)
          (ps:let* ((frame (frame-box))
                    (x1 (- (ps:@ frame x1) origin-x))
                    (y1 (- (ps:@ frame y1) origin-y))
                    (x2 (- (ps:@ frame x2) origin-x))
                    (y2 (- (ps:@ frame y2) origin-y))
                    (mx (/ (+ x1 x2) 2))
                    (my (/ (+ y1 y2) 2))
                    (show (if (and (> (- x2 x1) 0) (> (- y2 y1) 0))
                              "block"
                              "none"))
                    (points (list (list "nw" x1 y1)
                                  (list "n" mx y1)
                                  (list "ne" x2 y1)
                                  (list "e" x2 my)
                                  (list "se" x2 y2)
                                  (list "s" mx y2)
                                  (list "sw" x1 y2)
                                  (list "w" x1 my))))
            (dolist (point points)
              (ps:let ((handle (nyxt/ps:qs document (+ "#nyxt-frame-" (elt point 0)))))
                (setf (ps:@ handle style left) (+ (elt point 1) "px"))
                (setf (ps:@ handle style top) (+ (elt point 2) "px"))
                (setf (ps:@ handle style display) show)))))
        (defun update-selection-rectangle ()
          (normalize)
          (ps:let ((frame (frame-box))
                   (element (nyxt/ps:qs document "#nyxt-rectangle-selection")))
            (when element
              (setf (ps:@ element style left) "0px")
              (setf (ps:@ element style top) "0px")
              (ps:let* ((origin (ps:chain element (get-bounding-client-rect)))
                        (origin-x (+ (ps:@ origin left) (ps:@ window |pageXOffset|)))
                        (origin-y (+ (ps:@ origin top) (ps:@ window |pageYOffset|))))
                (setf (ps:@ element style left) (+ (- (ps:@ frame x1) origin-x) "px"))
                (setf (ps:@ element style top) (+ (- (ps:@ frame y1) origin-y) "px"))
                (setf (ps:@ element style width)
                      (+ (- (ps:@ frame x2) (ps:@ frame x1)) "px"))
                (setf (ps:@ element style height)
                      (+ (- (ps:@ frame y2) (ps:@ frame y1)) "px"))
                (place-handles origin-x origin-y)))))
        (defun zone (x y)
          (ps:let* ((frame (frame-box))
                    (pad 12)
                    (left (ps:@ frame x1))
                    (right (ps:@ frame x2))
                    (top (ps:@ frame y1))
                    (bottom (ps:@ frame y2)))
            (if (not (ps:@ frame ready))
                "draw"
                (ps:let ((near-left (<= (ps:chain |Math| (abs (- x left))) pad))
                         (near-right (<= (ps:chain |Math| (abs (- x right))) pad))
                         (near-top (<= (ps:chain |Math| (abs (- y top))) pad))
                         (near-bottom (<= (ps:chain |Math| (abs (- y bottom))) pad))
                         (in-x (and (>= x (- left pad)) (<= x (+ right pad))))
                         (in-y (and (>= y (- top pad)) (<= y (+ bottom pad)))))
                  (cond
                    ((and near-top near-left) "nw")
                    ((and near-top near-right) "ne")
                    ((and near-bottom near-left) "sw")
                    ((and near-bottom near-right) "se")
                    ((and near-top in-x) "n")
                    ((and near-bottom in-x) "s")
                    ((and near-left in-y) "w")
                    ((and near-right in-y) "e")
                    ((and (>= x left) (<= x right) (>= y top) (<= y bottom)) "move")
                    (t "draw"))))))
        (defun set-cursor (mode)
          (ps:let ((overlay (nyxt/ps:qs document "#nyxt-overlay")))
            (when overlay
              (setf (ps:@ overlay style cursor)
                    (cond
                      ((or (equal mode "nw") (equal mode "se")) "nwse-resize")
                      ((or (equal mode "ne") (equal mode "sw")) "nesw-resize")
                      ((or (equal mode "n") (equal mode "s")) "ns-resize")
                      ((or (equal mode "e") (equal mode "w")) "ew-resize")
                      ((equal mode "move") "move")
                      (t "crosshair"))))))
        (defun begin (x y mode)
          (ps:let ((frame (frame-box)))
            (setf (ps:@ frame ox) x
                  (ps:@ frame oy) y
                  (ps:@ frame sx1) (ps:@ frame x1)
                  (ps:@ frame sy1) (ps:@ frame y1)
                  (ps:@ frame sx2) (ps:@ frame x2)
                  (ps:@ frame sy2) (ps:@ frame y2)
                  (ps:@ frame mode) mode
                  (ps:@ frame dragging) t
                  (ps:@ frame ready) t)
            (when (equal mode "draw")
              (setf (ps:@ frame x1) x
                    (ps:@ frame y1) y
                    (ps:@ frame x2) x
                    (ps:@ frame y2) y))
            (update-selection-rectangle)
            (set-cursor mode)))
        (defun apply-drag (x y)
          (ps:let* ((frame (frame-box))
                    (dx (- x (ps:@ frame ox)))
                    (dy (- y (ps:@ frame oy)))
                    (mode (ps:@ frame mode)))
            (cond
              ((equal mode "move")
               (setf (ps:@ frame x1) (+ (ps:@ frame sx1) dx)
                     (ps:@ frame y1) (+ (ps:@ frame sy1) dy)
                     (ps:@ frame x2) (+ (ps:@ frame sx2) dx)
                     (ps:@ frame y2) (+ (ps:@ frame sy2) dy)))
              ((equal mode "draw")
               (setf (ps:@ frame x1) (ps:@ frame ox)
                     (ps:@ frame y1) (ps:@ frame oy)
                     (ps:@ frame x2) x
                     (ps:@ frame y2) y)
               (normalize))
              (t
               (setf (ps:@ frame x1) (ps:@ frame sx1)
                     (ps:@ frame y1) (ps:@ frame sy1)
                     (ps:@ frame x2) (ps:@ frame sx2)
                     (ps:@ frame y2) (ps:@ frame sy2))
               (when (or (equal mode "n") (equal mode "nw") (equal mode "ne"))
                 (setf (ps:@ frame y1) (+ (ps:@ frame sy1) dy)))
               (when (or (equal mode "s") (equal mode "sw") (equal mode "se"))
                 (setf (ps:@ frame y2) (+ (ps:@ frame sy2) dy)))
               (when (or (equal mode "w") (equal mode "nw") (equal mode "sw"))
                 (setf (ps:@ frame x1) (+ (ps:@ frame sx1) dx)))
               (when (or (equal mode "e") (equal mode "ne") (equal mode "se"))
                 (setf (ps:@ frame x2) (+ (ps:@ frame sx2) dx)))
               (normalize)))))
        (defun finish (e)
          (ps:let ((frame (frame-box))
                   (overlay (nyxt/ps:qs document "#nyxt-overlay")))
            (when (and frame (ps:@ frame dragging))
              (ps:chain e (prevent-default))
              (apply-drag (ps:@ e |pageX|) (ps:@ e |pageY|))
              (update-selection-rectangle)
              (setf (ps:@ frame dragging) nil)
              (setf (ps:@ frame ended) (1+ (ps:@ frame ended)))
              (set-cursor (zone (ps:@ e |pageX|) (ps:@ e |pageY|))))
            (when (and overlay
                       (ps:chain overlay (has-pointer-capture (ps:@ e pointer-id))))
              (ps:chain overlay (release-pointer-capture (ps:@ e pointer-id))))))
        (defun add-listeners ()
          (ps:let ((overlay (nyxt/ps:qs document "#nyxt-overlay")))
            (ps:chain overlay (add-event-listener
                               "pointerdown"
                               (lambda (e)
                                 (when (= (ps:@ e button) 0)
                                   (ps:chain e (prevent-default))
                                   (ps:chain e (stop-propagation))
                                   (ps:chain overlay (set-pointer-capture (ps:@ e pointer-id)))
                                   (begin (ps:@ e |pageX|)
                                          (ps:@ e |pageY|)
                                          (zone (ps:@ e |pageX|) (ps:@ e |pageY|)))))))
            (ps:chain overlay (add-event-listener
                               "pointermove"
                               (lambda (e)
                                 (ps:let ((frame (frame-box)))
                                   (if (and frame (ps:@ frame dragging))
                                       (progn
                                         (ps:chain e (prevent-default))
                                         (apply-drag (ps:@ e |pageX|) (ps:@ e |pageY|))
                                         (update-selection-rectangle))
                                       (set-cursor (zone (ps:@ e |pageX|)
                                                         (ps:@ e |pageY|))))))))
            (ps:chain overlay (add-event-listener "pointerup" (lambda (e) (finish e))))
            (ps:chain overlay (add-event-listener "pointercancel"
                                                   (lambda (e) (finish e))))
            (ps:chain overlay (add-event-listener
                               "wheel"
                               (lambda (e)
                                 (ps:chain window (scroll-by (ps:@ e delta-x) (ps:@ e delta-y)))
                                 (ps:chain e (prevent-default)))
                               (ps:create :passive nil)))
            (when (ps:@ window |ResizeObserver|)
              (ps:let ((observer (ps:new (|ResizeObserver|
                                          (lambda ()
                                            (ps:let ((frame (frame-box)))
                                              (when (and frame (ps:@ frame ready))
                                                (update-selection-rectangle))))))))
                (ps:chain observer (observe overlay))
                (setf (ps:@ overlay nyxt-resize-observer) observer)))))
        (remove-existing)
        (add-stylesheet)
        (add-overlay)
        (add-selection-rectangle)
        (add-handles)
        (add-listeners)))
      (add-overlay overlay-style selection-rectangle-style handle-style))))

(defun frame-element-get-selection (buffer)
  "Get the links inside the drag box in BUFFER."
  (ps-labels :buffer buffer
    ((get-selection
      ()
      (ps:let ((frame (ps:@ window nyxt-frame-selection)))
        (defun element-in-selection-p (frame element)
          "Determine if a element is bounded within a selection."
          (ps:let* ((element-rect (ps:chain element (get-bounding-client-rect)))
                    (offset-x (ps:chain window |pageXOffset|))
                    (offset-y (ps:chain window |pageYOffset|))
                    (element-left (+ (ps:chain element-rect left) offset-x))
                    (element-right (+ (ps:chain element-rect right) offset-x))
                    (element-top (+ (ps:chain element-rect top) offset-y))
                    (element-bottom (+ (ps:chain element-rect bottom) offset-y)))
            (and (<= element-left (ps:@ frame x2))
                 (>= element-right (ps:@ frame x1))
                 (<= element-top (ps:@ frame y2))
                 (>= element-bottom (ps:@ frame y1)))))
        (defun object-create (element)
          (cond ((equal "A" (ps:@ element tag-name))
                 (ps:create "type" "link"
                            "href" (ps:@ element href)
                            "body" (ps:@ element |innerHTML|)))
                ((equal "IMG" (ps:@ element tag-name))
                 (ps:create "type" "img"
                            "src" (ps:@ element src)
                            "alt" (ps:@ element alt)))))
        (defun collect-selection (elements frame)
          "Collect elements within a selection"
          (loop for element in elements
                when (element-in-selection-p frame element)
                  collect (object-create element)))
        (when (and frame (ps:@ frame ready))
          (collect-selection (nyxt/ps:qsa document (list "a")) frame)))))
    (loop for element in (get-selection)
          collect (str:string-case (cdr (assoc :type element))
                    ("link"
                     (make-instance 'link
                                    :url (cdr (assoc :href element))
                                    :body (cdr (assoc :body element))))
                    ("img"
                     (make-instance 'image
                                    :url (cdr (assoc :src element))
                                    :alt (cdr (assoc :alt element))))))))

(define-parenscript frame-element-state (buffer)
  "Return whether the drag box is ready and whether a drag is in progress."
  (ps:let ((frame (ps:@ window nyxt-frame-selection)))
    (when frame
      (ps:create :dragging (ps:@ frame dragging)
                 :ready (ps:@ frame ready)
                 :ended (ps:@ frame ended)))))

(defun frame-element-clear (buffer)
  "Clear the selection frame created by the user in BUFFER."
  (ps-eval :buffer buffer
    (ps:let ((rectangle (nyxt/ps:qs document "#nyxt-rectangle-selection"))
             (overlay (nyxt/ps:qs document "#nyxt-overlay")))
      (when rectangle
        (ps:chain rectangle (remove)))
      (when overlay
        (when (ps:@ overlay nyxt-resize-observer)
          (ps:chain overlay nyxt-resize-observer (disconnect)))
        (ps:chain overlay (remove))))
    (ps:dolist (handle (nyxt/ps:qsa document ".nyxt-frame-handle"))
      (ps:chain handle (remove)))
    (setf (ps:@ window nyxt-frame-selection) nil)))

(defun frame-source-selection (buffer)
  (remove-duplicates (mapcar #'url (frame-element-get-selection buffer))
                     :test #'equal))

(-> frame-prompt (prompter:source window) (maybe prompt-buffer))
(defun frame-prompt (source window)
  "Return WINDOW's prompt when it is showing SOURCE."
  (when-let ((prompt (first (nyxt::active-prompt-buffers window))))
    (when (find source (prompter:sources prompt))
      prompt)))

(-> activate-frame-prompt (prompt-buffer) t)
(defun activate-frame-prompt (prompt)
  "Focus PROMPT and mark it as the buffer with the keyboard."
  (ffi-within-renderer-thread (lambda () (ffi-focus-buffer prompt)))
  (indicate-prompt-buffer-focus prompt t))

(-> replace-frame-suggestions (prompter:source list) t)
(defun replace-frame-suggestions (source urls)
  "Replace SOURCE's suggestions with URLS, dropping marks that left the box."
  (let ((wrapped (prompter:ensure-suggestions-list source urls)))
    (setf (slot-value source 'prompter::marks)
          (remove-if-not (lambda (mark)
                           (member mark urls :test #'equalp))
                         (prompter:marks source)))
    (bt:with-lock-held ((slot-value source 'prompter::initial-suggestions-lock))
      (setf (slot-value source 'prompter::initial-suggestions) wrapped))))

(-> watch-frame-selection (prompter:source buffer window) t)
(defun watch-frame-selection (source buffer window)
  "Update SOURCE as the drag box changes, and refocus its prompt when a drag ends."
  (let ((browser *browser*))
    (run-thread "frame-selection"
      (let ((*browser* browser)
            (seen-p nil)
            (misses 0)
            (last-urls :none)
            (last-ended 0))
        (loop
          (sleep 0.12)
          (unless (slot-value source 'alive-p)
            (return))
          (let ((prompt (frame-prompt source window)))
            (cond
              ((and prompt (not seen-p))
               (setf seen-p t)
               (sleep 0.25))
              ((not prompt)
               (when (or seen-p (> (incf misses) 50))
                 (return)))
              (t
               (handler-case
                   (let* ((state (frame-element-state buffer))
                          (ready (and state (cdr (assoc :ready state))))
                          (ended (or (and state (cdr (assoc :ended state))) 0))
                          (urls (when ready
                                  (frame-source-selection buffer))))
                     (when (and ready (not (equal urls last-urls)))
                       (setf last-urls urls)
                       (replace-frame-suggestions source urls)
                       (prompter:refresh prompt)
                       (prompt-render-suggestions prompt))
                     (unless (eql ended last-ended)
                       (setf last-ended ended)
                       (when (plusp ended)
                         (activate-frame-prompt prompt))))
                 (error ()
                   nil))))))))))

(define-class frame-source (prompter:source)
  ((prompter:name "Selection Frame")
   (buffer
    nil
    :type (maybe buffer)
    :documentation "Page whose links the drag box selects.")
   (alive-p
    t
    :type boolean
    :documentation "Whether the drag box is still updating this source.")
   (prompter:constructor
    (lambda (source)
      (let ((buffer (buffer source))
            (window (window (buffer source))))
        (frame-element-select buffer)
        (when window
          (watch-frame-selection source buffer window)))
      nil))
   (prompter:destructor
    (lambda (prompter source)
      (declare (ignore prompter))
      (setf (slot-value source 'alive-p) nil)))))

(define-command select-frame-new-buffer (buffer)
  "Draw a box and open its links in new buffers. Drag to draw, move, or resize."
  (prompt :prompt "Drag a box around the links to open"
          :sources (make-instance
                    'frame-source
                    :buffer buffer
                    :enable-marks-p t
                    :actions-on-return (lambda-command open-new-buffers (urls)
                                         (mapcar (lambda (i) (make-buffer :url (quri:uri i)))
                                                 urls)))
          :after-destructor (lambda ()
                              (frame-element-clear buffer))))

(pushnew 'document-mode nyxt::%default-modes)
