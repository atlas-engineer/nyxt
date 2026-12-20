;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(nyxt:define-package :nyxt/mode/style
  (:documentation "Package for `style-mode', a customizable document styling
facility.
It also hosts the submode `dark-mode'."))
(in-package :nyxt/mode/style)

(define-mode style-mode ()
  "A mode for styling documents.
Style can be set by one of the `style', `style-file' or `style-url' slots."
  ((visible-in-status-p nil)
   (style-file
    nil
    :type (or null string pathname)
    :documentation "Local CSS file.
If supplied, sets `style' to the content of the file.
Otherwise, looks for CSS in `style-url'.")
   (style
    nil
    :type (or null string)
    :documentation "Style as a CSS string.
If nil, look for CSS in `style-file' or `style-url'.")))

(defmethod enable ((mode style-mode) &key)
  (unless (style mode)
    (setf (style mode)
          (ignore-errors
           (uiop:read-file-string
            (style-file mode)))))
  (apply-style mode))

(defmethod apply-style ((mode style-mode))
  (when (style mode)
    (nyxt::html-set-style (style mode) (buffer mode))))

(defmethod nyxt:on-signal-load-finished ((mode style-mode) url title)
  (declare (ignore url title))
  (apply-style mode))

(define-mode dark-mode (style-mode)
  "A `style-mode' that darkens documents.
The page is first asked for its own dark theme. A page that is still light is
darkened while keeping hue, photographs, and regions that are already dark.
Disabling the mode restores the page."
  ((visible-in-status-p nil)))

(defmethod apply-style ((mode dark-mode))
  (if (style mode)
      (nyxt::html-set-style (style mode) (buffer mode))
      (setf (ffi-buffer-dark-mode-enabled-p (buffer mode)) t)))

(defmethod disable ((mode dark-mode) &key)
  (unless (style mode)
    (setf (ffi-buffer-dark-mode-enabled-p (buffer mode)) nil)))

(defmethod nyxt:on-signal-load-started ((mode dark-mode) url)
  (declare (ignore url))
  (unless (style mode)
    (setf (ffi-buffer-dark-mode-enabled-p (buffer mode)) t)))

(-> dark-canvas-color (t) string)
(defun dark-canvas-color (enabled-p)
  "Return the canvas color used while dark mode is ENABLED-P."
  (if enabled-p
      "#222222"
      (if (and *browser* (theme *browser*))
          (theme:background-color (theme *browser*))
          "#ffffff")))

(-> inject-page-dark-mode (buffer) t)
(defun inject-page-dark-mode (buffer)
  "Darken BUFFER with a page script when the renderer cannot darken at paint time."
  (ps-eval :buffer buffer
    (defun nyxt-dark-parse (value)
      (when value
        (let ((match (ps:chain value (match (ps:regex "/rgba?\\((\\d+),\\s*(\\d+),\\s*(\\d+)(?:,\\s*([0-9.]+))?\\)/")))))
          (when match
            (ps:create r (parse-int (ps:aref match 1) 10)
                       g (parse-int (ps:aref match 2) 10)
                       b (parse-int (ps:aref match 3) 10)
                       a (if (ps:aref match 4) (parse-float (ps:aref match 4)) 1))))))
    (defun nyxt-dark-channel (value)
      (setf value (/ value 255))
      (if (<= value 0.03928)
          (/ value 12.92)
          (expt (/ (+ value 0.055) 1.055) 2.4)))
    (defun nyxt-dark-luminance (color)
      (+ (* 0.2126 (nyxt-dark-channel (ps:@ color r)))
         (* 0.7152 (nyxt-dark-channel (ps:@ color g)))
         (* 0.0722 (nyxt-dark-channel (ps:@ color b)))))
    (defun nyxt-dark-rgb-to-hsl (color)
      (let* ((r (/ (ps:@ color r) 255))
             (g (/ (ps:@ color g) 255))
             (b (/ (ps:@ color b) 255))
             (max (max r g b))
             (min (min r g b))
             (light (/ (+ max min) 2))
             (hue 0)
             (sat 0)
             (delta (- max min)))
        (unless (= delta 0)
          (setf sat (if (> light 0.5)
                        (/ delta (- 2 max min))
                        (/ delta (+ max min))))
          (setf hue (* 60 (cond ((= max r) (+ (/ (- g b) delta) (if (< g b) 6 0)))
                                ((= max g) (+ (/ (- b r) delta) 2))
                                (t (+ (/ (- r g) delta) 4))))))
        (ps:create h hue s sat l light a (ps:@ color a))))
    (defun nyxt-dark-hue-to-rgb (p q tt)
      (when (< tt 0) (incf tt 1))
      (when (> tt 1) (decf tt 1))
      (cond ((< tt (/ 1 6)) (+ p (* (- q p) 6 tt)))
            ((< tt (/ 1 2)) q)
            ((< tt (/ 2 3)) (+ p (* (- q p) (- (/ 2 3) tt) 6)))
            (t p)))
    (defun nyxt-dark-hsl-to-css (color)
      (let ((h (/ (ps:@ color h) 360))
            (s (ps:@ color s))
            (l (ps:@ color l))
            (a (ps:@ color a)))
        (if (= s 0)
            (let ((v (round (* l 255))))
              (+ "rgb(" v ", " v ", " v ")"))
            (let* ((q (if (< l 0.5) (* l (+ 1 s)) (- (+ l s) (* l s))))
                   (p (- (* 2 l) q))
                   (r (round (* 255 (nyxt-dark-hue-to-rgb p q (+ h (/ 1 3))))))
                   (g (round (* 255 (nyxt-dark-hue-to-rgb p q h))))
                   (b (round (* 255 (nyxt-dark-hue-to-rgb p q (- h (/ 1 3)))))))
              (if (< a 1)
                  (+ "rgba(" r ", " g ", " b ", " a ")")
                  (+ "rgb(" r ", " g ", " b ")"))))))
    (defun nyxt-dark-map-background (color)
      (let ((hsl (nyxt-dark-rgb-to-hsl color)))
        (when (> (nyxt-dark-luminance color) 0.4)
          (setf (ps:@ hsl l) (+ 0.12 (* 0.22 (- 1 (ps:@ hsl l)))))
          (nyxt-dark-hsl-to-css hsl))))
    (defun nyxt-dark-map-foreground (color)
      (let ((hsl (nyxt-dark-rgb-to-hsl color)))
        (when (< (nyxt-dark-luminance color) 0.45)
          (setf (ps:@ hsl l) (max 0.78 (ps:@ hsl l)))
          (nyxt-dark-hsl-to-css hsl))))
    (defun nyxt-dark-skip-p (element)
      (let ((tag (ps:@ element tag-name)))
        (or (not tag)
            (ps:chain -array (from (array "IMG" "VIDEO" "CANVAS" "PICTURE" "SVG"
                                          "IFRAME" "SCRIPT" "STYLE" "LINK" "META"
                                          "NOSCRIPT" "BR" "WBR"))
                      (includes tag))
            (ps:chain element (closest "svg")))))
    (defun nyxt-dark-paint (element)
      (unless (or (nyxt-dark-skip-p element)
                  (ps:@ element dataset nyxt-dark-painted))
        (let* ((style (ps:chain window (get-computed-style element)))
               (background (nyxt-dark-parse (ps:@ style background-color)))
               (foreground (nyxt-dark-parse (ps:@ style color)))
               (next-background (and background
                                     (> (ps:@ background a) 0.05)
                                     (nyxt-dark-map-background background)))
               (next-foreground (and foreground
                                     (nyxt-dark-map-foreground foreground))))
          (setf (ps:@ element dataset nyxt-dark-painted) "1")
          (when next-background
            (setf (ps:@ element dataset nyxt-dark-bg-set) "1")
            (setf (ps:@ element dataset nyxt-dark-bg)
                  (ps:chain element style (get-property-value "background-color")))
            (setf (ps:@ element dataset nyxt-dark-bg-priority)
                  (ps:chain element style (get-property-priority "background-color")))
            (ps:chain element style (set-property "background-color" next-background "important")))
          (when next-foreground
            (setf (ps:@ element dataset nyxt-dark-fg-set) "1")
            (setf (ps:@ element dataset nyxt-dark-fg)
                  (ps:chain element style (get-property-value "color")))
            (setf (ps:@ element dataset nyxt-dark-fg-priority)
                  (ps:chain element style (get-property-priority "color")))
            (ps:chain element style (set-property "color" next-foreground "important"))))))
    (defun nyxt-dark-walk (root)
      (when root
        (when (and (ps:@ root tag-name) (not (nyxt-dark-skip-p root)))
          (nyxt-dark-paint root))
        (ps:dolist (element (ps:chain root (query-selector-all "*")))
          (nyxt-dark-paint element)
          (when (ps:@ element shadow-root)
            (nyxt-dark-walk (ps:@ element shadow-root))))))
    (defun nyxt-dark-page-luminance ()
      (let* ((body (ps:@ document body))
             (html (ps:@ document document-element))
             (body-color (and body (nyxt-dark-parse
                                    (ps:chain window (get-computed-style body) background-color))))
             (html-color (and html (nyxt-dark-parse
                                    (ps:chain window (get-computed-style html) background-color))))
             (color (cond ((and body-color (> (ps:@ body-color a) 0.05)) body-color)
                          ((and html-color (> (ps:@ html-color a) 0.05)) html-color)
                          (t nil))))
        (if color (nyxt-dark-luminance color) 1)))
    (defun nyxt-dark-ensure-style ()
      (unless (ps:chain document (get-element-by-id "nyxt-dark-mode"))
        (let ((style (ps:chain document (create-element "style"))))
          (setf (ps:@ style id) "nyxt-dark-mode")
          (setf (ps:@ style text-content)
                "html{color-scheme:dark !important;background-color:#222 !important;}")
          (ps:chain (or (ps:@ document head) (ps:@ document document-element))
                    (append-child style)))))
    (defun nyxt-dark-observe ()
      (unless (ps:@ window nyxt-dark-observer)
        (setf (ps:@ window nyxt-dark-observer)
              (ps:new (|MutationObserver|
                       (lambda (records)
                         (ps:dolist (record records)
                           (ps:dolist (node (ps:@ record added-nodes))
                             (when (= (ps:@ node node-type) 1)
                               (nyxt-dark-walk node))))))))
        (ps:chain window nyxt-dark-observer
                  (observe (ps:@ document document-element)
                           (ps:create child-list t subtree t)))))
    (nyxt-dark-ensure-style)
    (setf (ps:@ document document-element style color-scheme) "dark")
    (when (and (ps:@ document body) (> (nyxt-dark-page-luminance) 0.4))
      (nyxt-dark-walk (ps:@ document document-element))
      (nyxt-dark-observe))
    t))

(-> clear-page-dark-mode (buffer) t)
(defun clear-page-dark-mode (buffer)
  "Remove the page-script darkening from BUFFER."
  (ps-eval :buffer buffer
    (when (ps:@ window nyxt-dark-observer)
      (ps:chain window nyxt-dark-observer (disconnect))
      (setf (ps:@ window nyxt-dark-observer) nil))
    (let ((style (ps:chain document (get-element-by-id "nyxt-dark-mode"))))
      (when style
        (ps:chain style (remove))))
    (setf (ps:@ document document-element style color-scheme) "")
    (ps:dolist (element (ps:chain document (query-selector-all "[data-nyxt-dark-painted]")))
      (when (ps:@ element dataset nyxt-dark-bg-set)
        (if (ps:@ element dataset nyxt-dark-bg)
            (ps:chain element style
                      (set-property "background-color"
                                    (ps:@ element dataset nyxt-dark-bg)
                                    (or (ps:@ element dataset nyxt-dark-bg-priority) "")))
            (ps:chain element style (remove-property "background-color"))))
      (when (ps:@ element dataset nyxt-dark-fg-set)
        (if (ps:@ element dataset nyxt-dark-fg)
            (ps:chain element style
                      (set-property "color"
                                    (ps:@ element dataset nyxt-dark-fg)
                                    (or (ps:@ element dataset nyxt-dark-fg-priority) "")))
            (ps:chain element style (remove-property "color"))))
      (ps:chain element (remove-attribute "data-nyxt-dark-painted"))
      (ps:chain element (remove-attribute "data-nyxt-dark-bg-set"))
      (ps:chain element (remove-attribute "data-nyxt-dark-fg-set"))
      (ps:chain element (remove-attribute "data-nyxt-dark-bg"))
      (ps:chain element (remove-attribute "data-nyxt-dark-bg-priority"))
      (ps:chain element (remove-attribute "data-nyxt-dark-fg"))
      (ps:chain element (remove-attribute "data-nyxt-dark-fg-priority")))
    t))

(defmethod (setf ffi-buffer-dark-mode-enabled-p) (value (buffer t))
  "Darken BUFFER with a page script.
Used when the renderer has no paint-time darkening. CEF replaces this method."
  (ffi-buffer-set-background-color buffer (dark-canvas-color value))
  (if value
      (inject-page-dark-mode buffer)
      (clear-page-dark-mode buffer))
  value)
