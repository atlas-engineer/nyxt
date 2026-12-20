;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(nyxt:define-package :nyxt/mode/hint
  (:documentation "Package for element hints infrastructure and `hint-mode'.

Exposes the APIs below:
- `query-hints' as the main driver for hinting procedures.
- `hint-source' for `prompt-buffer' interaction."))
(in-package :nyxt/mode/hint)

(define-mode hint-mode ()
  "Interact with elements by typing a short character sequence."
  ((visible-in-status-p nil)
   (hinting-type
    :emacs
    :type (member :emacs :vi)
    :documentation "Set the hinting mechanism.
Hints for the visible viewport are drawn and listed immediately. The rest of
the page is added to the prompt afterwards, and those badges are drawn in the
background. URLs are filled in after each batch.
In :emacs, the usual `prompt-buffer' facilities are available.
In :vi, the `prompt-buffer' is collapsed to the input area and a hint is
followed when the input matches its hint string.")
   (show-hint-scope-p
    nil
    :type boolean
    :documentation "Whether `style' is applied to the hinted element.
When t, the hinted element is, by default, shown its scope by applying a
background color.")
   (hints-alphabet
    "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
    :type string
    :documentation "The alphabet (charset) to use for hints.
Hints have mixed lengths and none is a prefix of another, so a finished hint
selects one link. Characters earlier in the alphabet are used more often.")
   (hints-selector
    "a, button, input, textarea, details, select"
    :type string
    :documentation "The elements to be hinted.
The hints-selector syntax is that of CLSS, and broadly, that of CSS. Use it to
define which elements are picked up by element hinting.

For instance, to include images:

    a, button, input, textarea, details, select, img:not([alt=\"\"])")
   (x-translation
    0
    :type integer
    :documentation "The horizontal translation as a percentage of the hint's size.
A positive value shifts to the right.")
   (y-translation
    0
    :type integer
    :documentation "The vertical translation as a percentage of the hint's size.
A positive value shifts to the bottom.")
   (x-placement
    :left
    :type (member :left :right)
    :documentation "The horizontal placement of the hints: either `:left' or `:right'.")
   (keyscheme-map
    (define-keyscheme-map "hint-mode" ()
      keyscheme:cua
      (list
       "C-j" 'follow-hint
       "C-J" 'follow-hint-new-buffer
       "C-u C-j" 'follow-hint-new-buffer-focus
       "M-c h" 'copy-hint-url)
      #+darwin keyscheme:cua
      #+darwin
      (list
       "S-j" 'follow-hint
       "S-J" 'follow-hint-new-buffer)
      keyscheme:emacs
      (list
       "M-g" 'follow-hint
       "M-G" 'follow-hint-new-buffer
       "C-u M-g" 'follow-hint-new-buffer-focus
       "C-x C-w" 'copy-hint-url)
      keyscheme:vi-normal
      (list
       "f" 'follow-hint
       "; f" 'follow-hint-new-buffer
       "F" 'follow-hint-new-buffer-focus)))))

(defmethod style ((mode hint-mode))
  "The style of the hint overlays.

Badges keep the theme colors. The type is a fixed size, bold, and drawn on an
opaque badge with a halo so the letters stay readable on any page."
  (let* ((theme (theme *browser*))
         (background (theme:background-color- theme))
         (preferred (theme:on-background-color theme))
         (foreground (if (and background preferred
                              (>= (theme:contrast-ratio preferred background) 4.5))
                         preferred
                         (theme:contrasting-color background))))
    (theme:themed-css theme
      `(".nyxt-hint"
        :display "inline-block"
        :background-color ,background
        :color ,foreground
        :font-family ,theme:monospace-font-family
        :font-size "12px"
        :font-weight "bold"
        :font-variant-ligatures "none"
        :letter-spacing "0.02em"
        :line-height "1.2"
        :white-space "nowrap"
        :text-shadow ,(format nil "0 0 1px ~a" background)
        :box-shadow ,(format nil "0 0 0 1px ~a, 0 2px 5px rgba(0, 0, 0, 0.45)" background)
        :transform ,(format nil "translate(~a%,~a%)"
                            (+ (x-translation mode)
                               (if (eq (x-placement mode) :right) -100 0))
                            (y-translation mode))
        :padding "0 3px"
        :border-color ,theme:primary-color+
        :border-radius "3px"
        :border-width "2px"
        :border-style "solid"
        :opacity "1"
        :pointer-events "none"
        :user-select "none"
        :z-index #.(1- (expt 2 31)))
      `(".nyxt-hint span"
        :color "inherit"
        :font-weight "inherit"
        :pointer-events "none")
      `(".nyxt-hint.nyxt-mark-hint"
        :background-color ,theme:secondary-color
        :color ,theme:on-secondary-color
        :font-weight "bold")
      `(".nyxt-hint.nyxt-current-hint"
        :background-color ,theme:action-color
        :color ,theme:on-action-color)
      '(".nyxt-hint span.nyxt-match-hint"
        :opacity "0.4")
      `(".nyxt-element-hint"
        :background-color ,theme:action-color))))

(define-configuration document-buffer
  ((default-modes (cons 'hint-mode %slot-value%))))

(-> select-from-alphabet (t alex:non-negative-integer string) (values string &optional))
(defun select-from-alphabet (code subsequence-length alphabet)
  (let ((exponents (nreverse (loop for pow below subsequence-length
                                   collect (expt (length alphabet) pow)))))
    (coerce (loop for exp in exponents
                  for quotient = (floor (/ code exp))
                  collect (aref alphabet quotient)
                  do (decf code (* quotient exp)))
            'string)))

(defvar *hint-string-cache* nil
  "Last (LENGTH ALPHABET STRINGS) returned by `generate-hint-strings'.")

(-> generate-hint-strings (alex:non-negative-integer string) (list-of string))
(defun generate-hint-strings (length alphabet)
  "Return LENGTH hint strings drawn from ALPHABET.

Hints may differ in length. None is a prefix of another, so typing a finished
hint — including a two-character one — identifies a single link. Shorter hints
are spread through the list. This is Vimium's alphabet-hint assignment.
The last result is reused when LENGTH and ALPHABET are unchanged."
  (let ((cached *hint-string-cache*))
    (if (and cached
             (= length (first cached))
             (string= alphabet (second cached)))
        (third cached)
        (let ((strings
                (cond
                  ((or (zerop length) (zerop (length alphabet))) '())
                  ((<= (length alphabet) 1)
                   (loop for i from 1 to length
                         collect (select-from-alphabet 0 i alphabet)))
                  (t
                   (let ((hints (make-array 1 :adjustable t :fill-pointer 0))
                         (offset 0))
                     (vector-push-extend "" hints)
                     (loop while (or (< (- (fill-pointer hints) offset) length)
                                     (= (fill-pointer hints) 1))
                           do (let ((hint (aref hints offset)))
                                (incf offset)
                                (loop for character across alphabet
                                      do (vector-push-extend
                                          (uiop:strcat (string character) hint)
                                          hints))))
                     (mapcar #'reverse
                             (sort (loop for index from offset below (+ offset length)
                                         collect (aref hints index))
                                   #'string<)))))))
          (setf *hint-string-cache* (list length alphabet strings))
          strings))))

(-> generate-hints (buffer alex:non-negative-integer) (list-of string))
(defun generate-hints (buffer length)
  (generate-hint-strings length (hints-alphabet (find-mode buffer 'hint-mode))))

(defun hint-record-field (record key)
  "Return the value of KEY in a hint record alist from the renderer."
  (cdr (or (assoc key record :test #'eq)
           (assoc key record :test #'string-equal))))

(defun normalize-hint-records (raw)
  "Return RAW as a list of hint-record alists."
  (cond
    ((null raw) '())
    ((and (consp (first raw))
          (consp (first (first raw)))
          (symbolp (car (first (first raw)))))
     raw)
    ((and (consp (first raw))
          (symbolp (car (first raw))))
     (list raw))
    (t '())))

(defun make-hint-element (record)
  "Build a plump element for RECORD, enough to list the hint immediately."
  (let* ((root (plump:make-root))
         (tag (string-downcase (or (hint-record-field record :tag) "a")))
         (element (plump:make-element root tag)))
    (plump:set-attribute element "nyxt-identifier" (or (hint-record-field record :id) ""))
    (plump:set-attribute element "nyxt-hint" (or (hint-record-field record :hint) ""))
    (when-let ((type (hint-record-field record :type)))
      (unless (str:empty? type)
        (plump:set-attribute element "type" type)))
    (nyxt/dom::name-dom-elements element)
    element))

(defun apply-hint-details (element record)
  "Fill ELEMENT with the URL, text, and option payload in RECORD."
  (flet ((present (key)
           (let ((value (hint-record-field record key)))
             (when (and (stringp value) (not (str:empty? value)))
               value))))
    (when-let ((href (present :href)))
      (plump:set-attribute element "href" href))
    (when-let ((src (present :src)))
      (plump:set-attribute element "src" src))
    (when-let ((text (present :text)))
      (cond
        ((typep element 'nyxt/dom:input-element)
         (unless (string-equal "password" (plump:attribute element "type"))
           (plump:set-attribute element "value" text)))
        ((typep element 'nyxt/dom:textarea-element)
         (plump:set-attribute element "value" text))
        ((typep element 'nyxt/dom:img-element)
         (plump:set-attribute element "alt" text))
        ((typep element 'nyxt/dom:details-element)
         (let ((summary (plump:make-element element "summary")))
           (plump:make-text-node summary text)))
        ((typep element 'nyxt/dom:select-element)
         (dolist (option-record (normalize-hint-records (hint-record-field record :options)))
           (let ((option (plump:make-element element "option")))
             (plump:set-attribute option "nyxt-identifier"
                                  (or (hint-record-field option-record :id) ""))
             (when-let ((value (hint-record-field option-record :value)))
               (plump:set-attribute option "value" value))
             (when (hint-record-field option-record :selected)
               (plump:set-attribute option "selected" "selected"))
             (when-let ((option-text (hint-record-field option-record :text)))
               (plump:make-text-node option option-text))))
         (nyxt/dom::name-dom-elements element))
        (t (plump:make-text-node element text)))))
  element)

(defun show-viewport-hints (buffer selector alphabet css x-placement show-scope-p)
  "Draw hint badges for SELECTOR elements in BUFFER's viewport.
Off-screen elements are stashed in the page for `draw-pending-hint-batch'.
Hint strings cover the whole page, so later badges do not collide with these.
Return records (id, tag, hint, type) for the visible elements. URLs are not
collected here."
  (normalize-hint-records
   (ps-eval :buffer buffer
     (defun nyxt-hint-next-id ()
       (when (= (ps:typeof (ps:@ window nyxt-next-hint-id)) "undefined")
         (setf (ps:@ window nyxt-next-hint-id) 0)
         (labels ((consider (root)
                    (ps:dolist (node (ps:chain root (query-selector-all "[nyxt-identifier]")))
                      (let ((n (parse-int (ps:chain node (get-attribute "nyxt-identifier")) 10)))
                        (when (and (not (ps:chain *number (is-na-n n)))
                                   (>= n (ps:@ window nyxt-next-hint-id)))
                          (setf (ps:@ window nyxt-next-hint-id) (1+ n)))))
                    (ps:dolist (node (ps:chain root (query-selector-all "*")))
                      (when (ps:@ node shadow-root)
                        (consider (ps:@ node shadow-root))))))
           (consider document)))
       (let ((id (ps:@ window nyxt-next-hint-id)))
         (setf (ps:@ window nyxt-next-hint-id) (1+ id))
         (ps:stringify id)))
     (defun nyxt-hint-ensure-id (element)
       (unless (ps:chain element (has-attribute "nyxt-identifier"))
         (ps:chain element (set-attribute "nyxt-identifier" (nyxt-hint-next-id))))
       (ps:chain element (get-attribute "nyxt-identifier")))
     (defun nyxt-hint-pause-model ()
       "Stop recording mutations while Nyxt writes hint attributes.
Pending records stay queued, so a real change from before the hints is kept."
       (when (ps:@ window nyxt-model-observer)
         (ps:chain window nyxt-model-observer (disconnect))))
     (defun nyxt-hint-resume-model ()
       (when (and (ps:@ window nyxt-model-observer)
                  (ps:@ document document-element))
         (ps:chain window nyxt-model-observer
                   (observe (ps:@ document document-element)
                            (ps:create "subtree" t
                                       "childList" t
                                       "characterData" t
                                       "attributes" t)))))
     ;; Keep this assignment in step with `generate-hint-strings'.
     (defun nyxt-hint-strings (link-count alphabet)
       ;; Cache on names the next call does not redefine. `nyxt-hint-strings'
       ;; itself becomes `window.nyxtHintStrings', and defining that function
       ;; again would replace a cached array with the function.
       (if (and (= (ps:@ window nyxt-cached-hint-count) link-count)
                (= (ps:@ window nyxt-cached-hint-alphabet) alphabet)
                (ps:chain *array (is-array (ps:@ window nyxt-cached-hint-strings))))
           (ps:@ window nyxt-cached-hint-strings)
           (let ((strings
                   (cond
                     ((or (<= link-count 0) (<= (length alphabet) 0))
                      (array))
                     ((<= (length alphabet) 1)
                      (let ((hints (array)))
                        (loop for i from 1 to link-count
                              do (ps:chain hints (push (ps:chain (aref alphabet 0) (repeat i)))))
                        hints))
                     (t
                      (let ((hints (array ""))
                            (offset 0))
                        (loop while (or (< (- (length hints) offset) link-count)
                                        (= (length hints) 1))
                              do (let ((hint (aref hints offset)))
                                   (incf offset)
                                   (loop for index from 0 below (length alphabet)
                                         do (ps:chain hints (push (+ (aref alphabet index) hint))))))
                        (ps:chain (ps:chain hints (slice offset (+ offset link-count)))
                                  (sort)
                                  (map (lambda (hint-string)
                                         (ps:chain hint-string (split "") (reverse) (join ""))))))))))
             (setf (ps:@ window nyxt-cached-hint-count) link-count
                   (ps:@ window nyxt-cached-hint-alphabet) alphabet
                   (ps:@ window nyxt-cached-hint-strings) strings)
             strings)))
     (defun nyxt-hint-hits-p (element x y)
       (let ((hit (ps:chain document (element-from-point x y))))
         (loop while (and hit (not (eq hit element)))
               do (setf hit (if (ps:instanceof (ps:@ hit parent-node)
                                               (ps:@ window |ShadowRoot|))
                                (ps:@ hit parent-node host)
                                (ps:@ hit parent-node))))
         (eq hit element)))
     (defun nyxt-hint-viewport ()
       (ps:create :left 0
                  :top 0
                  :right (ps:@ window inner-width)
                  :bottom (ps:@ window inner-height)
                  :width (ps:@ window inner-width)
                  :height (ps:@ window inner-height)))
     (defun nyxt-hint-negative-margin-p (value)
       "Return true when VALUE is a negative CSS margin."
       (and value
            (> (length value) 0)
            (= (ps:chain (ps:chain value (trim)) (char-at 0)) "-")))
     (defun nyxt-hint-declaration-covers-p (style)
       "Return true when STYLE declares a property that can cover another element."
       (when style
         (let ((position (ps:@ style position))
               (z-index (ps:@ style z-index))
               (css-float (or (ps:@ style css-float) (ps:@ style |float|)))
               (transform (ps:@ style transform))
               (translate (ps:@ style translate))
               (rotate (ps:@ style rotate))
               (scale (ps:@ style scale)))
           (or (= position "fixed")
               (= position "sticky")
               (= position "absolute")
               (= position "relative")
               (and z-index (not (= z-index "")) (not (= z-index "auto")))
               (and css-float (not (= css-float "")) (not (= css-float "none")))
               (and transform (not (= transform "")) (not (= transform "none")))
               (and translate (not (= translate "")) (not (= translate "none")))
               (and rotate (not (= rotate "")) (not (= rotate "none")))
               (and scale (not (= scale "")) (not (= scale "none")))
               (nyxt-hint-negative-margin-p (ps:@ style margin))
               (nyxt-hint-negative-margin-p (ps:@ style margin-top))
               (nyxt-hint-negative-margin-p (ps:@ style margin-right))
               (nyxt-hint-negative-margin-p (ps:@ style margin-bottom))
               (nyxt-hint-negative-margin-p (ps:@ style margin-left))))))
     (defun nyxt-hint-covering-boxes (viewport)
       "Return viewport boxes of elements that can cover a hinted element.
A large page makes each `elementFromPoint' miss expensive, so the first hint
pass hit-tests only candidates that intersect one of these boxes.
Covering elements come from CSS rules and inline styles. Walking computed
style on every node costs more than the hit tests. NIL means a stylesheet
could not be read, and the caller should hit-test as before."
       (let ((boxes (array))
             (roots (array document))
             (selectors (array))
             (elements (array))
             (fallback nil))
         (labels ((walk-rules (rules)
                    (ps:dolist (rule rules)
                      (when (ps:@ rule css-rules)
                        (walk-rules (ps:@ rule css-rules)))
                      (when (and (ps:@ rule selector-text)
                                 (nyxt-hint-declaration-covers-p (ps:@ rule style)))
                        (ps:chain selectors (push (ps:@ rule selector-text))))))
                  (consider-root (root)
                    (let ((sheets (array)))
                      (when (ps:@ root style-sheets)
                        (ps:dolist (sheet (ps:@ root style-sheets))
                          (ps:chain sheets (push sheet))))
                      (when (ps:@ root adopted-style-sheets)
                        (ps:dolist (sheet (ps:@ root adopted-style-sheets))
                          (ps:chain sheets (push sheet))))
                      (ps:dolist (sheet sheets)
                        (let ((rules nil))
                          (ps:try
                           (progn
                             (setf rules (ps:@ sheet css-rules)))
                           (:catch (error)
                             (setf fallback t)))
                          (when rules
                            (walk-rules rules))))
                      (ps:dolist (element (ps:chain root (query-selector-all "[style]")))
                        (when (nyxt-hint-declaration-covers-p (ps:@ element style))
                          (ps:chain elements (push element))))
                      (ps:dolist (element (ps:chain root (query-selector-all "*")))
                        (when (ps:@ element shadow-root)
                          (ps:chain roots (push (ps:@ element shadow-root)))
                          (consider-root (ps:@ element shadow-root)))))))
           (consider-root document)
           (unless fallback
             (ps:dolist (root roots)
               (ps:dolist (selector selectors)
                 (ps:try
                  (progn
                    (ps:dolist (element (ps:chain root (query-selector-all selector)))
                      (ps:chain elements (push element))))
                  (:catch (error)
                    (setf fallback t))))))
           (if fallback
               nil
               (progn
                 (ps:dolist (element elements)
                   (unless (= (ps:@ element id) "nyxt-hints")
                     (let ((box (ps:chain element (get-bounding-client-rect))))
                       (when (and (< (ps:@ box top) (ps:@ viewport bottom))
                                  (> (ps:@ box bottom) (ps:@ viewport top))
                                  (< (ps:@ box left) (ps:@ viewport right))
                                  (> (ps:@ box right) (ps:@ viewport left)))
                         (ps:chain boxes (push box))))))
                 boxes)))))
     (defun nyxt-hint-needs-hit-test-p (box)
       "Return true when BOX intersects a covering box from the current hint pass.
When covering boxes were not recorded, hit-test as before."
       (let ((covers (ps:@ window nyxt-hint-covering-boxes)))
         (unless (ps:chain *array (is-array covers))
           (return-from nyxt-hint-needs-hit-test-p t))
         (ps:dolist (cover covers)
           (when (and (< (ps:@ box left) (ps:@ cover right))
                      (> (ps:@ box right) (ps:@ cover left))
                      (< (ps:@ box top) (ps:@ cover bottom))
                      (> (ps:@ box bottom) (ps:@ cover top)))
             (return-from nyxt-hint-needs-hit-test-p t)))
         nil))
     (defun nyxt-hint-classify (element right-align-p viewport)
       "Return an anchor, an off-screen marker, or nil.
An anchor is in the viewport and not covered. Anything else with a box is
off-screen: below the fold, clipped by a scroller, or covered. Its badge is
drawn later and stays hidden until the element is actually visible."
       (when (= (ps:@ element id) "nyxt-hints")
         (return-from nyxt-hint-classify nil))
       (let ((box (ps:chain element (get-bounding-client-rect))))
         (when (or (< (ps:@ box width) 3)
                   (< (ps:@ box height) 3))
           (return-from nyxt-hint-classify nil))
         (unless (and (< (ps:@ box top) (ps:@ viewport bottom))
                      (> (ps:@ box bottom) (ps:@ viewport top))
                      (< (ps:@ box left) (ps:@ viewport right))
                      (> (ps:@ box right) (ps:@ viewport left)))
           (return-from nyxt-hint-classify (ps:create :offscreen t))))
       (let ((computed (ps:chain window (get-computed-style element))))
         (when (or (= (ps:getprop computed "visibility") "hidden")
                   (= (ps:@ computed display) "none")
                   (<= (parse-float (ps:@ computed opacity)) 0)
                   (and (= (ps:@ element tag-name) "INPUT")
                        (= (ps:chain (or (ps:@ element type) "") (to-lower-case)) "hidden")))
           (return-from nyxt-hint-classify nil))
         (let ((rects (ps:chain element (get-client-rects)))
               (vp-left (ps:@ viewport left))
               (vp-top (ps:@ viewport top))
               (vp-right (ps:@ viewport right))
               (vp-bottom (ps:@ viewport bottom))
               (offscreen-p nil))
           (loop for rect-index from 0 below (ps:@ rects length)
                 for raw = (aref rects rect-index)
                 for left = (ps:chain *math (max (ps:@ raw left) vp-left))
                 for top = (ps:chain *math (max (ps:@ raw top) vp-top))
                 for right = (ps:chain *math (min (ps:@ raw right) vp-right))
                 for bottom = (ps:chain *math (min (ps:@ raw bottom) vp-bottom))
                 do (when (and (>= (ps:@ raw width) 3)
                               (>= (ps:@ raw height) 3))
                      (if (and (>= (- right left) 3)
                               (>= (- bottom top) 3)
                               (< top (- vp-bottom 4))
                               (< left (- vp-right 4))
                               (or (not (nyxt-hint-needs-hit-test-p raw))
                                   (nyxt-hint-hits-p element (+ left 0.1) (+ top 0.1))
                                   (nyxt-hint-hits-p element (- right 0.1) (+ top 0.1))
                                   (nyxt-hint-hits-p element (+ left 0.1) (- bottom 0.1))
                                   (nyxt-hint-hits-p element (- right 0.1) (- bottom 0.1))
                                   (nyxt-hint-hits-p element
                                                     (/ (+ left right) 2)
                                                     (/ (+ top bottom) 2))))
                          (return-from nyxt-hint-classify
                            (ps:create :left (if right-align-p right left)
                                       :top top))
                          ;; Not on screen, or on screen but covered or clipped.
                          ;; Keep it for the background pass.
                          (setf offscreen-p t))))
           (when offscreen-p
             (return-from nyxt-hint-classify (ps:create :offscreen t))))))
     (defun nyxt-hint-visible-anchor (element right-align-p viewport)
       (let ((found (nyxt-hint-classify element right-align-p viewport)))
         (when (and found (not (ps:@ found offscreen)))
           found)))
     (defun nyxt-hint-place (anchor hint right-align-p viewport)
       (let* ((estimated (+ (* (length hint) 10) 8))
              (width (ps:@ viewport width))
              (height (ps:@ viewport height))
              (left (ps:@ anchor left))
              (top (ps:chain *math (min (ps:chain *math (max (ps:@ anchor top) 0))
                                        (ps:chain *math (max 0 (- height 18)))))))
         (if right-align-p
             (progn
               (when (< (- left estimated) 2)
                 (setf left (+ estimated 2)))
               (when (> left (- width 2))
                 (setf left (- width 2))))
             (when (> (+ left estimated) (- width 2))
               (setf left (ps:chain *math (max 2 (- width estimated 2))))))
         (ps:create :left left :top top)))
     (defun nyxt-hint-origin (shadow)
       "Client position of SHADOW's CSS origin.
A panel's safe-area border and a quirks-mode page can put that origin
somewhere other than client 0,0."
       (let ((probe (nyxt/ps:qs shadow "#nyxt-hint-origin")))
         (unless probe
           (setf probe (ps:chain document (create-element "div")))
           (setf (ps:@ probe id) "nyxt-hint-origin")
           (ps:chain probe style (set-property "position" "absolute" "important"))
           (ps:chain probe style (set-property "left" "0" "important"))
           (ps:chain probe style (set-property "top" "0" "important"))
           (ps:chain probe style (set-property "width" "0" "important"))
           (ps:chain probe style (set-property "height" "0" "important"))
           (ps:chain probe style (set-property "margin" "0" "important"))
           (ps:chain probe style (set-property "pointer-events" "none" "important"))
           (ps:chain shadow (append-child probe)))
         (ps:chain probe (get-bounding-client-rect))))
     (defun nyxt-hint-layout ()
       "Move each badge to its element's current viewport position.
Scrolls inside the page and the page itself both change that position."
       (let ((host (nyxt/ps:qs-id document "nyxt-hints")))
         (when (and host (ps:@ host shadow-root))
           (let ((viewport (nyxt-hint-viewport))
                 (origin (nyxt-hint-origin (ps:@ host shadow-root))))
             (ps:dolist (badge (nyxt/ps:qsa (ps:@ host shadow-root) ".nyxt-hint"))
               (let ((element (ps:@ badge nyxt-element)))
                 (if (or (not element) (not (ps:@ element is-connected)))
                     (setf (ps:@ badge style display) "none")
                     (let ((anchor (nyxt-hint-visible-anchor
                                    element (ps:@ badge nyxt-right-align) viewport)))
                       (if anchor
                           (let ((place (nyxt-hint-place anchor
                                                         (ps:@ badge nyxt-hint)
                                                         (ps:@ badge nyxt-right-align)
                                                         viewport)))
                             (setf (ps:@ badge style display) ""
                                   (ps:@ badge style top)
                                   (+ (- (ps:@ place top) (ps:@ origin top)) "px")
                                   (ps:@ badge style left)
                                   (+ (- (ps:@ place left) (ps:@ origin left)) "px")))
                           (setf (ps:@ badge style display) "none"))))))))))
     (defun nyxt-hint-on-scroll ()
       (unless (ps:@ window nyxt-hint-scroll-frame)
         (setf (ps:@ window nyxt-hint-scroll-frame)
               (ps:chain window
                         (request-animation-frame
                          (lambda ()
                            (setf (ps:@ window nyxt-hint-scroll-frame) 0)
                            (nyxt-hint-layout)))))))
     (defun nyxt-hint-record (element hint)
       (ps:create :id (ps:chain element (get-attribute "nyxt-identifier"))
                  :tag (ps:@ element tag-name)
                  :hint hint
                  :type (or (ps:chain element (get-attribute "type")) "")))
     (defun nyxt-hint-place-badge (badge viewport origin)
       "Move BADGE to its stored anchor.
The anchor was measured when the badge was drawn, so this does not hit-test
the page again."
       (let ((anchor (ps:@ badge nyxt-anchor)))
         (if anchor
             (let ((place (nyxt-hint-place anchor
                                           (ps:@ badge nyxt-hint)
                                           (ps:@ badge nyxt-right-align)
                                           viewport)))
               (setf (ps:@ badge style display) ""
                     (ps:@ badge style top)
                     (+ (- (ps:@ place top) (ps:@ origin top)) "px")
                     (ps:@ badge style left)
                     (+ (- (ps:@ place left) (ps:@ origin left)) "px")))
             (setf (ps:@ badge style display) "none"))))
     (defun nyxt-hint-place-drawn ()
       "Place badges from the anchors stored when they were drawn."
       (let ((host (nyxt/ps:qs-id document "nyxt-hints")))
         (when (and host (ps:@ host shadow-root))
           (let ((viewport (nyxt-hint-viewport))
                 (origin (nyxt-hint-origin (ps:@ host shadow-root))))
             (ps:dolist (badge (nyxt/ps:qsa (ps:@ host shadow-root) ".nyxt-hint"))
               (let ((element (ps:@ badge nyxt-element)))
                 (if (or (not element) (not (ps:@ element is-connected)))
                     (setf (ps:@ badge style display) "none")
                     (nyxt-hint-place-badge badge viewport origin))))))))
     (defun nyxt-hint-add-badge (shadow element hint right-align-p show-scope-p anchor)
       (nyxt-hint-ensure-id element)
       (ps:chain element (set-attribute "nyxt-hintable" ""))
       (ps:chain element (set-attribute "nyxt-hint" hint))
       (unless (ps:@ window nyxt-hinted)
         (setf (ps:@ window nyxt-hinted) (array)))
       (ps:chain (ps:@ window nyxt-hinted) (push element))
       (when show-scope-p
         (ps:chain element class-list (add "nyxt-element-hint")))
       (let ((badge (ps:chain document (create-element "span"))))
         (setf (ps:@ badge class-name) "nyxt-hint"
               (ps:@ badge id) (+ "nyxt-hint-" hint)
               (ps:@ badge nyxt-element) element
               (ps:@ badge nyxt-hint) hint
               (ps:@ badge nyxt-right-align) right-align-p
               (ps:@ badge nyxt-anchor) anchor
               (ps:@ badge style position) "absolute")
         (loop for char-index from 0 below (length hint)
               for glyph = (ps:chain document (create-element "span"))
               do (setf (ps:@ glyph text-content) (aref hint char-index))
               do (ps:chain badge (append-child glyph)))
         (ps:chain shadow (append-child badge))))
     (defun nyxt-hint-draw-pending (limit)
       "Append up to LIMIT stashed off-screen badges and return their records."
       (let ((host (nyxt/ps:qs-id document "nyxt-hints"))
             (pending (ps:@ window nyxt-hint-pending))
             (records (array)))
         (nyxt-hint-pause-model)
         (ps:try
          (progn
          (when (and host pending (ps:@ host shadow-root) (> limit 0))
            (let ((shadow (ps:@ host shadow-root))
                  (count 0))
              (loop while (and (< count limit) (> (ps:@ pending length) 0))
                    do (let* ((item (ps:chain pending (shift)))
                              (element (ps:@ item element))
                              (hint (ps:@ item hint)))
                         (incf count)
                         (unless hint
                           (when (and element
                                      (>= (ps:@ element offset-width) 3)
                                      (>= (ps:@ element offset-height) 3)
                                      (not (= (ps:@ element id) "nyxt-hints")))
                             (let ((strings (ps:@ window nyxt-hint-pending-strings))
                                   (index (ps:@ window nyxt-hint-pending-index)))
                               (when (and strings (< index (ps:@ strings length)))
                                 (setf hint (aref strings index))
                                 (setf (ps:@ window nyxt-hint-pending-index) (1+ index))))))
                         (when (and hint element (ps:@ element is-connected))
                           (let ((anchor (nyxt-hint-visible-anchor
                                          element
                                          (ps:@ window nyxt-hint-right-align)
                                          (nyxt-hint-viewport))))
                             (nyxt-hint-add-badge shadow element hint
                                                  (ps:@ window nyxt-hint-right-align)
                                                  (ps:@ window nyxt-hint-show-scope)
                                                  anchor)
                             (ps:chain records (push (nyxt-hint-record element hint)))))))
              (nyxt-hint-place-drawn))))
          (:finally (nyxt-hint-resume-model)))
         records))
     (let* ((selector (ps:lisp selector))
            (alphabet (ps:lisp alphabet))
            (css (ps:lisp css))
            (right-align-p (ps:lisp (eq x-placement :right)))
            (show-scope-p (ps:lisp show-scope-p))
            (old (nyxt/ps:qs-id document "nyxt-hints"))
            (visible (array))
            (offscreen-elements (array))
            (hints-parent (ps:chain document (create-element "div")))
            (shadow (ps:chain hints-parent (attach-shadow (ps:create mode "open"))))
            (style (ps:new (|CSSStyleSheet|))))
       (nyxt-hint-pause-model)
       (ps:try
       (progn
       (when old
         (when (ps:@ old nyxt-resize-observer)
           (ps:chain old nyxt-resize-observer (disconnect)))
         (when (ps:chain old (matches ":popover-open"))
           (ps:chain old (hide-popover)))
         (ps:chain old (remove)))
       (setf (ps:@ window nyxt-hint-right-align) right-align-p
             (ps:@ window nyxt-hint-show-scope) show-scope-p
             (ps:@ window nyxt-hint-pending) (array)
             (ps:@ window nyxt-hinted) (array)
             (ps:@ window nyxt-hint-draw-pending) nyxt-hint-draw-pending
             (ps:@ window nyxt-hint-layout) nyxt-hint-layout)
       (ps:chain style (replace-sync css))
       (setf (ps:chain shadow adopted-style-sheets) (array style))
       (setf (ps:@ hints-parent id) "nyxt-hints")
       (ps:chain hints-parent style (set-property "position" "fixed" "important"))
       (ps:chain hints-parent style (set-property "inset" "0" "important"))
       (ps:chain hints-parent style (set-property "width" "100%" "important"))
       (ps:chain hints-parent style (set-property "height" "100%" "important"))
       (ps:chain hints-parent style (set-property "margin" "0" "important"))
       (ps:chain hints-parent style (set-property "padding" "0" "important"))
       (ps:chain hints-parent style (set-property "border" "none" "important"))
       (ps:chain hints-parent style (set-property "background" "transparent" "important"))
       (ps:chain hints-parent style (set-property "overflow" "visible" "important"))
       (ps:chain hints-parent style (set-property "pointer-events" "none" "important"))
       (ps:chain hints-parent style (set-property "z-index" "2147483647" "important"))
       ;; A child of body keeps hint coordinates aligned when the page is zoomed.
       ;; The top layer would anchor this box to the window instead.
       (let ((viewport (nyxt-hint-viewport)))
         ;; Scan CSS before the overlay is inserted. A candidate that meets no
         ;; covering box is visible, and a large page makes each hit test miss
         ;; expensive.
         (setf (ps:@ window nyxt-hint-covering-boxes)
               (nyxt-hint-covering-boxes viewport))
         (ps:chain document body (append-child hints-parent))
         (let ((covers (ps:@ window nyxt-hint-covering-boxes))
               (skip-below-p nil)
               (ordered-p t)
               (previous-top nil)
               (viewport-bottom (ps:@ viewport bottom)))
           ;; When CSS cannot cover a link and boxes stay in document order,
           ;; every later candidate is below the viewport. Those elements are
           ;; stashed without a layout read. Empty boxes are rejected when the
           ;; off-screen badges are drawn.
           (setf skip-below-p
                 (and (ps:chain *array (is-array covers))
                      (= (ps:@ covers length) 0)
                      (not (ps:chain document (query-selector "[nyxt-shadow-root]")))))
           (ps:dolist (element (nyxt/ps:rqsa document selector))
             (if (and skip-below-p
                      ordered-p
                      previous-top
                      (>= previous-top viewport-bottom)
                      (not (= (ps:@ element id) "nyxt-hints")))
                 (ps:chain offscreen-elements (push element))
                 (progn
                   (when (and skip-below-p ordered-p)
                     (let ((box (ps:chain element (get-bounding-client-rect))))
                       (when (and (>= (ps:@ box width) 3)
                                  (>= (ps:@ box height) 3))
                         (if (and previous-top
                                  (< (+ (ps:@ box top) 1) previous-top))
                             (setf ordered-p nil)
                             (setf previous-top
                                   (if previous-top
                                       (ps:chain *math (max previous-top (ps:@ box top)))
                                       (ps:@ box top)))))))
                   (let ((found (nyxt-hint-classify element right-align-p viewport)))
                     (cond
                       ((not found))
                       ((ps:@ found offscreen)
                        (ps:chain offscreen-elements (push element)))
                       (t
                        (ps:chain visible (push (ps:create :element element :anchor found))))))))))
         (setf (ps:@ window nyxt-hint-covering-boxes) nil))
       (let ((hint-strings (nyxt-hint-strings
                            (+ (length visible) (length offscreen-elements))
                            alphabet))
             (records (array))
             (pending (array)))
         (loop for visible-index from 0 below (length visible)
               for candidate = (aref visible visible-index)
               for hint = (aref hint-strings visible-index)
               for element = (ps:@ candidate element)
               when hint
               do (nyxt-hint-add-badge shadow element hint right-align-p show-scope-p
                                       (ps:@ candidate anchor))
               and do (ps:chain records (push (nyxt-hint-record element hint))))
         (loop for offscreen-index from 0 below (length offscreen-elements)
               for element = (aref offscreen-elements offscreen-index)
               do (ps:chain pending (push (ps:create :element element))))
         (setf (ps:@ window nyxt-hint-pending) pending
               (ps:@ window nyxt-hint-pending-strings) hint-strings
               (ps:@ window nyxt-hint-pending-index) (length visible))
         ;; The overlay is fixed to the viewport, so a scroll would leave the
         ;; badges behind their links. Follow the elements instead.
         (setf (ps:@ window nyxt-hint-scroll-handler) nyxt-hint-on-scroll)
         (when (ps:@ window |ResizeObserver|)
           (let ((observer (ps:new (|ResizeObserver|
                                    (lambda ()
                                      (nyxt-hint-layout))))))
             (ps:chain observer (observe hints-parent))
             (setf (ps:@ hints-parent nyxt-resize-observer) observer)))
         (unless (ps:@ window nyxt-hint-scroll-bound)
           (setf (ps:@ window nyxt-hint-scroll-bound) t)
           (ps:chain window (add-event-listener "scroll"
                                                (lambda ()
                                                  (when (ps:@ window nyxt-hint-scroll-handler)
                                                    (ps:chain window (nyxt-hint-scroll-handler))))
                                                t))
           (ps:chain window (add-event-listener "resize"
                                                (lambda ()
                                                  (when (ps:@ window nyxt-hint-scroll-handler)
                                                    (ps:chain window (nyxt-hint-scroll-handler))))
                                                t))
           (when (ps:@ window visual-viewport)
             (ps:chain window visual-viewport
                       (add-event-listener "scroll"
                                           (lambda ()
                                             (when (ps:@ window nyxt-hint-scroll-handler)
                                               (ps:chain window (nyxt-hint-scroll-handler))))))
             (ps:chain window visual-viewport
                       (add-event-listener "resize"
                                           (lambda ()
                                             (when (ps:@ window nyxt-hint-scroll-handler)
                                               (ps:chain window (nyxt-hint-scroll-handler))))))))
         (nyxt-hint-place-drawn)
         records))
       (:finally (nyxt-hint-resume-model)))))))

(defun fetch-hint-details (buffer elements)
  "Return URL and text records for ELEMENTS. Runs in BUFFER."
  (let ((ids (mapcar #'nyxt/dom:get-nyxt-id elements)))
    (normalize-hint-records
     (ps-eval :buffer buffer
       (defun nyxt-hint-text (element)
         (let ((tag (ps:@ element tag-name))
               (text ""))
           (cond
             ((= tag "INPUT")
              (setf text
                    (if (= (ps:chain (or (ps:@ element type) "") (to-lower-case)) "password")
                        ""
                        (or (and (ps:@ element labels)
                                 (< 0 (ps:@ element labels length))
                                 (ps:@ element labels 0 text-content))
                            (ps:@ element value)
                            (ps:@ element placeholder)
                            ""))))
             ((= tag "IMG")
              (setf text (or (ps:@ element alt) (ps:@ element title) "")))
             ((= tag "SELECT")
              (setf text
                    (or (and (ps:@ element selected-options)
                             (< 0 (ps:@ element selected-options length))
                             (ps:@ element selected-options 0 text-content))
                        "")))
             (t (setf text (or (ps:@ element inner-text) (ps:@ element text-content) ""))))
           (ps:chain (ps:chain (ps:chain (or text "")
                                         (replace (ps:new (|RegExp| "\\s+" "g")) " "))
                               (trim))
                     (slice 0 200))))
       (let ((ids (ps:lisp (list 'quote ids)))
             (records (array)))
         (dolist (id ids)
           (let ((element (nyxt/ps:rqs-nyxt-id document id)))
             (when element
               (let ((tag (ps:@ element tag-name))
                     (options (array))
                     (href-attribute (ps:chain element (get-attribute "href"))))
                 (when (= tag "SELECT")
                   (dolist (option (ps:chain *array (from (ps:@ element options))))
                     (unless (ps:chain option (has-attribute "nyxt-identifier"))
                       (when (= (ps:typeof (ps:@ window nyxt-next-hint-id)) "undefined")
                         (setf (ps:@ window nyxt-next-hint-id) 0))
                       (let ((next (ps:@ window nyxt-next-hint-id)))
                         (setf (ps:@ window nyxt-next-hint-id) (1+ next))
                         (ps:chain option (set-attribute "nyxt-identifier" (ps:stringify next)))))
                     (ps:chain options (push (ps:create :id (ps:chain option (get-attribute "nyxt-identifier"))
                                                        :text (or (ps:@ option text-content) "")
                                                        :value (or (ps:@ option value) "")
                                                        :selected (if (ps:@ option selected) t f))))))
                 (ps:chain records (push (ps:create :id id
                                                    :href (if href-attribute
                                                              (or (ps:@ element href) href-attribute)
                                                              "")
                                                    :src (if (= tag "IMG")
                                                             (or (ps:@ element current-src) (ps:@ element src) "")
                                                             "")
                                                    :text (nyxt-hint-text element)
                                                    :options options)))))))
         records)))))

(defun draw-pending-hint-batch (buffer limit)
  "Draw up to LIMIT stashed off-screen badges in BUFFER.
Return their hint records, or nil when none remain or hints were dismissed."
  (normalize-hint-records
   (ps-eval :buffer buffer
     (if (= (ps:typeof (ps:@ window nyxt-hint-draw-pending)) "function")
         (ps:chain window (nyxt-hint-draw-pending (ps:lisp limit)))
         (array)))))

(defun hint-prompt (source)
  "Return the active prompt whose sources include SOURCE."
  (nyxt::source-prompt-buffer source))

(defun refresh-hint-prompt (source &key (attempts 1))
  "Recompute SOURCE's prompt listing. Return the prompt, or nil if it is gone.
ATTEMPTS waits that many times for the prompt to appear."
  (loop for attempt below attempts
        for prompt = (hint-prompt source)
        do (when prompt
             (prompter:refresh prompt)
             (prompt-render-suggestions prompt)
             (return prompt))
           (when (< attempt (1- attempts))
             (sleep 0.02))))

(defun append-hint-suggestions (source elements)
  "Add ELEMENTS to SOURCE's initial suggestions.
The prompter builds that list once. Off-screen hints arrive later, so they are
appended under the same lock `refresh' uses. The caller refreshes the prompt."
  (let ((wrapped (prompter:ensure-suggestions-list source elements)))
    (bt:with-lock-held ((slot-value source 'prompter::initial-suggestions-lock))
      (setf (slot-value source 'prompter::initial-suggestions)
            (append (prompter:initial-suggestions source) wrapped)))
    wrapped))

(defun apply-hint-detail-records (elements records)
  "Copy URL and text fields from RECORDS onto the matching ELEMENTS."
  (dolist (element elements)
    (when-let ((record (find (nyxt/dom:get-nyxt-id element)
                             records
                             :key (lambda (record)
                                    (hint-record-field record :id))
                             :test #'string=)))
      (apply-hint-details element record))))

(defun load-hint-details (elements buffer source)
  "Fill URLs for ELEMENTS, then add off-screen hints to SOURCE in batches.
The visible rows are already listed. Each batch is drawn, appended, and the
prompt is refreshed, then its URLs are filled in."
  (let ((browser *browser*))
    (run-thread "hint-urls"
      (let ((*browser* browser))
        (with-protect ("Hint URL load failed: ~a" :condition)
          (block hint-load
            (when elements
              (apply-hint-detail-records
               elements (fetch-hint-details buffer elements)))
            (unless (refresh-hint-prompt source :attempts 50)
              (return-from hint-load))
            (loop
              (unless (hint-prompt source)
                (return))
              (let ((more (mapcar #'make-hint-element
                                  (draw-pending-hint-batch buffer 200))))
                (unless more
                  (return))
                (append-hint-suggestions source more)
                (unless (refresh-hint-prompt source)
                  (return))
                (apply-hint-detail-records
                 more (fetch-hint-details buffer more))
                (unless (refresh-hint-prompt source)
                  (return))))))))))

(defun add-hints (&key selector buffer source css alphabet
                    (x-placement :left) show-hint-scope-p)
  "Hint elements matching SELECTOR in BUFFER and return plump elements for the viewport.
Viewport badges are drawn before this function returns. When SOURCE is given,
a background thread fills their URLs, then draws off-screen badges and adds
those elements to the prompt."
  (let* ((records (show-viewport-hints buffer selector alphabet css x-placement show-hint-scope-p))
         (elements (mapcar #'make-hint-element records)))
    (when source
      (load-hint-details elements buffer source))
    elements))

(define-parenscript remove-hintable-attribute (buffer)
  (when (ps:@ window nyxt-model-observer)
    (ps:chain window nyxt-model-observer (disconnect)))
  (ps:try
   (progn
     (let ((hinted (or (ps:@ window nyxt-hinted)
                       (nyxt/ps:rqsa document "[nyxt-hintable]"))))
       (ps:dolist (element hinted)
         (ps:chain element (remove-attribute "nyxt-hintable"))
         (ps:chain element (remove-attribute "nyxt-hint")))
       (setf (ps:@ window nyxt-hinted) (array))))
   (:finally
    (when (and (ps:@ window nyxt-model-observer)
               (ps:@ document document-element))
      (ps:chain window nyxt-model-observer
                (observe (ps:@ document document-element)
                         (ps:create "subtree" t
                                    "childList" t
                                    "characterData" t
                                    "attributes" t)))))))

(define-parenscript-async remove-hint-elements (buffer)
  (when (ps:@ window nyxt-model-observer)
    (ps:chain window nyxt-model-observer (disconnect)))
  (ps:try
   (progn
     (setf (ps:@ window nyxt-hint-pending) (array)
           (ps:@ window nyxt-hint-pending-strings) nil
           (ps:@ window nyxt-hint-pending-index) 0)
     (ps:let ((hints-parent (nyxt/ps:qs-id document "nyxt-hints")))
       (when hints-parent
         (when (ps:@ hints-parent nyxt-resize-observer)
           (ps:chain hints-parent nyxt-resize-observer (disconnect)))
         (when (ps:chain hints-parent (matches ":popover-open"))
           (ps:chain hints-parent (hide-popover)))
         (ps:chain hints-parent (remove))))
     (ps:dolist (element (nyxt/ps:rqsa document ".nyxt-element-hint"))
       (ps:chain element class-list (remove "nyxt-element-hint"))))
   (:finally
    (when (and (ps:@ window nyxt-model-observer)
               (ps:@ document document-element))
      (ps:chain window nyxt-model-observer
                (observe (ps:@ document document-element)
                         (ps:create "subtree" t
                                    "childList" t
                                    "characterData" t
                                    "attributes" t)))))))

(defun remove-hints (&key buffer)
  (remove-hint-elements buffer)
  (remove-hintable-attribute buffer))

(export-always 'identifier)
(defmethod identifier ((element plump:element))
  "ELEMENT's on-page identifier (constructed from `hint-alphabet' characters.)"
  (plump:attribute element "nyxt-hint"))

(export-always 'highlight-current-hint)
(define-parenscript highlight-current-hint (buffer &key element scroll)
  "Accent the hint for the ELEMENT to be distinguishable from other hints.
If SCROLL (default to NIL), scroll the hint into view."
  (let ((host (nyxt/ps:qs-id document "nyxt-hints")))
    (when (and host (ps:@ host shadow-root))
      (let* ((shadow (ps:@ host shadow-root))
             (%element (nyxt/ps:qs shadow
                                   (ps:lisp (str:concat "#nyxt-hint-" (identifier element))))))
        (when %element
          (unless (ps:chain %element class-list (contains "nyxt-current-hint"))
            (ps:dolist (current-hint (nyxt/ps:qsa shadow ".nyxt-current-hint"))
              (ps:chain current-hint class-list (remove "nyxt-current-hint"))))
          (ps:chain %element class-list (add "nyxt-current-hint"))
          (when (ps:lisp scroll)
            (ps:chain (or (ps:@ %element nyxt-element) %element)
                      (scroll-into-view (ps:create block "center")))))))))

(define-parenscript-async set-hint-visibility (buffer hint state)
  "Set visibility STATE of HINT element.

Consult https://developer.mozilla.org/en-US/docs/Web/CSS/visibility."
  (let ((host (nyxt/ps:qs-id document "nyxt-hints")))
    (when (and host (ps:@ host shadow-root))
      (let* ((shadow (ps:@ host shadow-root))
             (el (nyxt/ps:qs shadow
                             (ps:lisp (str:concat "#nyxt-hint-" (identifier hint))))))
        (when el (setf (ps:@ el style "visibility") (ps:lisp state)))))))

(define-parenscript-async dim-hint-prefix (buffer hint prefix-length)
  "Dim the first PREFIX-LENGTH characters of HINT element.
The badge itself stays opaque so the remaining characters stay readable."
  (let ((host (nyxt/ps:qs-id document "nyxt-hints")))
    (when (and host (ps:@ host shadow-root))
      (let* ((shadow (ps:@ host shadow-root))
             (el (nyxt/ps:qs shadow
                             (ps:lisp (str:concat "#nyxt-hint-" (identifier hint))))))
        (when el
          (let ((spans (ps:chain el (query-selector-all "span"))))
            (loop for index from 0 below (ps:@ spans length)
                  for span = (aref spans index)
                  do (if (< index (ps:lisp prefix-length))
                         (ps:chain span class-list (add "nyxt-match-hint"))
                         (ps:chain span class-list (remove "nyxt-match-hint"))))))))))

(defvar *hint-follow-lock* (bt:make-lock "hint-follow"))
(defvar *hint-follow-input* (tg:make-weak-hash-table :test 'eq :weakness :key)
  "Prompt to the input that should follow once the pause elapses.")

(defun hint-follow-pending (prompt input)
  "Return T when PROMPT is still waiting to follow INPUT."
  (let ((pending (gethash prompt *hint-follow-input*)))
    (and (stringp pending) (string-equal input pending))))

(defun cancel-hint-follow (prompt buffer)
  "Drop a pending follow for PROMPT and restore vi-style auto-return."
  (bt:with-lock-held (*hint-follow-lock*)
    (remhash prompt *hint-follow-input*))
  (setf (prompter:auto-return-p prompt)
        (eq :vi (hinting-type (find-mode buffer 'hint-mode)))))

(defun schedule-hint-follow (prompt input)
  "Follow PROMPT after half a second if INPUT is still what the user has typed.
A finished hint such as \"ap\" may be the start of a longer query such as
\"apply\", or of a hint that is still being drawn off-screen."
  (let ((browser (when (boundp '*browser*) *browser*)))
    (bt:with-lock-held (*hint-follow-lock*)
      (when (hint-follow-pending prompt input)
        (setf (prompter:auto-return-p prompt) nil)
        (return-from schedule-hint-follow nil))
      (setf (gethash prompt *hint-follow-input*) input)
      ;; A single exact row would otherwise follow before the pause.
      (setf (prompter:auto-return-p prompt) nil))
    (run-thread "hint-follow"
      (let ((*browser* browser))
        (block hint-follow
          (sleep 1/2)
          (bt:with-lock-held (*hint-follow-lock*)
            (unless (and (hint-follow-pending prompt input)
                         (string-equal input (prompter:input prompt))
                         (not (prompter:returned-p prompt)))
              (when (prompter:returned-p prompt)
                (remhash prompt *hint-follow-input*))
              (return-from hint-follow nil))
            (remhash prompt *hint-follow-input*)
            (setf (prompter:returned-p prompt) t))
          (prompter:run-action-on-return prompt))))))

(define-class hint-source (prompter:source)
  ((prompter:name "Hints")
   (buffer nil :type (maybe buffer))
   (prompter:actions-on-current-suggestion-enabled-p t)
   (prompter:filter-preprocessor
    (lambda (suggestions source input)
      (let* ((buffer (buffer source))
             (mode (find-mode buffer 'hint-mode)))
        (if (eq :vi (hinting-type mode))
            (loop for suggestion in suggestions
                  for hint = (prompter:value suggestion)
                  for hinted-element-id = (nyxt/dom:get-nyxt-id hint)
                  if (str:starts-with-p input
                                        (prompter:attributes-default suggestion)
                                        :ignore-case t)
                    do (set-hint-visibility buffer hint "visible")
                    and do (when (show-hint-scope-p mode)
                             (ps-eval :buffer buffer
                               (nyxt/ps:add-class-nyxt-id hinted-element-id
                                                          "nyxt-element-hint")))
                    and do (dim-hint-prefix buffer hint (length input))
                    and collect suggestion
                  else do (set-hint-visibility buffer hint "hidden")
                       and do (when (show-hint-scope-p mode)
                                (ps-eval :buffer buffer
                                  (nyxt/ps:remove-class-nyxt-id hinted-element-id
                                                                "nyxt-element-hint"))))
            (prompter:delete-inexact-matches suggestions source input)))))
   (prompter:filter
    (lambda (suggestion source input)
      (if (eq :vi (hinting-type (find-mode (buffer source) 'hint-mode)))
          (str:starts-with-p input
                             (prompter:attributes-default suggestion)
                             :ignore-case t)
          (prompter:fuzzy-match suggestion source input))))
   (prompter:filter-postprocessor
    (lambda (suggestions source input)
      (flet ((hint-string (suggestion)
               (or (plump:attribute (prompter:value suggestion) "nyxt-hint") "")))
        (multiple-value-bind (exact rest)
            (sera:partition
             (lambda (suggestion)
               (and (not (str:empty? input))
                    (string-equal input (hint-string suggestion))))
             suggestions)
          ;; A finished two-character hint is one link. Follow it after a short
          ;; pause, so typing can continue into a longer query or an off-screen
          ;; hint that has not been listed yet.
          (if (and (= 2 (length input)) (sera:single exact))
              (progn
                (when-let ((prompt (hint-prompt source)))
                  (schedule-hint-follow prompt input))
                exact)
              (progn
                (when-let ((prompt (hint-prompt source)))
                  (cancel-hint-follow prompt (buffer source)))
                (multiple-value-bind (matching-hints other-hints)
                  (sera:partition
                   (lambda (suggestion)
                     (str:starts-with-p input (hint-string suggestion) :ignore-case t))
                   rest)
                (append exact matching-hints other-hints))))))))
   (prompter:actions-on-current-suggestion nil)
   (prompter:actions-on-marks nil)
   (prompter:actions-on-return nil)))

(defmethod initialize-instance :after ((source hint-source) &key)
  (let* ((buffer (buffer source))
         (mode (and buffer (find-mode buffer 'hint-mode))))
    (when (and mode (eq :emacs (hinting-type mode)))
      (setf (slot-value source 'prompter:actions-on-current-suggestion)
            (list (lambda-command highlight-current-hint* (suggestion)
                    "Highlight hint."
                    (highlight-current-hint buffer
                                            :element suggestion
                                            :scroll nil)))))
    (setf (slot-value source 'prompter:actions-on-marks)
          (list (lambda (marks)
                  (let ((%marks (mapcar (lambda (mark) (str:concat "#nyxt-hint-" (identifier mark)))
                                        marks)))
                    (ps-eval :buffer buffer
                      (let ((host (nyxt/ps:qs-id document "nyxt-hints")))
                        (when (and host (ps:@ host shadow-root))
                          (let ((shadow (ps:@ host shadow-root)))
                            (dolist (marked (nyxt/ps:qsa shadow ".nyxt-mark-hint"))
                              (ps:chain marked class-list (remove "nyxt-mark-hint")))
                            (dolist (mark (ps:lisp (list 'quote %marks)))
                              (let ((element (nyxt/ps:qs shadow mark)))
                                (when element
                                  (ps:chain element class-list (add "nyxt-mark-hint"))))))))))))
          (slot-value source 'prompter:actions-on-return)
          (list 'identity
                (lambda-command click* (elements)
                  (dolist (element (rest elements))
                    (nyxt/dom:click-element buffer element))
                  (nyxt/dom:click-element buffer (first elements))
                  nil)
                (lambda-command focus* (elements)
                  (dolist (element (rest elements))
                    (nyxt/dom:focus-select-element buffer element))
                  (nyxt/dom:focus-select-element buffer (first elements))
                  nil)))))

(export-always 'query-hints)
(defun query-hints (buffer prompt function
                    &key (enable-marks-p t) selector)
  "Prompt for elements matching SELECTOR in BUFFER, hinting them visually.
ENABLE-MARKS-P defines whether several elements can be chosen.
PROMPT is the text to show while prompting for hinted elements.
FUNCTION is the action to perform on the selected elements."
  (when-let*
      ((mode (find-mode buffer 'hint-mode))
       (selector (or selector (hints-selector mode)))
       (result (prompt
                :prompt prompt
                ;; TODO: No need to find the symbol if we move this code (and
                ;; the rest) to the hint-mode package.
                :extra-modes (list (sym:resolve-symbol :hint-prompt-buffer-mode :mode))
                :auto-return-p (eq :vi (hinting-type mode))
                :history nil
                :height (if (eq :vi (hinting-type mode))
                            :fit-to-prompt
                            :default)
                :hide-suggestion-count-p (eq :vi (hinting-type mode))
                :sources (make-instance 'hint-source
                                        :buffer buffer
                                        :enable-marks-p enable-marks-p
                                        :constructor
                                        (lambda (source)
                                          (add-hints :selector selector
                                                     :buffer buffer
                                                     :source source
                                                     :css (style mode)
                                                     :alphabet (hints-alphabet mode)
                                                     :x-placement (x-placement mode)
                                                     :show-hint-scope-p (show-hint-scope-p mode))))
                :after-destructor (lambda ()
                                    (remove-hints :buffer buffer)))))
    (funcall function result)))

(defmethod prompter:object-attributes :around ((element plump:element) (source hint-source))
  `(,@(when (plump:attribute element "nyxt-hint")
        `(("Hint" ,(plump:attribute element "nyxt-hint") (:width 1))))
    ;; Ensure that all of Body and URL are there, even if empty.
    ,@(loop with attributes = (call-next-method)
            for attr in '("Body" "URL")
            for (same-attr val) = (assoc attr attributes :test 'string=)
            if same-attr
              collect `(,same-attr ,val (:width 3))
            else collect `(,attr "" (:width 3)))
    ("Type" ,(str:capitalize (str:string-case
                                 (plump:tag-name element)
                               ("a" "link")
                               ("img" "image")
                               (otherwise (plump:tag-name element))))
            (:width 1))))

(defmethod prompter:object-attributes ((input nyxt/dom:input-element) (source prompter:source))
  (declare (ignore source))
  (when (nyxt/dom:body input)
    `(("Body" ,(str:shorten 80 (nyxt/dom:body input))))))

(defmethod prompter:object-attributes ((textarea nyxt/dom:textarea-element) (source prompter:source))
  (declare (ignore source))
  (when (nyxt/dom:body textarea)
    `(("Body" ,(str:shorten 80 (nyxt/dom:body textarea))))))

(defmethod prompter:object-attributes ((a nyxt/dom:a-element) (source prompter:source))
  (declare (ignore source))
  (append
   (and-let* (((plump:has-attribute a "href"))
              (url-string (plump:attribute a "href")))
     `(("URL" ,url-string)))
   (when (nyxt/dom:body a)
     `(("Body" ,(str:shorten 80 (nyxt/dom:body a)))))))

(defmethod prompter:object-attributes ((button nyxt/dom:button-element) (source prompter:source))
  (declare (ignore source))
  (when (nyxt/dom:body button)
    `(("Body" ,(str:shorten 80 (nyxt/dom:body button))))))

(defmethod prompter:object-attributes ((details nyxt/dom:details-element) (source prompter:source))
  (declare (ignore source))
  (when (nyxt/dom:body details)
    `(("Body" ,(str:shorten 80 (nyxt/dom:body details))))))

(defmethod prompter:object-attributes ((select nyxt/dom:select-element) (source prompter:source))
  (declare (ignore source))
  `(("Body" ,(str:shorten 80 (nyxt/dom:body select)))))

(defmethod prompter:object-attributes ((option nyxt/dom:option-element) (source prompter:source))
  (declare (ignore source))
  `(("Body" ,(nyxt/dom:body option))))

(defmethod prompter:object-attributes ((img nyxt/dom:img-element) (source hint-source))
  (append
   (and-let* (((plump:has-attribute img "href"))
              (url-string (plump:attribute img "href")))
     `(("URL" ,url-string)))
   (when (nyxt/dom:body img)
     `(("Body" ,(str:shorten 80 (nyxt/dom:body img)))))))

(defmethod %follow-hint (buffer (element plump:element))
  (nyxt/dom:click-element buffer element))

(defun ensure-hint-url (buffer element)
  "Return ELEMENT's URL, fetching it from BUFFER when the prompt row does not have it yet."
  (or (url element)
      (let ((href (ps-eval :buffer buffer
                    (let ((el (nyxt/ps:rqs-nyxt-id document
                                                   (ps:lisp (nyxt/dom:get-nyxt-id element)))))
                      (when el
                        (or (and (ps:chain el (get-attribute "href"))
                                 (or (ps:@ el href)
                                     (ps:chain el (get-attribute "href"))))
                            (ps:@ el current-src)
                            (ps:@ el src)
                            ""))))))
        (when (and (stringp href) (not (str:empty? href)))
          (if (typep element 'nyxt/dom:img-element)
              (plump:set-attribute element "src" href)
              (plump:set-attribute element "href" href))
          (url element)))))

(defmethod %follow-hint (buffer (a nyxt/dom:a-element))
  (alex:if-let ((target (ensure-hint-url buffer a)))
    (ffi-buffer-load buffer target)
    (nyxt/dom:click-element buffer a)))

(defmethod %follow-hint (buffer (input nyxt/dom:input-element))
  (str:string-case (plump:attribute input "type")
                   ("button" (nyxt/dom:click-element buffer input))
                   ("radio" (nyxt/dom:check-element buffer input))
                   ("checkbox" (nyxt/dom:check-element buffer input))
                   (otherwise (nyxt/dom:focus-select-element buffer input))))

(defmethod %follow-hint (buffer (textarea nyxt/dom:textarea-element))
  (nyxt/dom:focus-select-element buffer textarea))

(defmethod %follow-hint (buffer (details nyxt/dom:details-element))
  (nyxt/dom:toggle-details-element buffer details))

(define-class options-source (prompter:source)
  ((prompter:name "Options")
   (prompter:filter-preprocessor #'prompter:filter-exact-matches))
  (:export-class-name-p t)
  (:documentation "Prompt source for select tag options."))

(defmethod %follow-hint (buffer (select nyxt/dom:select-element))
  (when (zerop (length (clss:select "option" select)))
    (when-let ((record (find (nyxt/dom:get-nyxt-id select)
                             (fetch-hint-details buffer (list select))
                             :key (lambda (record) (hint-record-field record :id))
                             :test #'string=)))
      (apply-hint-details select record)))
  (and-let* ((options (coerce (clss:select "option" select) 'list))
             (values (prompt :prompt "Value to select"
                             :sources (make-instance 'options-source
                                                     :constructor options
                                                     :enable-marks-p
                                                     (plump:attribute select "multiple")))))
    (dolist (option (mapcar (rcurry #'find options :test #'equalp) values))
      (nyxt/dom:select-option-element buffer option select))))

(defmethod %follow-hint-new-buffer-focus (buffer (a nyxt/dom:a-element))
  (make-buffer-focus :url (ensure-hint-url buffer a)))

(defmethod %follow-hint-new-buffer-focus (buffer (element plump:element))
  (%follow-hint buffer element))

(defmethod %follow-hint-new-buffer (buffer (a nyxt/dom:a-element))
  (make-buffer :url (ensure-hint-url buffer a) :load-url-p t))

(defmethod %follow-hint-new-buffer (buffer (element plump:element))
  (%follow-hint buffer element))

(defmethod %copy-hint-url (buffer (a nyxt/dom:a-element))
  (ffi-buffer-copy buffer (render-url (ensure-hint-url buffer a))))

(defmethod %copy-hint-url (buffer (img nyxt/dom:img-element))
  (ffi-buffer-copy buffer (render-url (ensure-hint-url buffer img))))

(defmethod %copy-hint-url (buffer (element plump:element))
  (declare (ignore buffer))
  (echo "Unsupported operation for <~a> hint: can't copy hint URL."
        (plump:tag-name element)))

(define-command follow-hint (buffer)
  "Follow the top element hint selection in BUFFER."
  (query-hints buffer
               "Select elements"
               (lambda (results)
                 (%follow-hint buffer (first results))
                 (mapcar (curry #'%follow-hint-new-buffer buffer) (rest results)))))

(define-command follow-hint-new-buffer (buffer)
  "Like `follow-hint', but selection is handled in background buffers."
  (query-hints buffer
               "Select elements"
               (lambda (result)
                 (mapcar (curry #'%follow-hint-new-buffer buffer) result))))

(define-command follow-hint-new-buffer-focus (buffer)
  "Like `follow-hint-new-buffer', but switch to the top background buffer."
  (query-hints buffer
               "Select elements"
               (lambda (result)
                 (%follow-hint-new-buffer-focus buffer (first result))
                 (mapcar (curry #'%follow-hint-new-buffer buffer) (rest result)))))

(define-command copy-hint-url (buffer)
  "Save the element hint's URL to the clipboard."
  (query-hints buffer
               "Select element"
               (lambda (result) (%copy-hint-url buffer (first result)))
               :enable-marks-p nil
               :selector "a"))
