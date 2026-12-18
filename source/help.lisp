;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt)

;; Moved here so all the `nyxt-packages' are defined by the moment it's set.
(setf sym:*default-packages* (append '(:nyxt-user) (nyxt-packages)))

(defmacro command-docstring-first-sentence (fn &key (sentence-case-p nil))
  "Print FN first docstring sentence in HTML."
  `(if (fboundp ,fn)
       (spinneret:with-html
         (:span
          (or ,(if sentence-case-p
                   `(sera:ensure-suffix (str:sentence-case (first (ppcre:split "\\.\\s" (documentation ,fn 'function)))) ".")
                   `(sera:ensure-suffix (first (ppcre:split "\\.\\s" (documentation ,fn 'function))) "."))
              (error "Undocumented function ~a." ,fn))))
       (error "~a is not a function." ,fn)))

(defmacro command-information (fn)
  "Print FN keybinding and first docstring sentence in HTML."
  `(spinneret:with-html (:li (:nxref :command ,fn) ": " (command-docstring-first-sentence ,fn))))

(defun list-command-information (fns)
  "Print information over a list of commands in HTML."
  (dolist (i fns)
    (command-information i)))

(defun configure-slot (slot class &key
                                    (type (getf (mopu:slot-properties (find-class class) slot)
                                                :type))
                                    (sources 'prompter:raw-source)
                                    (input "")
                                    (postprocess #'read-from-string))
  "Set value of CLASS' SLOT in `*auto-config-file*'.
Prompt for a new value with prompt SOURCES and type-check
 it against the SLOT's TYPE, if any. CLASS is a class symbol."
  (sera:nlet lp ()
    (let* ((input (prompt
                   :prompt (format nil "Configure slot value ~a" slot)
                   :input input
                   :sources sources))
           (input (if (serapeum:single input)
                      (funcall postprocess (first input))
                      (funcall postprocess input))))
      (cond
        ((and type (not (typep input type)))
         (echo-warning "Type mismatch for ~a: got ~a, expected ~a."
                       slot (type-of input) type)
         (lp))
        (t
         (auto-configure :class-name class :slot slot :slot-value input)
         (echo "Update slot ~s to ~s. You might need to restart to experience the change." slot input))))))

(-> default-new-buffer-url-configuration-form (string) list)
(defun default-new-buffer-url-configuration-form (url-string)
  "Return a `define-configuration' form that sets the homepage to URL-STRING.
The value is a `quri:uri'."
  `(define-configuration browser
     ((default-new-buffer-url (quri:uri ,(render-url (url url-string)))))))

(defun configure-default-new-buffer-url ()
  "Prompt for the homepage and save it in `*auto-config-file*'.
The saved form sets `default-new-buffer-url' to a `quri:uri'."
  (let* ((input (prompt
                 :prompt "Configure slot value default-new-buffer-url"
                 :input (render-url (default-new-buffer-url *browser*))
                 :sources (list
                           (make-instance 'prompter:raw-source
                                          :name "New URL")
                           (make-instance 'global-history-source
                                          :enable-marks-p nil
                                          :actions-on-return #'identity))))
         (selection (if (serapeum:single input)
                        (first input)
                        input))
         (url-string (render-url (url selection))))
    (auto-configure :form (default-new-buffer-url-configuration-form url-string))
    (echo "Update slot ~s to ~s. You might need to restart to experience the change."
          'default-new-buffer-url url-string)))

(-> theme-choice () symbol)
(defun theme-choice ()
  "Symbol of the built-in theme currently in use.
Falls back to `theme:+light-theme+' when the browser theme is not one of
`theme:+themes+'."
  (or (first (find-if (lambda (entry)
                        (eq (theme *browser*)
                            (symbol-value (first entry))))
                      theme:+themes+))
      'theme:+light-theme+))

(-> theme-preview-colors (theme:theme) list)
(defun theme-preview-colors (theme)
  "Colors that sketch THEME, as (TITLE COLOR).
Background and text come first, then primary and action. The other accents are
status colors, so they are left out of the row."
  (list (list "Background" (theme:background-color theme))
        (list "Text" (theme:on-background-color theme))
        (list "Primary" (theme:primary-color theme))
        (list "Action" (theme:action-color theme))))

(-> theme-settings-choices (buffer) null)
(defun theme-settings-choices (buffer)
  "Write radios for the built-in themes, in `theme:+themes+' order.
Each radio shows the theme name and a square for every color from
`theme-preview-colors'. Choosing one saves that theme with `auto-configure'."
  (let ((selected (theme-choice)))
    (spinneret:with-html
      (:div :class "theme-choices"
            :role "radiogroup"
            :aria-label "Interface theme"
            (dolist (entry theme:+themes+)
              (destructuring-bind (symbol label) entry
                (let* ((theme (symbol-value symbol))
                       (form (list 'define-configuration 'browser
                                   (list (list 'theme symbol))))
                       (apply-theme (lambda ()
                                      (auto-configure :form form))))
                  (:label :class "theme-choice"
                          (:input :class "radio-input"
                                  :type "radio"
                                  :name "theme"
                                  :value (prini-to-string symbol)
                                  :checked (eq symbol selected)
                                  :onchange (ps:ps
                                             (nyxt/ps:lisp-eval
                                              (:title "theme choice"
                                               :buffer buffer)
                                              (funcall apply-theme))))
                          (:div :class "theme-name" label)
                          (:div :class "theme-swatches"
                                :aria-hidden "true"
                                (dolist (swatch (theme-preview-colors theme))
                                  (destructuring-bind (title color) swatch
                                    (:div :class "theme-swatch"
                                          :title title
                                          :style (format nil "background-color:~a"
                                                         color)))))))))))))

(-> configured-default-panels () list)
(defun configured-default-panels ()
  "Return the `default-panels' value a new window receives.
The saved configuration wins. Otherwise the current window's slot does."
  (let* ((config (ignore-errors (files:content *auto-config-file*)))
         (class-form (find-if (lambda (form)
                                (and (class-form-p form)
                                     (eq (class-name form) 'window)))
                              config))
         (slot-form (when class-form
                      (find-if (lambda (form)
                                 (and (slot-form-p form)
                                      (eq (name form) 'default-panels)))
                               (forms class-form)))))
    (cond (slot-form
           (let ((value (value slot-form)))
             (if (and (consp value) (eq (first value) 'quote))
                 (second value)
                 value)))
          ((current-window) (default-panels (current-window)))
          (t '()))))

(-> panel-class-name-string (symbol) string)
(defun panel-class-name-string (class-name)
  "Return the name of CLASS-NAME as Settings prints it."
  (prini-to-string class-name :package (find-package :nyxt)))

(-> panel-class-named (string) (maybe symbol))
(defun panel-class-named (name)
  "Return the panel class whose Settings name is NAME."
  (first (find name *panels*
               :key (lambda (entry)
                      (panel-class-name-string (first entry)))
               :test #'string=)))

(-> save-default-panels (list) t)
(defun save-default-panels (panels)
  "Store PANELS as the panels a new window opens.
Each entry is (CLASS SIDE). The relative order of one side is the order
those panels appear on that side."
  (hooks:add-hook (customize-hook (find-class 'window))
                  (make-instance 'hooks:handler
                                 :name 'configure-default-panels
                                 :fn (lambda (window)
                                       (setf (default-panels window) panels))))
  (auto-configure :class-name 'window
                  :slot 'default-panels
                  :slot-value (if panels
                                  `(quote ,panels)
                                  nil))
  nil)

(-> panel-title (symbol) string)
(defun panel-title (class-name)
  "Return the Settings name of CLASS-NAME."
  (or (second (find class-name *panels* :key #'first)) ""))

(-> panel-chip (symbol keyword) null)
(defun panel-chip (class-name side)
  "Write the chip for CLASS-NAME on SIDE.
SIDE is `:left', `:right', or `:off'."
  (spinneret:with-html
    (:button :class (if (eq side :off) "chip quiet" "chip")
             :type "button"
             :draggable "true"
             :data-panel (panel-class-name-string class-name)
             :data-side (string-downcase side)
             :title "Drag to move."
             (panel-title class-name)))
  nil)

(-> unplaced-panel-classes (list) list)
(defun unplaced-panel-classes (configured)
  "Return known panel classes that CONFIGURED does not place, by title."
  (let ((placed (mapcar #'first configured)))
    (sort (loop for (class) in *panels*
                unless (member class placed)
                  collect class)
          #'string-lessp
          :key #'panel-title)))

(-> panel-settings-rows () null)
(defun panel-settings-rows ()
  "Write the Left and Right panel stacks for Settings.
Each stack runs from top to bottom in the order panels were added.
Panels in neither stack are listed underneath."
  (let* ((configured (configured-default-panels))
         (known (lambda (class) (find class *panels* :key #'first)))
         (on-side (lambda (side)
                    (loop for (class entry-side) in configured
                          when (and (eq entry-side side) (funcall known class))
                            collect class))))
    (spinneret:with-html
      (:tr :class "group"
           (:th :colspan 2 :scope "rowgroup" "Panels"))
      (:tr
       (:td :class "panel-layout" :colspan 2
            (:div :class "panel-layout"
                  (:div :class "sides"
                        (:div :class "side left"
                              (:div :class "label" "Left")
                              (:div :class "stack"
                                    (dolist (class-name (funcall on-side :left))
                                      (panel-chip class-name :left))))
                        (:div :class "side right"
                              (:div :class "label" "Right")
                              (:div :class "stack"
                                    (dolist (class-name (funcall on-side :right))
                                      (panel-chip class-name :right)))))
                  (:div :class "unplaced"
                        (:div :class "chips"
                              (dolist (class-name (unplaced-panel-classes configured))
                                (panel-chip class-name :off)))))))))
  nil)

(-> panel-side-names (buffer string) (values list boolean))
(defun panel-side-names (buffer side)
  "Return panel names in document order for SIDE.
The second value is NIL when BUFFER's page could not be read."
  (let ((value (handler-case
                   (ffi-buffer-evaluate-javascript
                    buffer
                    (ps:ps
                      ((lambda ()
                         (let ((layout (ps:chain document (query-selector ".panel-layout"))))
                           (if layout
                               (ps:chain
                                (ps:chain *array
                                          (from (ps:chain layout
                                                          (query-selector-all
                                                           (ps:lisp
                                                            (format nil ".side.~a .chip" side)))))
                                          (map (lambda (chip)
                                                 (ps:@ chip dataset panel))))
                                (join "||"))
                               "missing"))))))
                 (error ()
                   nil))))
    (cond ((equal value "missing")
           (values '() nil))
          ((stringp value)
           (values (if (string= value "")
                       '()
                       (str:split "||" value))
                   t))
          (t (values '() nil)))))

(-> save-panel-row-order (buffer) t)
(defun save-panel-row-order (buffer)
  "Store the left and right chip order of BUFFER as `default-panels'.
A chip that is not shown is left out. A read that names an unknown panel
is ignored."
  (multiple-value-bind (left left-ok) (panel-side-names buffer "left")
    (multiple-value-bind (right right-ok) (panel-side-names buffer "right")
      (when (and left-ok right-ok)
        (let* ((configured (configured-default-panels))
               (unknown (remove-if (lambda (entry)
                                     (find (first entry) *panels* :key #'first))
                                   configured))
               (classes (mapcar #'panel-class-named (append left right)))
               (panels (append (mapcar (lambda (class) (list class :left))
                                       (subseq classes 0 (length left)))
                               (mapcar (lambda (class) (list class :right))
                                       (subseq classes (length left)))
                               unknown)))
          (when (and (every #'identity classes)
                     (= (length classes)
                        (length (remove-duplicates classes)))
                     (not (equal panels configured)))
            (save-default-panels panels))))))
  nil)

(-> panel-drag-script (buffer) string)
(defun panel-drag-script (buffer)
  "Return the script that moves panels between the Left and Right stacks.
A chip dropped on a stack joins it from the top down. A chip dropped
outside both stacks is left out. Dropping saves that arrangement."
  (ps:ps
    ((lambda ()
       (let* ((layout (ps:chain document (query-selector ".panel-layout")))
              (dragging nil)
              (home-parent nil)
              (home nil)
              (home-side nil)
              (committed nil)
              (place
               (lambda (event)
                 (when (and dragging (ps:@ event target))
                   (let ((side (ps:chain event target (closest ".side"))))
                     (cond
                       (side
                        (let* ((stack (ps:chain side (query-selector ".stack")))
                               (chips (ps:chain *array
                                                (from (ps:chain stack
                                                                (query-selector-all ".chip")))
                                                (filter (lambda (chip)
                                                          (not (eq chip dragging))))))
                               (before nil)
                               (found nil))
                          (dotimes (i (length chips))
                            (unless found
                              (let* ((chip (aref chips i))
                                     (box (ps:chain chip (get-bounding-client-rect))))
                                (when (< (ps:@ event client-y)
                                         (+ (ps:@ box top) (/ (ps:@ box height) 2)))
                                  (setf before chip
                                        found t)))))
                          (ps:chain stack (insert-before dragging before))
                          (setf (ps:@ dragging dataset side)
                                (if (ps:chain side class-list (contains "left"))
                                    "left"
                                    "right"))))
                       ((ps:chain event target (closest ".unplaced"))
                        (let ((bin (ps:chain layout (query-selector ".unplaced .chips"))))
                          (unless (eq (ps:@ dragging parent-node) bin)
                            (ps:chain bin (append-child dragging))
                            (setf (ps:@ dragging dataset side) "off")))))))))))
         (when (and layout (not (ps:@ layout dataset order)))
           (setf (ps:@ layout dataset order) "1")
           (ps:chain layout
                     (add-event-listener
                      "dragstart"
                      (lambda (event)
                        (let ((chip (and (ps:@ event target)
                                         (ps:chain event target (closest ".chip")))))
                          (when chip
                            (setf dragging chip
                                  home-parent (ps:@ chip parent-node)
                                  home (ps:@ chip next-sibling)
                                  home-side (ps:@ chip dataset side)
                                  committed nil)
                            (ps:chain chip class-list (add "dragging"))
                            (setf (ps:@ event data-transfer effect-allowed) "move")
                            (ps:chain event data-transfer
                                      (set-data "text/plain" (ps:@ chip dataset panel))))))))
           (ps:chain layout
                     (add-event-listener
                      "dragover"
                      (lambda (event)
                        (when dragging
                          (ps:chain event (prevent-default))
                          (setf (ps:@ event data-transfer drop-effect) "move")
                          (place event)))))
           (ps:chain layout
                     (add-event-listener
                      "drop"
                      (lambda (event)
                        (ps:chain event (prevent-default))
                        (when dragging
                          (setf committed t)
                          (ps:chain dragging class-list (remove "dragging"))
                          (nyxt/ps:lisp-eval
                           (:title "panel order"
                            :buffer buffer)
                           (save-panel-row-order buffer))))))
           (ps:chain layout
                     (add-event-listener
                      "dragend"
                      (lambda (event)
                        (when dragging
                          (unless committed
                            (setf (ps:@ dragging dataset side) home-side)
                            (ps:chain home-parent (insert-before dragging home)))
                          (ps:chain dragging class-list (remove "dragging"))
                          (setf dragging nil
                                committed nil))))))))))

(-> install-panel-drag (buffer) t)
(defun install-panel-drag (buffer)
  "Start the panel-order drag on BUFFER.
The settings page is written with `html-write', so a script tag in the page
does not run."
  (ffi-buffer-evaluate-javascript-async buffer (panel-drag-script buffer))
  nil)

(defmethod on-signal-load-finished ((mode nyxt/mode/help:help-mode) url title)
  "Start the panel-order drag once the settings page is in place."
  (declare (ignore title))
  (when (eq 'common-settings (internal-page-name url))
    (install-panel-drag (buffer mode)))
  url)

(define-internal-page-command-global common-settings (&key (section 'keybindings))
    (buffer "*Settings*" 'nyxt/mode/help:help-mode)
  "Display an interface to tweak frequently sought-after user options.
The changes are saved to `*auto-config-file*', and persist from one Nyxt session
to the next."
  (declare (ignorable section))
  (let ((homepage (default-new-buffer-url *browser*)))
    (spinneret:with-html-string
      (:nstyle
        `(body
          :padding-left "12px"
          :padding-top "2px"
          :color-scheme ,(if (theme:dark-p theme:theme) "dark" "light"))
        '("h1"
          :margin-bottom "17px")
        `("p.lead"
          :margin "0"
          :font-size "17px"
          :line-height "24px"
          :color ,theme:primary-color)
        '(.page
          :max-width "800px")
        '("table.settings"
          :width "100%"
          :margin "0"
          :border "none"
          :border-radius "0"
          :border-collapse "separate"
          :border-spacing "0"
          :table-layout "auto")
        `("table.settings th, table.settings td"
          :border "none"
          :border-radius "0"
          :background-color "transparent"
          :color ,theme:on-background-color
          :font-size "17px"
          :font-weight "400"
          :line-height "24px"
          :text-align "left"
          :vertical-align "middle"
          :padding "0")
        '("table.settings td.setting"
          :height "55px"
          :padding "7px 17px 7px 0"
          :max-width "0"
          :width "100%"
          :overflow "hidden"
          :vertical-align "top")
        '("table.settings td.setting span"
          :display "block"
          :overflow "hidden"
          :text-overflow "ellipsis"
          :white-space "nowrap")
        '("table.settings td.setting span.name"
          :height "24px"
          :font-size "17px"
          :line-height "24px")
        `("table.settings td.setting span.detail"
          :height "17px"
          :font-size "11px"
          :line-height "17px"
          :color ,theme:primary-color)
        '("table.settings td.control"
          :width "1%"
          :height "55px"
          :padding "0"
          :text-align "right"
          :white-space "nowrap"
          :overflow "visible")
        `("table.settings tbody td"
          :box-shadow ,(format nil "inset 0 -1px 0 ~a" theme:background-color-))
        '("table.settings tbody tr:last-child td"
          :box-shadow "none")
        '("table.settings tbody tr:has(+ tr.group) td"
          :box-shadow "none")
        `("table.settings tr.group th"
          :height "auto"
          :padding "55px 0 7px"
          :font-size "24px"
          :font-weight "600"
          :line-height "37px"
          :color ,theme:on-background-color
          :background-color "transparent"
          :box-shadow "none"
          :overflow "visible"
          :white-space "normal")
        '("table.settings tbody tr.group:first-of-type th"
          :padding-top "17px")
        `("table.settings .radio-div"
          :display "inline-flex"
          :align-items "center"
          :height "28px"
          :margin "0"
          :padding "2px"
          :border-radius "7px"
          :background-color ,theme:background-color-
          :vertical-align "middle")
        `("table.settings .radio-label"
          :position "relative"
          :display "inline-flex"
          :align-items "center"
          :height "24px"
          :margin "0"
          :padding "0 11px"
          :border-radius "5px"
          :font-size "17px"
          :font-weight "400"
          :line-height "24px"
          :color ,theme:on-background-color
          :cursor "pointer"
          :user-select "none")
        '("table.settings .radio-input"
          :position "absolute"
          :width "1px"
          :height "1px"
          :margin "0"
          :opacity "0")
        `("table.settings .radio-label:has(.radio-input:checked)"
          :background-color ,theme:background-color+
          :font-weight "600")
        `("table.settings .radio-label:has(.radio-input:focus-visible)"
          :outline "2px solid"
          :outline-color ,theme:action-color
          :outline-offset "1px")
        '("table.settings td.panel-layout"
          :height "auto"
          :max-width "none"
          :width "100%"
          :overflow "visible"
          :padding "0 0 7px")
        '("table.settings .sides"
          :display "flex"
          :align-items "stretch"
          :gap "17px")
        '("table.settings .side"
          :flex "1 1 0"
          :min-width "0"
          :display "flex"
          :flex-direction "column")
        `("table.settings .side .label"
          :margin "0 0 7px"
          :font-size "17px"
          :font-weight "600"
          :line-height "24px"
          :color ,theme:on-background-color)
        `("table.settings .stack"
          :display "flex"
          :flex-direction "column"
          :align-items "stretch"
          :gap "7px"
          :box-sizing "border-box"
          :min-height "55px"
          :margin "0"
          :padding "7px"
          :border-radius "7px"
          :background-color ,theme:background-color-)
        '("table.settings .stack button.chip"
          :width "100%"
          :justify-content "flex-start"
          :box-sizing "border-box")
        '("table.settings .unplaced"
          :margin-top "17px")
        '("table.settings .unplaced .chips"
          :display "flex"
          :flex-wrap "wrap"
          :align-items "center"
          :gap "7px"
          :min-height "28px")
        `("table.settings button.chip"
          :appearance "none"
          :display "inline-flex"
          :align-items "center"
          :flex "none"
          :height "28px"
          :margin "0"
          :padding "0 11px"
          :border "none"
          :border-radius "7px"
          :background-color ,theme:button-color
          :box-shadow ,(format nil "inset 0 0 0 1px ~a" theme:background-color-)
          :color ,theme:on-background-color
          :font-size "17px"
          :font-weight "400"
          :line-height "24px"
          :cursor "grab"
          :user-select "none")
        `("table.settings button.chip.quiet"
          :background-color "transparent")
        `("table.settings button.chip:hover"
          :background-color ,theme:button-color-)
        `("table.settings button.chip.quiet:hover"
          :background-color ,theme:background-color-)
        `("table.settings button.chip:focus-visible"
          :outline "2px solid"
          :outline-color ,theme:action-color
          :outline-offset "2px")
        '("table.settings button.chip.dragging"
          :opacity "0.45")
        `("table.settings button.button"
          :appearance "none"
          :display "inline-flex"
          :align-items "center"
          :justify-content "center"
          :height "28px"
          :margin "0"
          :padding "0 11px"
          :border "none"
          :border-radius "7px"
          :background-color ,theme:button-color
          :box-shadow ,(format nil "inset 0 0 0 1px ~a" theme:background-color-)
          :color ,theme:on-background-color
          :font-size "17px"
          :font-weight "400"
          :line-height "24px"
          :cursor "pointer")
        `("table.settings button.button:hover"
          :background-color ,theme:button-color-)
        `("table.settings button.button:focus-visible"
          :outline "2px solid"
          :outline-color ,theme:action-color
          :outline-offset "2px")
        '("table.settings td.setting.theme-setting"
          :height "auto"
          :max-width "none"
          :width "100%"
          :overflow "visible"
          :padding "7px 0")
        '("table.settings .theme-choices"
          :display "flex"
          :flex-direction "column"
          :width "100%"
          :margin-top "7px")
        '("table.settings .theme-choice"
          :display "flex"
          :justify-content "space-between"
          :align-items "center"
          :position "relative"
          :box-sizing "border-box"
          :width "100%"
          :height "28px"
          :margin "0"
          :padding "0 11px"
          :border-radius "7px"
          :cursor "pointer"
          :user-select "none")
        '("table.settings .theme-name"
          :font-size "17px"
          :font-weight "400"
          :line-height "24px"
          :text-align "left"
          :white-space "nowrap")
        '("table.settings .theme-swatches"
          :display "flex"
          :align-items "center"
          :gap "7px"
          :margin-left "auto")
        '("table.settings .theme-swatch"
          :width "17px"
          :height "17px"
          :flex "none"
          :border-radius "5px"
          :box-shadow "inset 0 0 0 1px color-mix(in srgb, currentColor 20%, transparent)")
        `("table.settings .theme-choice:hover"
          :background-color ,theme:background-color-)
        `("table.settings .theme-choice:has(.radio-input:checked)"
          :background-color ,theme:background-color-)
        `("table.settings .theme-choice:has(.radio-input:checked) .theme-name"
          :font-weight "600")
        `("table.settings .theme-choice:has(.radio-input:focus-visible)"
          :outline "2px solid"
          :outline-color ,theme:action-color
          :outline-offset "1px"))
      (:div :class "page"
            (:h1 "Settings")
            (:p :class "lead" "These settings apply on restart.")
            (:table :class "settings"
                    (:tbody
                     (:tr :class "group"
                          (:th :colspan 2 :scope "rowgroup" "Keyboard"))
                     (:tr
                      (:td :class "setting"
                           (:span :class "name" "Keybindings")
                           (:span :class "detail" "The keys new buffers start with."))
                      (:td :class "control"
                           (:nradio
                            :name "keyscheme"
                            :checked (cond ((find "nyxt/mode/vi" (default-modes buffer)
                                                  :key #'uiop:symbol-package-name
                                                  :test #'string-equal)
                                            'vi)
                                           ((find "nyxt/mode/emacs" (default-modes buffer)
                                                  :key #'uiop:symbol-package-name
                                                  :test #'string-equal)
                                            'emacs)
                                           (t 'cua))
                            :buffer buffer
                            '(cua "CUA"
                              (nyxt::auto-configure
                               :form '(define-configuration (input-buffer)
                                       ((default-modes (remove-if (lambda (m)
                                                                    (find (symbol-name m)
                                                                          '("EMACS-MODE"
                                                                            "VI-NORMAL-MODE"
                                                                            "VI-INSERT-MODE")
                                                                          :test #'string=))
                                                        %slot-value%))))))
                            '(emacs "Emacs"
                              (nyxt::auto-configure
                               :form '(define-configuration (input-buffer)
                                       ((default-modes (pushnew 'nyxt/mode/emacs:emacs-mode
                                                                %slot-value%))))))
                            '(vi "vi"
                              (progn
                                (nyxt::auto-configure
                                 :form '(define-configuration (input-buffer)
                                         ((default-modes (pushnew 'nyxt/mode/vi:vi-normal-mode
                                                                  %slot-value%)))))
                                (nyxt::auto-configure
                                 :form '(define-configuration (prompt-buffer)
                                         ((default-modes (pushnew 'nyxt/mode/vi:vi-insert-mode
                                                                  %slot-value%))))))))))
                     (:tr :class "group"
                          (:th :colspan 2 :scope "rowgroup" "Appearance"))
                     (:tr
                      (:td :class "setting theme-setting" :colspan 2
                           (:span :class "name" "Interface")
                           (:span :class "detail" "Nyxt's own pages and prompts.")
                           (theme-settings-choices buffer)))
                     (:tr
                      (:td :class "setting"
                           (:span :class "name" "Webpages")
                           (:span :class "detail" "Pages you visit."))
                      (:td :class "control"
                           (:nradio
                            :name "darken"
                            :checked (if (find 'nyxt/mode/style:dark-mode
                                               (default-modes buffer))
                                         'dark
                                         'auto)
                            :buffer buffer
                            '(auto "Default"
                              (nyxt::auto-configure
                               :form '(define-configuration (web-buffer)
                                       ((default-modes (remove-if (lambda (m)
                                                                    (string= (symbol-name m)
                                                                             "DARK-MODE"))
                                                        %slot-value%))))))
                            '(dark "Darkened"
                              (nyxt::auto-configure
                               :form '(define-configuration (web-buffer)
                                       ((default-modes (pushnew 'nyxt/mode/style:dark-mode
                                                                %slot-value%)))))))))
                     (:tr
                      (:td :class "setting"
                           (:span :class "name" "Buffer tabs")
                           (:span :class "detail" "Open buffers in the status bar."))
                      (:td :class "control"
                           (:nradio
                            :name "buffer-tabs"
                            :checked (if (show-tabs-p (status-buffer (or (window buffer)
                                                                         (current-window))))
                                         'shown
                                         'hidden)
                            :buffer buffer
                            '(shown "Shown"
                              (progn
                                (nyxt::auto-configure
                                 :form '(define-configuration status-buffer
                                         ((show-tabs-p t))))
                                (dolist (window (window-list))
                                  (setf (show-tabs-p (status-buffer window)) t)
                                  (print-status (status-buffer window)))))
                            '(hidden "Hidden"
                              (progn
                                (nyxt::auto-configure
                                 :form '(define-configuration status-buffer
                                         ((show-tabs-p nil))))
                                (dolist (window (window-list))
                                  (setf (show-tabs-p (status-buffer window)) nil)
                                  (print-status (status-buffer window))))))))
                     (:tr :class "group"
                          (:th :colspan 2 :scope "rowgroup" "Buffers"))
                     (:tr
                      (:td :class "setting"
                           (:span :class "name" "Homepage")
                           (:span :class "detail"
                                  :title (render-url homepage)
                                  (if (quri:uri= (url homepage) (url (nyxt-url 'new)))
                                      "Nyxt's home screen"
                                      (render-url homepage))))
                      (:td :class "control"
                           (:nbutton
                            :text "Set default URL"
                            :title "Choose the address a new buffer opens."
                            :buffer buffer
                            '(nyxt::configure-default-new-buffer-url))))
                     (:tr
                      (:td :class "setting"
                           (:span :class "name" "Modes")
                           (:span :class "detail" "Started on every new buffer."))
                      (:td :class "control"
                           (:nbutton
                            :text "Set default modes"
                            :title "Choose the modes a new buffer starts with."
                            :buffer buffer
                            `(nyxt::configure-slot 'default-modes 'buffer
                              :sources (make-instance
                                        'mode-source
                                        :marks (default-modes ,buffer))
                              :postprocess (lambda (modes)
                                             `(quote ,(uiop:ensure-list modes)))
                              :type 'cons)))
                     (panel-settings-rows))))))))

(defun tls-help (buffer url)
  "Helper function invoked upon TLS certificate errors."
  (setf (status buffer) :failed)
  (html-set
   (spinneret:with-html-string
     (:nstyle
      (style buffer)
      (notice-css theme:primary-color
                  theme:on-background-color
                  theme:monospace-font-family))
     (:h1 "Certificate error")
     (:p :class "detail" (render-url url))
     (:p :class "summary"
         "The address you are trying to visit has an invalid
certificate. Nyxt refuses to establish a secure connection
to a host with an erroneous certificate (e.g. self-signed ones). This
could mean that the address you are attempting the access is
compromised."))
   buffer))

(-> network-error-html (buffer string) (values string &optional))
(export-always 'network-error-html)
(defun network-error-html (buffer url-string)
  "Return the page shown when URL-STRING could not be loaded in BUFFER."
  (spinneret:with-html-string
    (:doctype)
    (:html
     (:head
      (:title "Page could not be loaded")
      (:nstyle
       (style buffer)
       (notice-css theme:primary-color
                   theme:on-background-color
                   theme:monospace-font-family)))
     (:body
      (:h1 "Page could not be loaded")
      (:p :class "detail" url-string)
      (:p :class "summary"
          "Try again in a moment, maybe the site will be available again.")
      (:p :class "summary"
          "If the problem persists for every site, check your Internet connection.")
      (:p :class "summary"
          (str:concat "Make sure the URL is valid."
                      (when (quri:uri-https-p (quri:uri url-string))
                        " If this site does not support HTTPS, try with HTTP (insecure).")))))))

(define-command nyxt-version ()
  "Display the version of Nyxt in the `message-buffer'.
The value is saved to clipboard."
  (copy-to-clipboard +version+)
  (echo "Version ~a" +version+))

(define-internal-page-command-global new ()
    (buffer "*New buffer*")
  "Display a page suitable as `default-new-buffer-url'."
  ;; The logo and the two actions are one group. Each action is a 37px
  ;; control with its shortcut on the right; the two stack 17px apart, and
  ;; the logo is that same 91px so the square stays the height of the
  ;; buttons. The page list starts one step (37px) below that group. Content
  ;; and the corner credit share that same 37px inset.
  (labels ((command-row (heading detail description command)
             "Present COMMAND as a name plus its binding."
             (spinneret:with-html
               (:li
                 (:a :href "#"
                     :title description
                     :onclick (ps:ps
                                (ps:chain event (prevent-default))
                                (nyxt/ps:lisp-eval
                                 (:title heading
                                  :buffer buffer)
                                 (funcall command))
                                nil)
                     (:span heading)
                     (:span detail)))))
           (page-row (heading detail description url)
             "Present URL as a name plus a short description."
             (spinneret:with-html
               (:li
                 (:a :href url
                     :title description
                     (:span heading)
                     (:span detail))))))
    (spinneret:with-html-string
      (:nstyle
        `(body
          :min-height "100vh"
          :padding "10px"
          :padding-bottom "128px"
          :background-color ,(if (theme:dark-p theme:theme)
                                 theme:background-color
                                 theme:background-color+))
        `(.start
          :display "flex"
          :align-items "center"
          :margin "0 0 37px")
        `(.logo
          :color ,theme:logo-color
          :width "91px"
          :height "91px"
          :flex "none"
          :margin-right "17px")
        '(".logo svg"
          :display "block"
          :width "91px"
          :height "91px"
          :border-radius "7px")
        `(".logo svg path"
          :fill ,theme:on-logo-color)
        '(.actions
          :display "flex"
          :flex-direction "column"
          :align-items "stretch"
          :gap "17px")
        `("button.set-url, button.execute-command"
          :appearance "none"
          :display "flex"
          :align-items "center"
          :justify-content "space-between"
          :gap "17px"
          :box-sizing "border-box"
          :height "37px"
          :margin "0"
          :padding "0 17px"
          :border "none"
          :border-radius "7px"
          :background-color ,theme:button-color
          :color ,theme:on-background-color
          :font-size "17px"
          :font-weight "400"
          :line-height "24px"
          :white-space "nowrap"
          :cursor "pointer"
          :opacity "1")
        `("button.set-url"
          :background-image ,(format nil "linear-gradient(~a, ~a)"
                                     theme:action-color theme:action-color)
          :background-size "calc(100% - 14px) 3px"
          :background-repeat "no-repeat"
          :background-position "center bottom")
        `("button.set-url:hover, button.execute-command:hover, button.set-url:active, button.execute-command:active"
          :background-color ,theme:button-color-
          :opacity "1")
        `("button.set-url:focus-visible, button.execute-command:focus-visible"
          :outline "2px solid"
          :outline-color ,theme:action-color
          :outline-offset "2px"
          :opacity "1")
        `("button.set-url .binding, button.execute-command .binding"
          :flex "none"
          :font-size "11px"
          :font-weight "400"
          :line-height "17px"
          :color ,theme:primary-color)
        `(.copyright
          :position "fixed"
          :z-index "1"
          :right "37px"
          :bottom "37px"
          :margin "0"
          :text-align "right"
          :font-size "17px"
          :line-height "24px"
          :color ,theme:on-background-color)
        `(.program-name
          :color ,theme:action-color
          :font-size "24px"
          :font-weight "600"
          :line-height "24px"))
      (:div :class "start"
            (:div :class "logo" (:raw (glyph-logo *browser*)))
            (:div :class "actions"
                  (:button :class "set-url"
                           :type "button"
                           :title "Open an address."
                           :onclick (ps:ps
                                      (nyxt/ps:lisp-eval
                                       (:title "Set URL"
                                        :buffer buffer)
                                       (set-url buffer)))
                           "Set URL"
                           (:span :class "binding" (binding-keys 'set-url :buffer buffer)))
                  (:button :class "execute-command"
                           :type "button"
                           :title "Run a command by name."
                           :onclick (ps:ps
                                      (nyxt/ps:lisp-eval
                                       (:title "Execute command"
                                        :buffer buffer)
                                       (execute-command buffer)))
                           "Execute command"
                           (:span :class "binding" (binding-keys 'execute-command :buffer buffer)))))
      (:ul :class "list"
           (page-row "Bookmarks"
                     "Saved pages"
                     "View all bookmarks."
                     (nyxt-url 'nyxt/mode/bookmark:list-bookmarks))
           (page-row "History"
                     "Pages you have visited"
                     "List history."
                     (nyxt-url 'nyxt/mode/history:list-history))
           (page-row "Buffers"
                     "Open pages"
                     "List all buffers."
                     (nyxt-url 'nyxt/mode/buffer-listing:list-buffers))
           (page-row "Downloads"
                     "Files from this session"
                     "View downloads for the current session."
                     (nyxt-url 'nyxt/mode/download:list-downloads))
           (when-let* ((package (find-package :nyxt/renderer/cef))
                       (command (find-symbol "LIST-WEB-EXTENSIONS" package)))
             (page-row "Web extensions"
                       "Install and remove"
                       "Install a directory, a package, or the page you are viewing."
                       (nyxt-url command)))
           (page-row "Annotations"
                     "Notes on pages"
                     "Show annotations for all pages."
                     (nyxt-url 'nyxt/mode/annotate:show-annotations))
           (page-row "Manual"
                     "Documentation"
                     "Detailed Nyxt documentation, including configuration guides."
                     (nyxt-url 'manual))
           (page-row "Settings"
                     "Shortcuts and homepage"
                     "Set keyboard shortcuts or the homepage URL."
                     (nyxt-url 'common-settings))
           (page-row "Keyboard shortcuts"
                     "Bindings for this buffer"
                     "List all keyboard shortcuts for the current buffer."
                     (nyxt-url 'describe-bindings :buffer-id (id buffer)))
           #+(and unix (not darwin))
           (when (appimage-p)
             (command-row "Install desktop shortcut"
                          nil
                          "Install a desktop entry so Nyxt can be started from your launcher."
                          #'add-desktop-entry)))
      (:p :class "copyright"
          (:span :class "program-name" "Nyxt")
          (format nil " ~a (~a)" +version+ (name *renderer*))
          (:br)
          (format nil "Atlas Engineer, 2018-~a"
                  (time:timestamp-year (time:now)))))))

(define-internal-page-command-global manual ()
    (buffer "*Manual*" 'nyxt/mode/help:help-mode)
  "Display Nyxt manual."
  (spinneret:with-html-string
    (:nstyle
      '(body :max-width "80ch")
      `("a, .link"
        :color ,theme:heading-color))
    (:h1 "Nyxt Manual")
    (:ntoc
      (tutorial-content)
      (manual-content buffer))))

(define-internal-page-command-global tutorial ()
    (buffer "*Tutorial*" 'nyxt/mode/help:help-mode)
  "Display Nyxt tutorial."
  (spinneret:with-html-string
    (:nstyle
      '(body :max-width "80ch")
      `("a, .link"
        :color ,theme:heading-color))
    (:h1 "Nyxt tutorial")
    (:p "The following tutorial introduces core concepts and
basic usage.  For more details, especially regarding configuration, see
the " (:code (:a.link :href (nyxt-url 'manual) "manual")) ".")
    (tutorial-content)))

(define-internal-page-command-global show-system-information ()
    (buffer "*System information*")
  "Display information about the currently running Nyxt system.

It is of particular interest when reporting bugs.  The content is saved to
clipboard."
  (let* ((*print-length* nil)
         (*print-pretty* nil)
         (nyxt-information (system-information))
         (lines (remove-if #'uiop:emptyp (sera:lines nyxt-information)))
         (facts (loop for line in lines
                      for colon = (position #\: line)
                      when (and colon
                                (not (str:starts-with-p "Features:" line)))
                        collect (list (subseq line 0 colon)
                                      (str:trim (subseq line (1+ colon))))))
         (features (alex:when-let ((line (find-if (lambda (line)
                                                    (str:starts-with-p "Features:" line))
                                                  lines)))
                     (str:trim (subseq line (length "Features:"))))))
    (prog1
        (spinneret:with-html-string
          (:nstyle
            '(h1
              :margin "0")
            `(.note
              :margin "7px 0 0"
              :font-size "11px"
              :line-height "17px"
              :color ,theme:primary-color)
            '(ul.facts
              :list-style "none"
              :margin "17px -17px 0"
              :padding "0")
            '("ul.facts > li"
              :position "relative"
              :box-sizing "border-box"
              :height "55px"
              :margin "0"
              :padding "7px 17px")
            `("ul.facts > li:not(:last-child)::after"
              :content ""
              :position "absolute"
              :right "17px"
              :bottom "0"
              :left "17px"
              :height "1px"
              :background-color ,theme:background-color-)
            '("ul.facts span"
              :display "block"
              :overflow "hidden"
              :text-overflow "ellipsis"
              :white-space "nowrap")
            '("ul.facts span.name"
              :height "24px"
              :font-size "17px"
              :line-height "24px")
            `("ul.facts span.value"
              :height "17px"
              :font-size "11px"
              :line-height "17px"
              :color ,theme:primary-color)
            `(h2
              :margin "55px 0 7px"
              :font-size "24px"
              :font-weight "600"
              :line-height "37px"
              :color ,theme:on-background-color)
            `(.features
              :margin "0"
              :font-family ,theme:monospace-font-family
              :font-size "11px"
              :line-height "17px"
              :overflow-wrap "anywhere"
              :color ,theme:primary-color))
          (:h1 "System information")
          (:p :class "note" "Saved to the clipboard.")
          (:ul :class "facts"
               (dolist (fact facts)
                 (let ((name (first fact))
                       (value (second fact)))
                   (:li
                    (:span :class "name" name)
                    (:span :class "value" :title value value)))))
          (:h2 "Features")
          (:p :class "features" features))
      (copy-to-clipboard nyxt-information)
      (log:info nyxt-information)
      (echo "System information saved to clipboard."))))

(define-command-global report-bug ()
  "Report a bug on Nyxt's issue tracker."
  (make-buffer-focus :url (quri:uri "https://github.com/atlas-engineer/nyxt/issues/new?&template=bug_report.md")))
