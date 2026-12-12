;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :theme)

(define-class theme ()
  ((background-color+
    :documentation "More contrasting variation of `background-color'.")
   (background-color
    :documentation "The background color of the theme.")
   (background-color-
    :documentation "Less contrasting variation of `background-color'.")
   (on-background-color
    :documentation "The color for elements/text in front of `background-color'.")
   (primary-color+
    :documentation "More contrasting variation of `primary-color'.")
   (primary-color
    :documentation "Primary UI element color.")
   (primary-color-
    :documentation "Less contrasting variation of `primary-color'.")
   (on-primary-color
    :documentation "The color for elements/text in front of `primary-color'.")
   (secondary-color+
    :documentation "More contrasting variation of `secondary-color'.")
   (secondary-color
    :documentation "Secondary UI element color.")
   (secondary-color-
    :documentation "Less contrasting variation of `secondary-color'.")
   (on-secondary-color
    :documentation "The color for elements/text in front of `secondary-color'.")
   (action-color+
    :documentation "More contrasting variation of `action-color'.")
   (action-color
    :documentation "Color for focused and important elements.")
   (action-color-
    :documentation "Less contrasting variation of `action-color'.")
   (on-action-color
    :documentation "The color for elements/text in front of `action-color'.")
   (highlight-color+
    :documentation "More contrasting variation of `highlight-color'.")
   (highlight-color
    :documentation "The color for elements requiring attention.")
   (highlight-color-
    :documentation "Less contrasting variation of `highlight-color'.")
   (on-highlight-color
    :documentation "The color for elements/text in front of `highlight-color'.")
   (success-color+
    :documentation "More contrasting variation of `success-color'.")
   (success-color
    :documentation "The color to express success.")
   (success-color-
    :documentation "Less contrasting variation of `success-color'.")
   (on-success-color
    :documentation "The color for elements/text in front of `success-color'.")
   (warning-color+
    :documentation "More contrasting variation of `warning-color'.")
   (warning-color
    :documentation "The color to express errors.")
   (warning-color-
    :documentation "Less contrasting variation of `warning-color'.")
   (on-warning-color
    :documentation "The color for elements/text in front of `warning-color'.")
   (heading-color
    :documentation "Color for headings. Darker than `primary-color'. When omitted, defaults to `primary-color-'.")
   (logo-color
    :documentation "The background color of the product mark. When omitted, a light theme uses black and a dark theme uses `action-color'.")
   (on-logo-color
    :documentation "The color of the mark drawn on `logo-color'. When omitted, defaults to white.")
   (button-color
    :documentation "Fill for a button. Darker than the page in a light theme and lighter than the page in a dark theme.")
   (button-color-
    :documentation "Button fill while hovered.")
   (surface-color
    :documentation "Frosted fill for a panel, the status bar, and the prompt.
When omitted, an 88% mix of `background-color-' over transparency, so a blur shows the page through it.")
   (font-family
    "Public Sans"
    :documentation "The font family to use by default.")
   (monospace-font-family
    "DejaVu Sans Mono"
    :documentation "The monospace font family to use by default."))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:export-predicate-name-p t))

(defmethod initialize-instance :after ((theme theme) &key)
  (multiple-value-bind (on-colors regular-colors minus-colors plus-colors)
      (values-list
       (filter-palette (list (alexandria:curry #'uiop:string-prefix-p "ON-")
                             (alexandria:rcurry #'uiop:string-suffix-p "COLOR")
                             (alexandria:rcurry #'uiop:string-suffix-p "COLOR-")
                             (alexandria:rcurry #'uiop:string-suffix-p "COLOR+"))
                       (palette theme)))
    (loop for on-color in on-colors
          for regular-color in regular-colors
          for minus-color in minus-colors
          for plus-color in plus-colors
          do (when (and (not (slot-value theme on-color))
                        (slot-value theme regular-color))
               (setf (slot-value theme on-color)
                     (contrasting-color (slot-value theme regular-color))))
          do (when (and (not (slot-value theme minus-color))
                        (slot-value theme regular-color))
               (setf (slot-value theme minus-color)
                     (slot-value theme regular-color)))
          do (when (and (not (slot-value theme plus-color))
                        (slot-value theme regular-color))
               (setf (slot-value theme plus-color)
                     (slot-value theme regular-color)))))
  (unless (slot-value theme 'heading-color)
    (setf (slot-value theme 'heading-color)
          (or (slot-value theme 'primary-color-)
              (slot-value theme 'on-background-color))))
  (unless (slot-value theme 'logo-color)
    (setf (slot-value theme 'logo-color)
          (or (and (slot-value theme 'background-color)
                   (dark-p theme)
                   (slot-value theme 'action-color))
              (slot-value theme 'on-background-color))))
  (unless (slot-value theme 'on-logo-color)
    (setf (slot-value theme 'on-logo-color) "#FFFFFF"))
  (unless (slot-value theme 'button-color)
    (setf (slot-value theme 'button-color)
          (if (and (slot-value theme 'background-color)
                   (dark-p theme))
              (or (slot-value theme 'background-color+)
                  (slot-value theme 'background-color))
              (or (slot-value theme 'background-color-)
                  (slot-value theme 'background-color)))))
  (unless (slot-value theme 'button-color-)
    (setf (slot-value theme 'button-color-)
          (or (and (slot-value theme 'background-color)
                   (dark-p theme)
                   (slot-value theme 'background-color-))
              (slot-value theme 'button-color))))
  (unless (slot-value theme 'surface-color)
    (let ((color (or (slot-value theme 'background-color-)
                     (slot-value theme 'background-color))))
      (when color
        (setf (slot-value theme 'surface-color)
              (format nil "color-mix(in srgb, ~a 88%, transparent)" color))))))

(export-always 'dark-p)
(defmethod dark-p ((theme theme))
  "Whether the theme is dark."
  (when (string= "white" (contrasting-color (background-color theme))) t))

(export-always 'palette)
(defmethod palette ((theme theme))
  "Return color slots of THEME.

Example that returns the palette's color values:
(mapcar (alexandria:rcurry #'funcall +light-theme+)
        (palette +light-theme+))"
  (serapeum:filter (alexandria:curry #'serapeum:string-contains-p "COLOR")
                   (mopu:direct-slot-names theme)
                   :key #'string))

(export-always 'filter-palette)
(defun filter-palette (preds palette)
  "Partition PALETTE according to PREDS."
  (serapeum:partitions preds palette :key #'string))

(export-always 'with-theme)
(defmacro with-theme (theme-instance &body body)
  "Evaluate BODY with THEME and THEME's slots let-bound."
  `(let ((theme ,theme-instance))
     (with-slots ,(mopu:direct-slot-names 'theme) theme
       ,@body)))

(export-always 'themed-css)
(defmacro themed-css (theme &body forms)
  "Generate CSS via lass FORMS styled according to THEME.

Example:

(themed-css (make-instance 'theme :background-color \"white\")
           `(|h1,h2,h3,h4,h5,h6|
             :border-style \"solid\"
             :border-color ,theme:on-background-color)
           `(p
             :color ,(if (theme:dark-p theme:theme) \"yellow\" \"green\")))"
  `(with-theme ,theme (lass:compile-and-write ,@forms)))

(export-always '+light-theme+)
(defvar +light-theme+
  (make-instance 'theme
                 :background-color+ "#FFFFFF"
                 :background-color  "#F8F8F8"
                 :background-color- "#ECECEC"
                 :primary-color+    "#999999"
                 :primary-color     "#686868"
                 :primary-color-    "#555555"
                 :heading-color     "#444444"
                 :secondary-color+  "#BFBFBF"
                 :secondary-color   "#A6A6A6"
                 :secondary-color-  "#909090"
                 :action-color+     "#72CDFE"
                 :action-color      "#37A8E4"
                 :action-color-     "#178DCC"
                 :highlight-color+  "#FFFA66"
                 :highlight-color   "#FCE304"
                 :highlight-color-  "#FCBA04"
                 :success-color+    "#71FE7D"
                 :success-color     "#8AEA92"
                 :success-color-    "#86D58E"
                 :warning-color+    "#88040D"
                 :warning-color     "#AF1923"
                 :warning-color-    "#D2232E"
                 :logo-color        "#000000"
                 :on-logo-color     "#FFFFFF"
                 :button-color      "#F1F1F1"
                 :button-color-     "#E6E6E6"))

(export-always '+dark-theme+)
(defvar +dark-theme+
  (make-instance 'theme:theme
                 :background-color- "#3B4252"
                 :background-color "#2E3440"
                 :background-color+ "#434C5E"
                 :on-background-color "#E5E9F0"
                 :primary-color- "#5E81AC"
                 :primary-color "#5E81AC"
                 :primary-color+ "#81A1C1"
                 :heading-color "#5E81AC"
                 :on-primary-color "#ECEFF4"
                 :secondary-color- "#4C566A"
                 :secondary-color "#4C566A"
                 :secondary-color+ "#5E81AC"
                 :on-secondary-color "#E5E9F0"
                 :action-color- "#88C0D0"
                 :action-color "#88C0D0"
                 :action-color+ "#81A1C1"
                 :on-action-color "#2E3440"
                 :success-color- "#8FBCBB"
                 :success-color "#8FBCBB"
                 :success-color+ "#81A1C1"
                 :on-success-color "#2E3440"
                 :highlight-color- "#B48EAD"
                 :highlight-color "#B48EAD"
                 :highlight-color+ "#D8DEE9"
                 :on-highlight-color "#2E3440"
                 :warning-color- "#EBCB8B"
                 :warning-color "#EBCB8B"
                 :warning-color+ "#D08770"
                 :on-warning-color "#2E3440"
                 :logo-color "#88C0D0"
                 :on-logo-color "#FFFFFF"
                 :button-color "#434C5E"
                 :button-color- "#3B4252"))
(export-always '+hades-theme+)
(defvar +hades-theme+
  (make-instance 'theme
                 :background-color "#0D1117"
                 :background-color- "#161B22"
                 :background-color+ "#21262D"
                 :on-background-color "#E6EDF3"
                 :primary-color "#58A6FF"
                 :secondary-color "#30363D"
                 :action-color "#79C0FF"
                 :success-color "#3FB950"
                 :warning-color "#F85149"
                 :highlight-color "#D29922"
                 :heading-color "#79C0FF"
                 :logo-color "#58A6FF"
                 :button-color "#21262D"
                 :button-color- "#30363D")
  "Near-black surfaces with a cool blue accent.")

(export-always '+athena-theme+)
(defvar +athena-theme+
  (make-instance 'theme
                 :background-color "#282C34"
                 :background-color- "#2C313A"
                 :background-color+ "#3E4451"
                 :on-background-color "#ABB2BF"
                 :primary-color "#61AFEF"
                 :secondary-color "#4B5263"
                 :action-color "#56B6C2"
                 :success-color "#98C379"
                 :warning-color "#F07178"
                 :highlight-color "#E5C07B"
                 :heading-color "#61AFEF"
                 :logo-color "#61AFEF"
                 :button-color "#3E4451"
                 :button-color- "#4B5263")
  "Cool gray surfaces with a blue accent.")

(export-always '+dionysus-theme+)
(defvar +dionysus-theme+
  (make-instance 'theme
                 :background-color "#282A36"
                 :background-color- "#343746"
                 :background-color+ "#44475A"
                 :on-background-color "#F8F8F2"
                 :primary-color "#BD93F9"
                 :secondary-color "#44475A"
                 :action-color "#FF79C6"
                 :success-color "#50FA7B"
                 :warning-color "#FF5555"
                 :highlight-color "#F1FA8C"
                 :heading-color "#BD93F9"
                 :logo-color "#BD93F9"
                 :button-color "#44475A"
                 :button-color- "#6272A4")
  "Dark surfaces with purple and pink.")

(export-always '+apollo-theme+)
(defvar +apollo-theme+
  (make-instance 'theme
                 :background-color "#0F1419"
                 :background-color- "#151A21"
                 :background-color+ "#1F2430"
                 :on-background-color "#BFBDB6"
                 :primary-color "#E6B450"
                 :secondary-color "#253340"
                 :action-color "#59C2FF"
                 :success-color "#AAD94C"
                 :warning-color "#F07178"
                 :highlight-color "#FFB454"
                 :heading-color "#E6B450"
                 :logo-color "#E6B450"
                 :button-color "#1C212B"
                 :button-color- "#253340")
  "Deep blue-black with gold.")

(export-always '+artemis-theme+)
(defvar +artemis-theme+
  (make-instance 'theme
                 :background-color "#011627"
                 :background-color- "#0B2942"
                 :background-color+ "#1D3B53"
                 :on-background-color "#D6DEEB"
                 :primary-color "#82AAFF"
                 :secondary-color "#1D3B53"
                 :action-color "#7FDBCA"
                 :success-color "#ADDB67"
                 :warning-color "#EF5350"
                 :highlight-color "#FFCB8B"
                 :heading-color "#82AAFF"
                 :logo-color "#82AAFF"
                 :button-color "#0B2942"
                 :button-color- "#1D3B53")
  "Night navy with a moonlit blue.")

(export-always '+demeter-theme+)
(defvar +demeter-theme+
  (make-instance 'theme
                 :background-color "#282828"
                 :background-color- "#3C3836"
                 :background-color+ "#504945"
                 :on-background-color "#EBDBB2"
                 :primary-color "#FABD2F"
                 :secondary-color "#504945"
                 :action-color "#FE8019"
                 :success-color "#B8BB26"
                 :warning-color "#FF5C4A"
                 :highlight-color "#83A598"
                 :heading-color "#FABD2F"
                 :logo-color "#FE8019"
                 :button-color "#3C3836"
                 :button-color- "#504945")
  "Warm earth tones, gold and green.")

(export-always '+aphrodite-theme+)
(defvar +aphrodite-theme+
  (make-instance 'theme
                 :background-color "#1E1E2E"
                 :background-color- "#313244"
                 :background-color+ "#45475A"
                 :on-background-color "#CDD6F4"
                 :primary-color "#CBA6F7"
                 :secondary-color "#45475A"
                 :action-color "#F5C2E7"
                 :success-color "#A6E3A1"
                 :warning-color "#F38BA8"
                 :highlight-color "#F9E2AF"
                 :heading-color "#F5C2E7"
                 :logo-color "#CBA6F7"
                 :button-color "#313244"
                 :button-color- "#45475A")
  "Soft dark pastels, mauve and rose.")

(export-always '+poseidon-theme+)
(defvar +poseidon-theme+
  (make-instance 'theme
                 :background-color "#1A1B26"
                 :background-color- "#24283B"
                 :background-color+ "#292E42"
                 :on-background-color "#C0CAF5"
                 :primary-color "#7AA2F7"
                 :secondary-color "#292E42"
                 :action-color "#7DCFFF"
                 :success-color "#9ECE6A"
                 :warning-color "#F7768E"
                 :highlight-color "#E0AF68"
                 :heading-color "#7AA2F7"
                 :logo-color "#7AA2F7"
                 :button-color "#24283B"
                 :button-color- "#292E42")
  "Deep blue with a bright sea accent.")

(export-always '+hephaestus-theme+)
(defvar +hephaestus-theme+
  (make-instance 'theme
                 :background-color "#272822"
                 :background-color- "#3E3D32"
                 :background-color+ "#49483E"
                 :on-background-color "#F8F8F2"
                 :primary-color "#66D9EF"
                 :secondary-color "#49483E"
                 :action-color "#FD971F"
                 :success-color "#A6E22E"
                 :warning-color "#FF4F90"
                 :highlight-color "#E6DB74"
                 :heading-color "#FD971F"
                 :logo-color "#FD971F"
                 :button-color "#3E3D32"
                 :button-color- "#49483E")
  "Dark forge tones, orange and pink.")

(export-always '+eos-theme+)
(defvar +eos-theme+
  (make-instance 'theme
                 :background-color+ "#FFFFFF"
                 :background-color "#EFF1F5"
                 :background-color- "#E6E9EF"
                 :on-background-color "#4C4F69"
                 :primary-color "#8839EF"
                 :secondary-color "#CCD0DA"
                 :action-color "#1A56D0"
                 :success-color "#1F7A28"
                 :warning-color "#D20F39"
                 :highlight-color "#9A5000"
                 :heading-color "#8839EF"
                 :logo-color "#FE640B"
                 :button-color "#E6E9EF"
                 :button-color- "#CCD0DA")
  "Warm light surfaces, the color of dawn.")

(export-always '+themes+)
(defvar +themes+
  '((+light-theme+ "Light")
    (+dark-theme+ "Dark")
    (+aphrodite-theme+ "Aphrodite")
    (+apollo-theme+ "Apollo")
    (+artemis-theme+ "Artemis")
    (+athena-theme+ "Athena")
    (+demeter-theme+ "Demeter")
    (+dionysus-theme+ "Dionysus")
    (+eos-theme+ "Eos")
    (+hades-theme+ "Hades")
    (+hephaestus-theme+ "Hephaestus")
    (+poseidon-theme+ "Poseidon"))
  "Built-in themes as (SYMBOL LABEL).
SYMBOL names a theme variable in this package. LABEL is the name shown in
settings. Light and dark come first. The rest are Greek deities, in alphabetic
order.")
