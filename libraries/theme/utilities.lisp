;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :theme)

(serapeum:-> parse-css-color ((or null string))
             (values (or null cl-colors-ng:rgb) &optional boolean))
(export-always 'parse-css-color)
(defun parse-css-color (color)
  "Return COLOR as an RGB color with alpha, or NIL if unreadable.
The second value is true for CSS `color(srgb ...)' syntax."
  (when color
    (let ((color (serapeum:trim-whitespace color))
          (prefix "color(srgb "))
      (handler-case
          (if (and (serapeum:string-prefix-p prefix color)
                   (serapeum:string-suffix-p ")" color))
              (destructuring-bind (rgb &optional alpha)
                  (serapeum:split-sequence #\/ color :start (length prefix)
                                                     :end (1- (length color)))
                (destructuring-bind (r g b) (serapeum:tokens rgb)
                  (flet ((channel (token)
                           (alexandria:clamp (serapeum:parse-float token) 0 1)))
                    (values (cl-colors-ng:rgb
                             (channel r) (channel g) (channel b)
                             (if alpha (channel (serapeum:trim-whitespace alpha)) 1))
                            t))))
              (values (cl-colors-ng:as-rgb color :errorp nil)))
        (error () nil)))))

(serapeum:-> color-rgb-bytes ((or null string)) (values list &optional))
(export-always 'color-rgb-bytes)
(defun color-rgb-bytes (color)
  "Return the red, green, and blue bytes of COLOR, or NIL if it is unreadable or not opaque."
  (let ((rgb (parse-css-color color)))
    (when (and rgb (= (cl-colors-ng:rgb-alpha rgb) 1))
      (flet ((channel-byte (value) (round (* 255 value))))
        (list (channel-byte (cl-colors-ng:rgb-red rgb))
              (channel-byte (cl-colors-ng:rgb-green rgb))
              (channel-byte (cl-colors-ng:rgb-blue rgb)))))))

(serapeum:-> relative-luminance ((or string integer cl-colors-ng:rgb cl-colors-ng:hsv))
             real)
(defun relative-luminance (color)
  "Compute relative luminance of COLOR."
  ;; See https://www.w3.org/WAI/GL/wiki/Relative_luminance
  (loop for const in '(0.2126 0.7152 0.0722)
        for rgb-component in (list (cl-colors-ng:rgb-red (cl-colors-ng:as-rgb color))
                                   (cl-colors-ng:rgb-green (cl-colors-ng:as-rgb color))
                                   (cl-colors-ng:rgb-blue (cl-colors-ng:as-rgb color)))
        sum (* const (if (<= rgb-component 0.04045)
                         (/ rgb-component 12.92)
                         (expt (/ (+ rgb-component 0.055) 1.055) 2.4)))))

(serapeum:-> contrast-ratio ((or string integer cl-colors-ng:rgb cl-colors-ng:hsv)
                             (or string integer cl-colors-ng:rgb cl-colors-ng:hsv))
             (real 0 21)) ; Ratio between black and white.
(export-always 'contrast-ratio)
(defun contrast-ratio (color1 color2)
  "Compute contrast ratio between COLOR1 and COLOR2."
  ;; See https://www.w3.org/WAI/GL/wiki/Contrast_ratio
  (let ((ratio (/ (+ (relative-luminance color1) 0.05)
                  (+ (relative-luminance color2) 0.05))))
    (max ratio (/ ratio))))

(serapeum:-> contrasting-color ((or string integer cl-colors-ng:rgb cl-colors-ng:hsv)) string)
(export-always 'contrasting-color)
(defun contrasting-color (color)
  "Determine whether black or white best contrasts with COLOR."
  (if (>= (contrast-ratio color "white")
          (contrast-ratio color "black"))
      "white"
      "black"))
