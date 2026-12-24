;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(nyxt:define-package :nyxt/mode/expedition
  (:documentation "Package for `expedition-mode',
mode to traverse chosen URLs."))
(in-package :nyxt/mode/expedition)

(define-mode expedition-mode ()
  "Mode to traverse URLs delimited by a user specified buffer rectangle."
  ((urls (list))
   (index
    0
    :documentation "The index of the current element in URLs.")
   (keyscheme-map
    (define-keyscheme-map "expedition-mode" ()
      keyscheme:cua
      (list
       "C-[" 'expedition-previous
       "C-]" 'expedition-next)
      keyscheme:emacs
      (list
       "M-p" 'expedition-previous
       "M-n" 'expedition-next)))))

(-> load-expedition-stop (expedition-mode integer) t)
(defun load-expedition-stop (expedition index)
  "Load stop INDEX of EXPEDITION."
  (setf (index expedition) index)
  (ffi-buffer-load (buffer expedition) (nth index (urls expedition))))

(define-command expedition-next ((expedition expedition-mode))
  "Go to the next URL in the expedition."
  (let ((next (1+ (index expedition))))
    (if (< next (length (urls expedition)))
        (load-expedition-stop expedition next)
        (echo "End of expedition."))))

(define-command expedition-previous ((expedition expedition-mode))
  "Go to the previous URL in the expedition."
  (if (plusp (index expedition))
      (load-expedition-stop expedition (1- (index expedition)))
      (echo "Start of expedition.")))

(define-command-global select-frame-expedition (buffer)
  "Run an expedition through a set of URLs selected with a rectangle."
  (let* ((urls (mapcar #'quri:uri
                       (reverse
                        (prompt :prompt "Start expedition with the following links"
                                :sources (make-instance 'nyxt/mode/document::frame-source
                                                        :buffer buffer
                                                        :enable-marks-p t)
                                :after-destructor
                                (lambda ()
                                  (nyxt/mode/document::frame-element-clear buffer))))))
         (buffer (make-buffer :title "" :url (first urls))))
    (enable (make-instance 'expedition-mode :urls urls :buffer buffer))
    (set-current-buffer buffer)))

(define-mode expedition-listing-mode ()
  "Mode for the expedition panel."
  ((listing
    (make-instance 'user-interface:dynamic-element
                   :tag :p
                   :html-class "empty"
                   :text "No expedition.")
    :export nil
    :documentation "The list shown on `list-expedition'.
A `user-interface:dynamic-element'.")
   (expedition
    nil
    :type (maybe expedition-mode)
    :export nil
    :documentation "The `expedition-mode' MODE is showing, or NIL."))
  (:toggler-command-p nil))

(-> expedition-row (expedition-listing-mode integer) t)
(defun expedition-row (mode index)
  "Return a row for stop INDEX of the expedition MODE is showing."
  (let* ((expedition (expedition mode))
         (url-string (render-url (nth index (urls expedition))))
         (current-p (= index (index expedition)))
         (panel (buffer mode)))
    (make-instance
     'user-interface:element
     :tag :li
     :html-class (when current-p "current")
     :attributes (when current-p '(:aria-current "true"))
     :children
     (list (make-instance
            'user-interface:element
            :tag :a
            :title url-string
            :attributes '(:href "#")
            :action (ps:ps
                      (ps:chain event (prevent-default))
                      (nyxt/ps:lisp-eval
                       (:title "open-expedition"
                        :buffer panel)
                       (when-let* ((expedition (expedition mode))
                                   (url (nth index (urls expedition))))
                         (setf (index expedition) index)
                         (open-url-from-panel panel url)))
                      nil)
            :children
            (list (make-instance 'user-interface:element
                                 :tag :span
                                 :text url-string)
                  (make-instance 'user-interface:element
                                 :tag :span
                                 :text "")))))))

(-> render-expedition (expedition-listing-mode) t)
(defun render-expedition (mode)
  "Show the stops of the expedition MODE is showing.
The list element keeps a row it has already built."
  (let ((page (buffer mode))
        (element (listing mode))
        (expedition (expedition mode)))
    (when (and *browser* page element (not (dead-buffer-p page)))
      (user-interface:batch (element)
        (setf (user-interface:items element)
              (if expedition
                  (loop for index from 0 below (length (urls expedition))
                        collect index)
                  '()))
        (if (plusp (length (user-interface:items element)))
            (setf (user-interface:tag element) :ul
                  (user-interface:html-class element) "list"
                  (user-interface:text element) nil)
            (setf (user-interface:tag element) :p
                  (user-interface:html-class element) "empty"
                  (user-interface:text element) "No expedition."))))))

(-> show-expedition (expedition-listing-mode) t)
(defun show-expedition (mode)
  "Show the expedition on the page beside MODE."
  (setf (expedition mode)
        (when-let* ((panel (buffer mode))
                    (window (window panel))
                    (page (buffer window)))
          (when (and (not (eq page panel))
                     (not (panel-buffer-p page))
                     (not (dead-buffer-p page)))
            (find-mode page 'expedition-mode))))
  (render-expedition mode))

(defmethod enable ((mode expedition-listing-mode) &key)
  "Keep MODE's list in step with the expedition beside it."
  (setf (user-interface:template (listing mode))
        (lambda (index)
          (expedition-row mode index)))
  (setf (user-interface:item-key (listing mode))
        (lambda (index)
          (let ((expedition (expedition mode)))
            (list (render-url (nth index (urls expedition)))
                  (= index (index expedition))))))
  (let ((redraw (lambda (expedition)
                  (when (eq expedition (expedition mode))
                    (render-expedition mode)))))
    (define-setf-handler expedition-mode index mode redraw)
    (define-setf-handler expedition-mode urls mode redraw))
  (define-setf-handler window buffer mode
    (lambda (window)
      (when (and (buffer mode)
                 (eq window (window (buffer mode))))
        (show-expedition mode))))
  (show-expedition mode))

(defmethod disable ((mode expedition-listing-mode) &key)
  (user-interface:disconnect (listing mode)))

(define-internal-page list-expedition ()
    (:title "Expedition"
     :page-mode 'expedition-listing-mode)
  "List the links of the current expedition."
  (let* ((mode (find-mode %buffer% 'expedition-listing-mode))
         (listing (listing mode)))
    (show-expedition mode)
    (user-interface:connect listing %buffer%)
    (spinneret:with-html-string
      (:nstyle
        `("ul.list > li.current > a"
          :background-color ,(panel-bar-background theme:theme)
          :backdrop-filter "saturate(180%) blur(20px)"
          :-webkit-backdrop-filter "saturate(180%) blur(20px)"
          :opacity "1")
        '("ul.list > li.current > a span:first-of-type"
          :font-weight "600")
        '("ul.list > li.current::after"
          :background-color "transparent")
        '("ul.list > li:has(+ li.current)::after"
          :background-color "transparent")
        `("p.empty"
          :margin "0"
          :font-size "17px"
          :line-height "24px"
          :color ,theme:primary-color))
      (render-menu 'expedition-listing-mode %buffer%)
      (:h1 "Expedition")
      (user-interface:to-html listing))))

(define-buffer-panel expedition-panel (:title "Expedition")
  "Panel that lists the links of the current expedition."
  (ffi-buffer-load panel (quri:uri (nyxt-url 'list-expedition))))
