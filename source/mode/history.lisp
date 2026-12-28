;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(nyxt:define-package :nyxt/mode/history
  (:documentation "Package for `history-mode', mode to manage browsing history."))

(in-package :nyxt/mode/history)

(define-class history-visit ()
  ((visit-entry
    (make-instance 'history-entry)
    :type history-entry
    :reader t
    :writer nil
    :export t
    :documentation "The metadata shared with global history.")
   (viewport-snapshot
    nil
    :type (maybe vector)
    :export t
    :documentation "The load-time WebP, or NIL if no capture succeeded."))
  (:export-class-name-p t)
  (:documentation "A buffer-local visit and its optional viewport."))

(defmethod url ((visit history-visit))
  (url (visit-entry visit)))

(defmethod title ((visit history-visit))
  (title (visit-entry visit)))

(defmethod prompter:object-attributes ((visit history-visit) (source prompter:source))
  (prompter:object-attributes (visit-entry visit) source))

(define-mode history-mode ()
  "Mode to manage navigation history."
  ((visible-in-status-p nil)
   (history-blocklist
    '()
    :type (or null (list-of string))
    :documentation "A list of URL prefixes that are excluded from history.")
   (visits
    (make-array 0 :fill-pointer t :adjustable t)
    :type vector
    :documentation "Visits this buffer recorded, oldest first.
A vector of `history-visit' objects.")
   (viewport-revision
    0
    :documentation "Incremented when a visit's viewport becomes available.")
   (visit-revision
    0
    :type integer
    :documentation "How many times this buffer's `visits' have grown.
Set after `visits' grows. A `define-setf-handler' on it redraws an open
buffer history panel.")
   (keyscheme-map
    (define-keyscheme-map "history-mode" ()
      keyscheme:default
      (list "C-H" 'jump-to-buffer-history)
      keyscheme:emacs
      (list "M-b" 'jump-to-buffer-history)
      keyscheme:vi-normal
      (list "M-H" 'jump-to-buffer-history)
      keyscheme:vi-insert
      (list "C-H" 'jump-to-buffer-history)))))

(define-configuration context-buffer
  ((default-modes (cons 'history-mode %slot-value%))))

(defmethod default-modes :around ((buffer nosave-buffer))
  "Leave `history-mode' off a `nosave-buffer'."
  (remove 'history-mode (call-next-method)))

(define-command-global history-backwards (buffer)
  "Navigate backwards."
  (ffi-buffer-navigate-backwards buffer))

(define-command-global history-forwards (buffer)
  "Navigate forwards."
  (ffi-buffer-navigate-forwards buffer))

(export-always 'blocked-p)
(defmethod blocked-p (url (mode history-mode))
  "Check whether URL belongs to MODE's `history-blocklist'."
  (find-if (rcurry #'str:starts-with? (render-url url))
           (history-blocklist mode)))

(export-always 'buffer-visits)
(-> buffer-visits (buffer integer &key (:with-viewport-p boolean)) list)
(defun buffer-visits (buffer limit &key with-viewport-p)
  "Return up to LIMIT visits recorded in BUFFER, newest first.
With WITH-VIEWPORT-P, count only visits with a saved viewport."
  (when-let ((mode (and *browser* (find-mode buffer 'history-mode))))
    (bt:with-recursive-lock-held ((nyxt::history-lock *browser*))
      (loop with visits = (visits mode)
            for index downfrom (1- (length visits)) to 0
            for visit = (aref visits index)
            while (plusp limit)
            when (or (not with-viewport-p) (viewport-snapshot visit))
              collect visit and do (decf limit)))))

(-> history-stamp ((or history-entry history-visit)) list)
(defun history-stamp (entry)
  "Return the parts of ENTRY the list shows."
  (list (title entry) (render-url (url entry))))

(-> history-row ((or history-entry history-visit) buffer) t)
(defun history-row (entry page)
  "Return a row for ENTRY: its title and its address.
A panel row loads the address in the page beside PAGE."
  (let* ((url (render-url (url entry)))
         (title (title entry))
         (heading (if (str:emptyp title) url title))
         (detail (unless (string= heading url) url))
         (panel-p (panel-buffer-p page)))
    (make-instance
     'user-interface:element
     :tag :li
     :children
     (list (make-instance
            'user-interface:element
            :tag :a
            :title (or detail heading)
            :attributes (if panel-p
                            '(:href "#")
                            (list :href url))
            :action (when panel-p
                      (ps:ps
                        (ps:chain event (prevent-default))
                        (nyxt/ps:lisp-eval
                         (:title "open-history"
                          :buffer page)
                         (open-url-from-panel page url))
                        nil))
            :children
            (list (make-instance 'user-interface:element
                                 :tag :span
                                 :text heading)
                  (make-instance 'user-interface:element
                                 :tag :span
                                 :text (or detail ""))))))))

(define-mode history-listing-mode ()
  "Mode for the `list-history' page."
  ((entry-limit
    100
    :documentation "Maximum number of entries in the list.")
   (listing
    (make-instance 'user-interface:dynamic-element :item-key #'history-stamp)
    :export nil
    :documentation "The list of history entries or buffer visits."))
  (:toggler-command-p nil))

(define-mode buffer-history-listing-mode (history-listing-mode)
  "Mode for the `list-buffer-history' panel."
  ()
  (:toggler-command-p nil))

(-> listed-buffer (buffer-history-listing-mode) (maybe buffer))
(defun listed-buffer (mode)
  "Return the buffer beside MODE's panel or the listing buffer itself."
  (when-let ((page (buffer mode)))
    (if (panel-buffer-p page)
        (buffer-beside-panel page)
        (unless (dead-buffer-p page) page))))

(defmethod history-items ((mode history-listing-mode))
  (recent-history-entries (entry-limit mode) *browser*))

(defmethod history-items ((mode buffer-history-listing-mode))
  (when-let ((buffer (listed-buffer mode)))
    (buffer-visits buffer (entry-limit mode))))

(-> render-history (history-listing-mode) t)
(defun render-history (mode)
  "Show the recent history in MODE, reusing unchanged rows."
  (let ((page (buffer mode))
        (element (listing mode)))
    (when (and *browser* page (not (dead-buffer-p page)))
      (let ((items (history-items mode)))
        (user-interface:batch (element)
          (setf (user-interface:items element) items
                (user-interface:tag element) (if items :ul :p)
                (user-interface:html-class element) (if items "list" "empty")
                (user-interface:text element) (unless items "No history.")))))))

(defmethod watch-history ((mode history-listing-mode))
  (define-setf-handler history-file history-revision mode
    (lambda (file)
      (when (and *browser* (eq file (history-file *browser*)))
        (render-history mode)))))

(defmethod watch-history ((mode buffer-history-listing-mode))
  (define-setf-handler history-mode visit-revision mode
    (lambda (history)
      (when (eq (buffer history) (listed-buffer mode))
        (render-history mode))))
  (follow-window-buffer mode #'render-history))

(defmethod enable ((mode history-listing-mode) &key)
  (setf (user-interface:template (listing mode))
        (lambda (entry) (history-row entry (buffer mode))))
  (watch-history mode)
  (render-history mode))

(defmethod disable ((mode history-listing-mode) &key)
  (user-interface:disconnect (listing mode)))

(-> history-limit (t) integer)
(defun history-limit (value)
  "Return VALUE as a history entry count.
A value that is not an integer, or not its decimal text, counts as 100."
  (handler-case (if (integerp value) value (parse-integer value))
    (error () 100)))

(-> history-page (history-listing-mode t string) string)
(defun history-page (mode limit title)
  (let ((buffer (buffer mode))
        (listing (listing mode)))
    (setf (entry-limit mode) (history-limit limit))
    (render-history mode)
    (user-interface:connect listing buffer)
    (spinneret:with-html-string
      (render-menu 'history-mode buffer)
      (:h1 title)
      (user-interface:to-html listing))))

(define-internal-page-command-global list-history (&key (limit 100))
    (buffer "*History list*" 'history-listing-mode)
  "Display the most recent browsing history entries up to LIMIT."
  (history-page (find-mode buffer 'history-listing-mode) limit "History"))

(define-buffer-panel history-panel (:title "History")
  "Panel that lists recent history."
  (ffi-buffer-load panel (quri:uri (nyxt-url 'list-history))))

(define-internal-page list-buffer-history (&key (limit 100))
    (:title "Buffer history"
     :page-mode 'buffer-history-listing-mode)
  "List the visits recorded in the current buffer."
  (history-page (find-mode %buffer% 'buffer-history-listing-mode) limit "Buffer history"))

(define-buffer-panel buffer-history-panel (:title "Buffer history")
  "Panel that lists the current buffer's history."
  (ffi-buffer-load panel (quri:uri (nyxt-url 'list-buffer-history))))

(defvar *snapshot-paths* (tg:make-weak-hash-table :test 'eq :weakness :key))
(defvar *snapshots-by-path* (tg:make-weak-hash-table :test 'equal :weakness :value))

(export-always 'viewport-snapshot-url)
(defun viewport-snapshot-url (bytes)
  "Return a URL for these exact viewport BYTES without extending their lifetime."
  (sera:synchronized (*snapshot-paths*)
    (let ((path (or (gethash bytes *snapshot-paths*)
                    (uiop:strcat "/" (ironclad:byte-array-to-hex-string
                                      (ironclad:random-data 16))))))
      (setf (gethash bytes *snapshot-paths*) path
            (gethash path *snapshots-by-path*) bytes)
      (uiop:strcat "nyxt-viewport://snapshot" path))))

(define-internal-scheme "nyxt-viewport"
  (lambda (url)
    (let* ((uri (quri:uri url))
           (bytes (when (and (equal (quri:uri-host uri) "snapshot")
                             (not (quri:uri-query uri)))
                    (sera:synchronized (*snapshot-paths*)
                      (gethash (quri:uri-path uri) *snapshots-by-path*)))))
      (if bytes
          (values bytes "image/webp" 200 '(("Cache-Control" . "no-store")))
          (values "" "text/plain" 404 nil "Not Found")))))

(define-class history-preview-buffer (context-buffer input-buffer auxiliary-buffer)
  ()
  (:metaclass user-class)
  (:documentation "A temporary view for a saved viewport, isolated from the live page."))

(defmethod include-in-buffer-list-p ((buffer history-preview-buffer))
  nil)

(defmethod (setf buffer) :after ((preview history-preview-buffer) (window window))
  "Inset PREVIEW like the page, including clearance for side panels."
  (declare (ignore preview))
  (nyxt::apply-page-container window))

(defun show-history-viewport (buffer bytes &key initialize-p)
  "Display the saved WebP viewport in BUFFER, creating the image if INITIALIZE-P."
  (let ((src (viewport-snapshot-url bytes)))
    (if initialize-p
        (nyxt::html-set
         (spinneret:with-html-string
           (:style "html,body{margin:0;padding:0;width:100%;height:100%;overflow:hidden;background:Canvas}")
           (:img :id "nyxt-history-viewport"
                 :alt "Saved viewport"
                 :style (uiop:strcat "position:fixed;top:0;left:0;width:100%;height:100%;"
                                     "object-fit:cover;object-position:top center;"
                                     "background:Canvas")
                 :src src))
         buffer)
        (ps-eval :async t :buffer buffer
          (setf (ps:@ (nyxt/ps:qs document "#nyxt-history-viewport") src) (ps:lisp src))))))

(defun history-source-name (buffer buffers)
  "Return the prompt source name for BUFFER's visits.
Add BUFFER's address if its title repeats among the sources for BUFFERS."
  (flet ((heading (buffer)
           (let ((title (title buffer)))
             (if (str:emptyp title) (render-url (url buffer)) title))))
    (let ((name (heading buffer)))
      (if (and (not (str:emptyp (title buffer)))
               (> (count name buffers :key #'heading :test #'string=) 1))
          (format nil "~a - ~a" name (render-url (url buffer)))
          name))))

(define-class buffer-history-source (prompter:source)
  ((buffer nil :type (maybe buffer))
   (prompter:filter-preprocessor #'prompter:filter-exact-matches)
   (prompter:actions-on-current-suggestion-enabled-p t))
  (:metaclass user-class)
  (:documentation "Source for visits recorded in one buffer."))

(defun history-sources (buffers follow)
  "Make one source for each buffer with visits."
  (let ((histories (loop for buffer in buffers
                         for visits = (buffer-visits buffer 100)
                         when visits collect (cons buffer visits))))
    (loop with owners = (mapcar #'car histories)
          for (owner . visits) in histories
          collect (let ((buffer owner))
                    (make-instance
                     'buffer-history-source
                     :buffer buffer
                     :name (history-source-name buffer owners)
                     :constructor visits
                     :actions-on-current-suggestion (lambda (visit) (funcall follow buffer visit))
                     :actions-on-return (lambda-command select-buffer-visit (visits)
                                          "Select a visit in its original buffer."
                                          (list (cons buffer (first visits)))))))))

(export-always 'reopen-buffer-visit)
(defun reopen-buffer-visit (buffer visit window)
  "Show BUFFER in WINDOW, if supplied, and reopen VISIT unless its URL is already open."
  (unless (or (dead-buffer-p buffer)
              (and window
                   (or (not (member window (window-list)))
                       (and (not (eq buffer (buffer window)))
                            (not (ffi-window-set-buffer window buffer :focus t))))))
    (unless (url-equal (url visit) (url buffer))
      (ffi-buffer-load buffer (url visit)))))

(defun jump-to-history (origin buffers prompt empty-message)
  "Preview and reopen a visit recorded by one of BUFFERS in ORIGIN's window."
  (let ((window (window origin))
        (lock (bt:make-lock "History preview"))
        prompter preview shown-snapshot closed-p)
    (labels ((restore-page ()
               (when (and preview (member window (window-list))
                          (eq preview (buffer window)) (not (dead-buffer-p origin)))
                 (ffi-window-set-buffer window origin
                                        :focus (not (current-prompt-buffer window)))))
             (close-preview ()
               (bt:with-lock-held (lock)
                 (setf closed-p t)
                 (when preview
                   (restore-page)
                   (unless (dead-buffer-p preview)
                     (ffi-buffer-delete preview)))))
             (follow (owner visit)
               (bt:with-lock-held (lock)
                 (when (and (not closed-p) (member window (window-list))
                            (not (dead-buffer-p origin))
                            (or (eq (buffer window) origin) (eq (buffer window) preview))
                            (or (not prompter)
                                (eq visit (current-suggestion-value prompter))))
                   (if-let ((bytes (and (not (dead-buffer-p owner))
                                        (find-mode owner 'history-mode)
                                        (viewport-snapshot visit))))
                     (progn
                       (unless preview
                         (setf preview (make-instance 'history-preview-buffer
                                                      :title "History preview" :no-hook-p t)))
                       (unless (eq bytes shown-snapshot)
                         (show-history-viewport preview bytes :initialize-p (null shown-snapshot))
                         (setf shown-snapshot bytes))
                       (unless (eq (buffer window) preview)
                         (ffi-window-set-buffer window preview :focus nil)))
                     (restore-page))))))
      (if-let ((sources (history-sources buffers #'follow)))
        (when-let ((selection (unwind-protect
                                  (prompt1 :prompt prompt :sources sources
                                           :constructor (lambda (buffer) (setf prompter buffer)))
                                (close-preview))))
          (reopen-buffer-visit (car selection) (cdr selection) window))
        (echo "~a" empty-message)))))

(define-command jump-to-buffer-history (buffer)
  "Preview the last 100 visits in BUFFER and reopen the selected page."
  (jump-to-history buffer (list buffer) "Jump to buffer history" "This buffer has no history."))

(define-command-global jump-to-buffers-history ()
  "Preview visits from every open buffer and reopen the selected page in its buffer."
  (let ((origin (buffer (current-window))))
    (jump-to-history origin (cons origin (remove origin (buffer-list)))
                     "Jump to buffers history" "No open buffer has history.")))

(defmethod add-url-to-history (url (mode history-mode) &key (title ""))
  "Record URL in MODE's `visits' and in global history. Return the new visit."
  (unless (blocked-p url mode)
    (let ((parsed (url url)))
      (unless (url-empty-p parsed)
        (let* ((entry (make-instance 'history-entry :url parsed :title (or title "")))
               (visit (make-instance 'history-visit :visit-entry entry)))
          (bt:with-recursive-lock-held ((nyxt::history-lock *browser*))
            (with-slots (history-vector history-file) *browser*
              (vector-push-extend entry history-vector)
              (setf (files:content history-file) history-vector))
            (vector-push-extend visit (visits mode)))
          (note-history-changed)
          (incf (visit-revision mode))
          visit)))))

(defun save-viewport-snapshot (mode visit bytes)
  (when *browser*
    (bt:with-recursive-lock-held ((nyxt::history-lock *browser*))
      (setf (viewport-snapshot visit) bytes))
    (incf (viewport-revision mode))))

(defmethod nyxt:on-signal-load-finished ((mode history-mode) url title)
  (when-let ((visit (add-url-to-history url mode :title title)))
    (setf *load-viewport-receiver* (lambda (bytes) (save-viewport-snapshot mode visit bytes))))
  url)
