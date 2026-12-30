;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt)

(defun default-session-name (&optional (timestamp (time:now)))
  "Return the default session name for TIMESTAMP, as YYYY-MM-DD."
  (time:format-timestring nil timestamp
                          :format '((:year 4) #\- (:month 2) #\- (:day 2))))

(defun session-name (name)
  "Return NAME as a session file name, without a directory or extension."
  (let* ((trimmed (str:trim (or name "")))
         (without-extension (if (str:ends-with-p ".lisp" trimmed :ignore-case t)
                                (subseq trimmed 0 (- (length trimmed) 5))
                                trimmed))
         (cleaned (ppcre:regex-replace-all "[/\\\\:]" without-extension "-")))
    (if (str:emptyp cleaned)
        (default-session-name)
        cleaned)))

(define-class session-file (files:data-file nyxt-lisp-file)
  ((files:base-path #p"sessions/session")
   (files:name "session"))
  (:export-class-name-p t)
  (:documentation "One saved session under the Nyxt sessions directory."))

(defun session-file (&optional (name (default-session-name)))
  "Return the session file named NAME."
  (let ((session-name (session-name name)))
    (make-instance 'session-file
                   :base-path (make-pathname :directory '(:relative "sessions")
                                             :name session-name)
                   :name session-name)))

(defun sessions-directory ()
  "Return the directory that holds named sessions."
  (uiop:pathname-directory-pathname (files:expand (session-file))))

(defun session-timestamp (&optional (timestamp (time:now)))
  "Return TIMESTAMP as an ISO-8601 string."
  (time:format-timestring nil timestamp :timezone time:+utc-zone+))

(defun parse-session-timestamp (string)
  "Return the timestamp in STRING, or NIL."
  (when (stringp string)
    (handler-case (time:parse-timestring string)
      (error () nil))))

(defun session-mode-name (mode)
  "Return MODE's name as a string."
  (string (name mode)))

(defun session-buffer-p (buffer)
  "Whether BUFFER belongs in a saved session."
  (and (include-in-buffer-list-p buffer)
       (not (nosave-buffer-p buffer))
       (not (panel-buffer-p buffer))
       (not (member (quri:uri-scheme (url (url buffer))) '("data" "blob")
                    :test #'string-equal))))

(defun session-buffer-scroll (buffer)
  "Return BUFFER's scroll position as (X Y)."
  (or (ignore-errors
       (let ((position (ps-eval :buffer buffer
                         (list (ps:@ window scroll-x)
                               (ps:@ window scroll-y)))))
         (if (and (listp position) (= 2 (length position)))
             (mapcar (lambda (n) (if (numberp n) n 0)) position)
             '(0 0))))
      '(0 0)))

(defun session-buffer-zoom (buffer)
  "Return BUFFER's zoom ratio."
  (or (ignore-errors (ffi-buffer-zoom-ratio buffer))
      1.0))

(defun session-buffer-visits (buffer)
  "Return BUFFER's visit list, oldest first."
  (when-let ((mode (find-mode buffer 'nyxt/mode/history:history-mode)))
    (loop for visit across (nyxt/mode/history:visits mode)
          for visit-url = (render-url (url visit))
          unless (url-empty-p visit-url)
            collect (list :url visit-url
                          :title (title visit)))))

(defun session-buffer-modes (buffer)
  "Return BUFFER's mode differences from `default-modes'."
  (let* ((defaults (mapcar #'string (default-modes buffer)))
         (enabled (mapcar #'session-mode-name (enabled-modes buffer))))
    (values (set-difference enabled defaults :test #'string-equal)
            (set-difference defaults enabled :test #'string-equal))))

(defun buffer-session-keywords (buffer)
  "Return BUFFER's keyword strings."
  (mapcar #'first (keywords buffer)))

(defun session-keywords (buffers)
  "Return distinct keywords and titles from BUFFERS."
  (remove-duplicates
   (loop for buffer in buffers
         append (buffer-session-keywords buffer)
         when (and (stringp (title buffer))
                   (not (str:emptyp (title buffer))))
           collect (title buffer))
   :test #'string-equal
   :from-end t))

(defun session-buffer-data (buffer id)
  "Return the session plist for BUFFER, tagged with ID."
  (multiple-value-bind (modes-on modes-off)
      (session-buffer-modes buffer)
    (list :id id
          :class (string (sera:class-name-of buffer))
          :url (render-url (url buffer))
          :title (title buffer)
          :last-access (session-timestamp (last-access buffer))
          :zoom (session-buffer-zoom buffer)
          :scroll (session-buffer-scroll buffer)
          :modes-on modes-on
          :modes-off modes-off
          :keywords (buffer-session-keywords buffer)
          :visits (session-buffer-visits buffer))))

(defun session-panel-data (panel)
  "Return the session plist for PANEL."
  (list :class (string (sera:class-name-of panel))
        :side (side panel)
        :width (width panel)
        :visible-p (visible-p panel)))

(defun current-session ()
  "Return the current session as a plist."
  (let* ((buffers (remove-if-not #'session-buffer-p (buffer-list)))
         (buffer-ids (make-hash-table :test #'eq))
         (windows (window-list))
         (window-ids (make-hash-table :test #'eq))
         (active (current-window t)))
    (loop for buffer in buffers
          for id from 1
          do (setf (gethash buffer buffer-ids) id))
    (loop for window in windows
          for id from 1
          do (setf (gethash window window-ids) id))
    (list :version 1
          :saved-at (session-timestamp)
          :keywords (session-keywords buffers)
          :titles (mapcar #'title buffers)
          :active-window (or (gethash active window-ids) 1)
          :windows (mapcar (lambda (window)
                             (list :id (gethash window window-ids)
                                   :current-buffer (gethash (buffer window) buffer-ids)
                                   :panels (mapcar #'session-panel-data
                                                   (panel-buffers window))))
                           windows)
          :buffers (mapcar (lambda (buffer)
                             (session-buffer-data buffer (gethash buffer buffer-ids)))
                           buffers))))

(defun write-session-sexp (session stream)
  "Write SESSION to STREAM as an SEXP."
  (uiop:with-safe-io-syntax (:package :nyxt)
    (let ((*print-pretty* t)
          (*print-circle* nil)
          (*print-readably* t))
      (prin1 session stream)
      (terpri stream))))

(defmethod files:serialize ((profile nyxt-profile) (file session-file) stream &key)
  (write-session-sexp (files:content file) stream))

(defmethod files:deserialize ((profile nyxt-profile) (file session-file) raw-content &key)
  (let* ((*package* (find-package :nyxt))
         (session (safe-read raw-content nil nil)))
    (when (and (listp session) (eql 1 (getf session :version)))
      session)))

(defun session-mode-symbol (name)
  "Return the mode symbol named NAME, or NIL."
  (let ((symbol (ignore-errors (resolve-user-symbol name :mode))))
    (when (and (symbolp symbol) (sym:mode-symbol-p symbol))
      symbol)))

(defun session-buffer-class (name)
  "Return the buffer class named NAME, or `web-buffer'."
  (let ((symbol (and (stringp name) (find-symbol name :nyxt))))
    (if (and symbol (find-class symbol nil)
             (subtypep symbol 'web-buffer)
             (not (subtypep symbol 'nosave-buffer)))
        symbol
        'web-buffer)))

(defun session-panel-class (name)
  "Return the registered panel class named NAME, or NIL."
  (first (find name *panels* :key (lambda (entry) (string (first entry)))
               :test #'string=)))

(defun restore-session-visits (buffer visits)
  "Replace BUFFER's visit list with VISITS."
  (when-let ((mode (find-mode buffer 'nyxt/mode/history:history-mode)))
    (setf (nyxt/mode/history:visits mode)
          (make-array (length visits)
                      :fill-pointer t
                      :adjustable t
                      :initial-contents
                      (mapcar (lambda (visit)
                                (make-instance
                                 'nyxt/mode/history:history-visit
                                 :visit-entry
                                 (make-instance 'history-entry
                                                :url (getf visit :url)
                                                :title (or (getf visit :title) ""))))
                              visits)))))

(defun restore-session-view (buffer zoom scroll visits)
  "Restore BUFFER's zoom, scroll, and visits after a load."
  (ignore-errors
    (when (numberp zoom)
      (setf (ffi-buffer-zoom-ratio buffer) zoom)))
  (ignore-errors
    (when (and (listp scroll) (= 2 (length scroll)))
      (ps-eval :buffer buffer
        (ps:chain window (scroll-to (ps:lisp (or (first scroll) 0))
                                    (ps:lisp (or (second scroll) 0)))))))
  (restore-session-visits buffer visits))

(defun restore-session-buffer (data)
  "Create the buffer described by DATA and start loading it."
  (let* ((url (getf data :url))
         (parsed (handler-case (quri:uri url)
                   (error () nil))))
    (when (and parsed (not (url-empty-p parsed)))
      (let* ((buffer (make-buffer :url parsed
                                  :title (or (getf data :title) "")
                                  :buffer-class (session-buffer-class (getf data :class))
                                  :load-url-p nil))
             (zoom (getf data :zoom))
             (scroll (getf data :scroll))
             (visits (getf data :visits))
             (handler nil))
        (dolist (mode (getf data :modes-on))
          (when-let ((symbol (session-mode-symbol mode)))
            (enable-modes* symbol buffer)))
        (dolist (mode (getf data :modes-off))
          (when-let ((symbol (session-mode-symbol mode)))
            (disable-modes* symbol buffer)))
        (when-let ((timestamp (parse-session-timestamp (getf data :last-access))))
          (setf (last-access buffer) timestamp))
        (setf handler
              (make-instance 'hooks:handler
                             :name (gensym "SESSION-LOAD")
                             :fn (lambda (loaded)
                                   (hooks:remove-hook (buffer-loaded-hook loaded) handler)
                                   (restore-session-view loaded zoom scroll visits))))
        (hooks:add-hook (buffer-loaded-hook buffer) handler)
        (ffi-buffer-load buffer parsed)
        buffer))))

(defun restore-session-panels (window panels)
  "Open PANELS on WINDOW."
  (dolist (panel panels)
    (when (getf panel :visible-p)
      (when-let* ((class (session-panel-class (getf panel :class)))
                  (opened (ignore-errors
                           (funcall (panel-command class) window t))))
        (when (member (getf panel :side) '(:left :right))
          (setf (side opened) (getf panel :side)))
        (when (integerp (getf panel :width))
          (setf (width opened) (getf panel :width)))
        (apply-panel-geometry opened)))))

(defun restore-session (session)
  "Replace the current windows and buffers with SESSION."
  (let* ((old-buffers (buffer-list))
         (old-windows (window-list))
         (buffer-map (make-hash-table))
         (restored '()))
    (dolist (data (getf session :buffers))
      (when-let ((buffer (restore-session-buffer data)))
        (setf (gethash (getf data :id) buffer-map) buffer)
        (push buffer restored)))
    (setf restored (nreverse restored))
    (unless restored
      (echo-warning "Session has no buffers to restore.")
      (return-from restore-session nil))
    (let* ((window-specs (or (getf session :windows)
                             (list (list :id 1
                                         :current-buffer (getf (first (getf session :buffers)) :id)
                                         :panels '()))))
           (windows (copy-list old-windows)))
      (loop while (< (length windows) (length window-specs))
            do (setf windows (append windows (list (window-make *browser*)))))
      (loop for spec in window-specs
            for window in windows
            for buffer = (or (gethash (getf spec :current-buffer) buffer-map)
                             (first restored))
            do (ffi-window-set-buffer window buffer)
               (restore-session-panels window (getf spec :panels)))
      (dolist (buffer old-buffers)
        (unless (dead-buffer-p buffer)
          (ignore-errors (ffi-buffer-delete buffer))))
      (loop for window in (nthcdr (length window-specs) windows)
            when (> (hash-table-count (windows *browser*)) 1)
              do (ignore-errors (ffi-window-delete window)))
      (when-let* ((active-id (getf session :active-window))
                  (index (position active-id window-specs :key (lambda (spec) (getf spec :id))))
                  (window (nth index (window-list))))
        (ignore-errors (ffi-window-to-foreground window)))
      (echo "Restored ~a buffer~:p." (length restored))
      restored)))

(defun write-session-pathname (path session)
  "Write SESSION to PATH as an SEXP."
  (ensure-directories-exist path)
  (with-open-file (stream path :direction :output :if-exists :supersede
                               :if-does-not-exist :create)
    (write-session-sexp session stream))
  path)

(defun read-session-pathname (path)
  "Return the session stored at PATH, or NIL."
  (when (uiop:file-exists-p path)
    (with-open-file (stream path)
      (files:deserialize (make-instance 'nyxt-profile)
                         (session-file)
                         stream))))

(defun write-session-file (file session)
  "Write SESSION to the managed session FILE."
  (ensure-directories-exist (files:expand file))
  (setf (files:content file) session)
  (files:join-workers)
  (files:expand file))

(defun session-with-name (session name)
  "Return SESSION with NAME recorded in it."
  (append (list :name name) session))

(defun save-session-to-pathname (path &optional (name (pathname-name path)))
  "Save the current session to PATH."
  (let ((session (session-with-name (current-session) (session-name name))))
    (write-session-pathname path session)
    (echo "Saved ~a buffer~:p to ~s."
          (length (getf session :buffers))
          path)
    session))

(defun load-session-from-pathname (path)
  "Restore the session stored at PATH, after confirmation."
  (let ((session (ignore-errors (read-session-pathname path))))
    (cond
      ((null session)
       (echo-warning "No session in ~s." path))
      ((null (getf session :buffers))
       (echo-warning "Session in ~s has no buffers." path))
      ((if-confirm ("Replace the current session?"))
       (restore-session session)))))

(define-class session-listing ()
  ((listing-name "" :type string)
   (listing-path nil)
   (listing-saved-at "" :type string)
   (listing-keywords '() :type list)
   (listing-titles '() :type list))
  (:export-class-name-p t)
  (:documentation "One saved session, as shown when loading."))

(defun session-listing (path)
  "Return a listing for the session at PATH, or NIL."
  (let ((session (ignore-errors (read-session-pathname path))))
    (when session
      (make-instance 'session-listing
                     :listing-name (or (getf session :name) (pathname-name path))
                     :listing-path path
                     :listing-saved-at (or (getf session :saved-at) "")
                     :listing-keywords (or (getf session :keywords) '())
                     :listing-titles (or (getf session :titles) '())))))

(defun list-sessions ()
  "Return listings for the named sessions on disk, newest first."
  (let ((directory (sessions-directory)))
    (when (uiop:directory-exists-p directory)
      (sort (remove nil (mapcar #'session-listing
                                (uiop:directory-files directory "*.lisp")))
            #'string>
            :key #'listing-saved-at))))

(defmethod prompter:object-attributes ((listing session-listing) (source prompter:source))
  (declare (ignore source))
  `(("Name" ,(listing-name listing) (:width 2))
    ("Saved" ,(listing-saved-at listing) (:width 2))
    ("Keywords" ,(format nil "~{~a~^ ~}" (listing-keywords listing)) (:width 3))
    ("Titles" ,(format nil "~{~a~^ ~}" (listing-titles listing)) (:width 3))))

(define-class session-source (prompter:source)
  ((prompter:name "Sessions")
   (prompter:constructor (list-sessions))
   (prompter:filter-preprocessor #'prompter:filter-exact-matches))
  (:export-class-name-p t)
  (:documentation "Prompt source for saved sessions."))

(defun prompt-session-pathname (prompt default)
  "Prompt for a session pathname, starting from DEFAULT."
  (prompt1 :prompt prompt
           :input (uiop:native-namestring default)
           :extra-modes 'nyxt/mode/file-manager:file-manager-mode
           :sources (list (make-instance 'nyxt/mode/file-manager:file-source
                                         :extensions '("lisp"))
                          (make-instance 'prompter:raw-source))))

(defun session-pathname (path)
  "Return PATH as a session file pathname."
  (let ((pathname (uiop:ensure-pathname path)))
    (if (uiop:directory-pathname-p pathname)
        (make-pathname :name (default-session-name)
                       :type "lisp"
                       :defaults pathname)
        (if (pathname-type pathname)
            pathname
            (make-pathname :type "lisp" :defaults pathname)))))

(define-command-global save-session ()
  "Save the current windows and buffers under a session name.
The default name is today's date."
  (let* ((default (default-session-name))
         (name (prompt1 :prompt "Session name"
                        :input default
                        :sources (make-instance 'prompter:raw-source
                                                :name "Session name"))))
    (when name
      (let* ((session-name (session-name name))
             (file (session-file session-name))
             (path (files:expand file)))
        (when (or (not (uiop:file-exists-p path))
                  (if-confirm ((format nil "Replace session ~a?" session-name))))
          (let ((session (session-with-name (current-session) session-name)))
            (write-session-file file session)
            (echo "Saved session ~a with ~a buffer~:p."
                  session-name
                  (length (getf session :buffers)))
            session))))))

(define-command-global load-session ()
  "Replace the current windows and buffers with a saved session."
  (let ((sessions (list-sessions)))
    (if (null sessions)
        (echo-warning "No saved sessions in ~s." (sessions-directory))
        (when-let ((listing (prompt1 :prompt "Load session"
                                     :sources 'session-source)))
          (load-session-from-pathname (listing-path listing))))))

(define-command-global save-session-to-file ()
  "Save the current session to a chosen file."
  (let* ((default (files:expand (session-file)))
         (chosen (prompt-session-pathname "Save session to file" default)))
    (when chosen
      (let ((path (session-pathname chosen)))
        (when (or (not (uiop:file-exists-p path))
                  (if-confirm ((format nil "Replace ~a?" path))))
          (save-session-to-pathname path))))))

(define-command-global load-session-from-file ()
  "Replace the current windows and buffers with a session file."
  (let* ((directory (sessions-directory))
         (default (if (uiop:directory-exists-p directory)
                      directory
                      (uiop:getcwd)))
         (chosen (prompt-session-pathname "Load session from file" default)))
    (when chosen
      (load-session-from-pathname (session-pathname chosen)))))
