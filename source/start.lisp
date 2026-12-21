;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt)

(define-class socket-file (files:runtime-file nyxt-file)
  ((files:base-path #p"nyxt.socket")
   (editable-p nil))
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:documentation "Socket files are typically stored in a dedicated directory."))

(defmethod files:resolve ((profile nyxt-profile) (socket socket-file))
  "Return finalized path for socket files."
  (let ((path (or (getf *options* :socket) (call-next-method))))
    (if (files:nil-pathname-p path)
        #p""
        (uiop:ensure-pathname path :truenamize t))))

(export-always '*socket-file*)
(defvar *socket-file* (make-instance 'socket-file)
  "Path of the Unix socket used to communicate between different instances of
Nyxt.

This path cannot be set from the configuration file because we want to be able
to set and use the socket without parsing any file.  Instead, the socket can be
set from the corresponding command line option.")

(defun handle-malformed-cli-arg (condition)
  (format t "Error parsing argument ~a: ~a.~&" (opts:option condition) condition)
  (opts:describe)
  (uiop:quit 0 #+bsd nil))

(eval-always
  (defun define-opts ()
    "Define command line options.
This must be called on startup so that code is executed in the user environment
and not the build environment."
    (opts:define-opts
      (:name :help
       :description "Print this help and exit."
       :short #\h
       :long "help")
      (:name :verbose
       :short #\v
       :long "verbose"
       :description "Print debugging information to stdout.")
      (:name :version
       :long "version"
       :description "Print version and exit.")
      (:name :system-information
       :long "system-information"
       :description "Print system information and exit.")
      (:name :config
       :short #\i
       :long "config"
       :arg-parser #'identity
       :description (format nil "Set path to configuration file.
Default: ~s" (files:expand *config-file*)))
      (:name :no-config
       :short #\I
       :long "no-config"
       :description "Do not load the configuration file.")
      (:name :auto-config
       :short #\c
       :long "auto-config"
       :arg-parser #'identity
       :description (format nil "Set path to auto-configuration file.
Default: ~s" (files:expand *auto-config-file*)))
      (:name :no-auto-config
       :short #\C
       :long "no-auto-config"
       :description "Do not load the user auto-configuration file.")
      (:name :socket
       :short #\s
       :long "socket"
       :arg-parser #'identity
       :description "Set path to socket.
Unless evaluating remotely (see --remote).")
      (:name :eval
       :short #\e
       :long "eval"
       :arg-parser #'identity
       :description "Eval the Lisp expressions.  Can be specified multiple times.
Without --quit or --remote, the evaluation is done after parsing the config file
(if any) and before initializing the browser.")
      (:name :load
       :short #\l
       :long "load"
       :arg-parser #'identity
       :description "Load the Lisp file.  Can be specified multiple times.
Without --quit or --remote, the loading is done after parsing the config file
(if any) and before initializing the browser.")
      (:name :quit
       :short #\q
       :long "quit"
       :description "Quit after --load or --eval.")
      (:name :mcp
       :long "mcp"
       :description "Start an MCP server on 127.0.0.1 when Nyxt starts.
The URL is printed and written to SOCKET.mcp, next to --socket.")
      (:name :mcp-port
       :long "mcp-port"
       :arg-parser (lambda (port) (parse-integer port))
       :description "Port for the MCP server. 0 chooses a free port.
Implies --mcp.")
      (:name :remote
       :short #\r
       :long "remote"
       :description
       "Send the --eval and --load arguments to the running instance of Nyxt.
Unless --quit is specified, also send s-expressions from the standard input.
The remote instance must be listening on a socket which you can specify with
--socket and have the `remote-execution-p' browser slot to non-nil."))))
;; Also define command line options at read-time because we parse
;; `opts::*options*' in `start'.
(eval-always (define-opts))

(define-command quit (&optional (code 0))
  "Quit Nyxt."
  (let ((*quitting-nyxt-p* t))
    (when (slot-value *browser* 'ready-p)
      (hooks:run-hook (before-exit-hook *browser*))
      ;; Unready browser:
      ;; - after the hook, so that on hook error the browser is still ready;
      ;; - before the rest, so to avoid nested `quit' calls.
      (setf (slot-value *browser* 'ready-p) nil)
      (setf (slot-value *browser* 'exit-code) code)
      (mapcar #'ffi-window-delete (window-list))
      (stop-mcp-server)
      (when (socket-thread *browser*)
        (destroy-thread* (socket-thread *browser*))
        ;; Warning: Don't attempt to remove socket-path if socket-thread was not
        ;; running or we risk removing an unrelated file.
        (let ((socket (files:expand *socket-file*)))
          (when (uiop:file-exists-p socket)
            (log:info "Deleting socket ~s." socket)
            (uiop:delete-file-if-exists socket))))
      (ffi-kill-browser *browser*)
      (files:join-workers)
      ;; Reset global state.
      (setf *browser* nil
            *options* nil)
      (uninstall *renderer*)
      (restore-independent-context)
      ;; Destroy all kernel threads.
      (lparallel.kernel:end-kernel))))

(cffi:defcallback handle-interrupt
    :void ((signum :int) (siginfo :pointer) (ptr :pointer))
  (declare (ignore signum siginfo ptr))
  (quit))

(defvar *relocatable-foreign-libraries* '()
  "Shared libraries opened while the image was built.
SBCL reopens saved libraries before `sb-ext:*init-hooks*' run, using the
path from the build machine. These are left out of the image and loaded
again from that path when it still exists, or from the AppImage or Flatpak.")

(defun relocatable-library-p (namestring)
  "Whether NAMESTRING is a library this image opened, rather than the loader."
  (and namestring
       (plusp (length namestring))
       (not (search "linux-vdso" namestring))
       (not (search "ld-linux" namestring))))

(defun foreign-library-candidates (namestring)
  "Paths to try when loading the library that was opened from NAMESTRING."
  (let ((base (file-namestring (uiop:parse-native-namestring namestring)))
        (candidates '()))
    (when (search "libcl-clipboard" base)
      (when-let ((override (uiop:getenv "CL_CLIPBOARD_LIBRARY")))
        (push override candidates)))
    (when-let ((flatpak-id (uiop:getenv "FLATPAK_ID")))
      (when (plusp (length flatpak-id))
        (dolist (directory '("/app/lib/" "/app/lib/cef/" "/app/bin/"))
          (push (uiop:native-namestring
                 (uiop:merge-pathnames*
                  base
                  (uiop:ensure-directory-pathname
                   (uiop:parse-native-namestring directory))))
                candidates))))
    (when-let ((appdir (uiop:getenv "APPDIR")))
      (let ((root (uiop:ensure-directory-pathname
                   (uiop:parse-native-namestring appdir))))
        (dolist (directory '("usr/bin/" "usr/lib/" "usr/lib/cef/"))
          (push (uiop:native-namestring
                 (uiop:merge-pathnames*
                  base
                  (uiop:ensure-directory-pathname
                   (uiop:merge-pathnames* directory root))))
                candidates))))
    (when sb-ext:*runtime-pathname*
      (let ((runtime-dir (uiop:pathname-directory-pathname sb-ext:*runtime-pathname*)))
        (dolist (directory (list runtime-dir
                                 (uiop:merge-pathnames* #p"../Frameworks/" runtime-dir)))
          (push (uiop:native-namestring (uiop:merge-pathnames* base directory))
                candidates))))
    (push namestring candidates)
    (push base candidates)
    (nreverse candidates)))

(defun reload-relocatable-libraries ()
  "Load the shared libraries recorded by `prepare-relocatable-libraries'."
  (let ((loaded-ssl-p nil)
        (loaded-crypto-p nil))
    (dolist (namestring *relocatable-foreign-libraries*)
      (let ((path (find-if (lambda (candidate)
                             (and candidate
                                  (plusp (length candidate))
                                  (or (not (position #\/ candidate))
                                      (uiop:file-exists-p candidate))))
                           (foreign-library-candidates namestring))))
        (when path
          (handler-case
              (progn
                (sb-alien:load-shared-object path :dont-save t)
                (when (search "libssl" path)
                  (setf loaded-ssl-p t))
                (when (search "libcrypto" path)
                  (setf loaded-crypto-p t)))
            (error (condition)
              (format t "~&Could not load ~a from ~a: ~a~%" namestring path condition)
              (finish-output))))))
    (when (and loaded-ssl-p loaded-crypto-p)
      (pushnew :cl+ssl-foreign-libs-already-loaded *features*))
    (sb-sys:update-alien-linkage-table t)))

(export-always 'prepare-relocatable-libraries)
(defun prepare-relocatable-libraries ()
  "Drop build-machine library paths from the image about to be saved.
Call this after the application system is loaded and before `asdf:make'."
  (setf *relocatable-foreign-libraries* '())
  (dolist (object sb-sys:*shared-objects*)
    (let ((namestring (sb-alien::shared-object-namestring object)))
      (when (relocatable-library-p namestring)
        (push namestring *relocatable-foreign-libraries*)
        (setf (sb-alien::shared-object-dont-save object) t))))
  (pushnew 'reload-relocatable-libraries sb-ext:*init-hooks*)
  *relocatable-foreign-libraries*)

(-> system-ca-file () (values (or null string) &optional))
(defun system-ca-file ()
  "A PEM CA bundle, or NIL.
An existing SSL_CERT_FILE is used. Otherwise the first file present in the
usual distribution locations, then the copy shipped in an AppImage."
  (flet ((existing (path)
           (when (and (stringp path)
                      (plusp (length path))
                      (uiop:file-exists-p path))
             path)))
    (or (existing (uiop:getenv "SSL_CERT_FILE"))
        (when sb-ext:*runtime-pathname*
          (existing
           (uiop:native-namestring
            (uiop:merge-pathnames*
             #p"../Resources/cert.pem"
             (uiop:pathname-directory-pathname sb-ext:*runtime-pathname*)))))
        (some #'existing
              '("/etc/ssl/certs/ca-certificates.crt"
                "/etc/pki/ca-trust/extracted/pem/tls-ca-bundle.pem"
                "/etc/pki/tls/certs/ca-bundle.crt"
                "/etc/ssl/ca-bundle.pem"
                "/etc/ssl/cert.pem"))
        (when-let ((appdir (uiop:getenv "APPDIR")))
          (existing
           (uiop:native-namestring
            (uiop:merge-pathnames*
             #p"usr/ssl/cert.pem"
             (uiop:ensure-directory-pathname
              (uiop:parse-native-namestring appdir)))))))))

(defun ensure-ssl-cert-file ()
  "Point OpenSSL at `system-ca-file' when SSL_CERT_FILE is unset.
The library compiled into a foreign binary looks for certificates in its build
directory. On another distribution that directory is missing and every Lisp
download fails verification."
  (unless (uiop:getenv "SSL_CERT_FILE")
    (when-let ((ca-file (system-ca-file)))
      (require :sb-posix)
      (uiop:symbol-call :sb-posix :setenv "SSL_CERT_FILE" ca-file 1))))

#+(and darwin sbcl)
(cffi:defcstruct darwin-pollfd
  (fd :int)
  (events :short)
  (revents :short))

#+(and darwin sbcl)
(cffi:defcfun ("poll" darwin-poll) :int
  (fds (:pointer (:struct darwin-pollfd)))
  (nfds :unsigned-int)
  (timeout :int))

#+(and darwin sbcl)
(defvar *original-unix-simple-poll* nil)

#+(and darwin sbcl)
(defun darwin-high-fd-poll (fd direction to-msec)
  (let ((events (ecase direction
                  (:input 3)
                  (:output 4)))
        (deadline (when (and (integerp to-msec) (>= to-msec 0))
                    (+ (* (get-internal-real-time)
                          (/ 1000 internal-time-units-per-second))
                       to-msec))))
    (cffi:with-foreign-object (pfd '(:struct darwin-pollfd))
      (loop
        (let ((timeout (cond
                         ((or (null to-msec) (minusp to-msec)) -1)
                         (t (min #x7fffffff
                                 (max 0
                                      (ceiling (- deadline
                                                  (* (get-internal-real-time)
                                                     (/ 1000 internal-time-units-per-second))))))))))
          (setf (cffi:foreign-slot-value pfd '(:struct darwin-pollfd) 'fd) fd
                (cffi:foreign-slot-value pfd '(:struct darwin-pollfd) 'events) events
                (cffi:foreign-slot-value pfd '(:struct darwin-pollfd) 'revents) 0)
          (let ((rc (darwin-poll pfd 1 timeout)))
            (cond
              ((plusp rc)
               (let ((revents (cffi:foreign-slot-value pfd '(:struct darwin-pollfd) 'revents)))
                 (return (not (zerop (logand revents (logior events 8 16 32)))))))
              ((zerop rc)
               (return nil))
              ((= (sb-alien:get-errno) 4))
              (t
               (error "Syscall poll(2) failed on fd ~d: ~a."
                      fd (sb-int:strerror (sb-alien:get-errno)))))))))))

#+(and darwin sbcl)
(defun ensure-darwin-high-fd-poll ()
  (unless *original-unix-simple-poll*
    (setf *original-unix-simple-poll* (fdefinition 'sb-unix:unix-simple-poll))
    (sb-ext:without-package-locks
      (setf (fdefinition 'sb-unix:unix-simple-poll)
            (lambda (fd direction to-msec)
              (if (and (integerp fd) (>= fd 1024))
                  (darwin-high-fd-poll fd direction to-msec)
                  (funcall *original-unix-simple-poll* fd direction to-msec)))))))

(export-always 'entry-point)
(defun entry-point ()
  "Read the CLI arguments and start the browser.
This is the entry point of the binary program.
Don't run this from a REPL, prefer `start' instead."
  (define-opts)
  (multiple-value-bind (options free-args)
      (handler-bind ((opts:unknown-option #'handle-malformed-cli-arg)
                     (opts:missing-arg #'handle-malformed-cli-arg)
                     (opts:arg-parser-failed #'handle-malformed-cli-arg))
        (opts:get-opts))
    (setf *run-from-repl-p* nil)
    (apply #'start (append options (list :urls free-args)))))

(defun eval-expr (expr)
  "Evaluate the form EXPR (string) and print the result of the last expression."
  (with-input-from-string (input expr)
    (let ((*package* (find-package :nyxt-user)))
      (flet ((eval-protect (s-exp)
               (with-protect ("Error in s-exp evaluation: ~a" :condition)
                 (eval s-exp))))
        (with-protect ("Error in s-exp reader: ~a" :condition)
          (when-let ((sexps (safe-slurp-stream-forms input)))
            (mapc #'eval-protect (butlast sexps))
            (format t "~&~a~&" (eval-protect (alex:last-elt sexps)))))))))

(defun parse-urls (expr)
  "Do _not_ evaluate EXPR and try to parse URLs that were sent to it.
EXPR is expected to be as per the expression sent in `listen-or-query-socket'."
  (let* ((urls (ignore-errors (rest (read-from-string expr nil))))
         (urls (ignore-errors (remove-if #'url-empty-p (mapcar #'url urls)))))
    (unless urls
      (log:warn "Could not extract URLs from ~s." expr))
    urls))

(defun listen-socket ()
  "Listen to to see if requests arise to open URLs or evaluate s-expressions."
  (files:with-paths ((socket-path *socket-file*))
    (let ((native-socket-path (uiop:native-namestring socket-path)))
      (ensure-directories-exist socket-path :mode #o700)
      (iolib:with-open-socket (s :address-family :local
                                 :connect :passive
                                 :local-filename native-socket-path)
        (isys:chmod native-socket-path #o600)
        (log:info "Listening to socket: ~s" socket-path)
        (loop as connection = (iolib:accept-connection s)
              while connection
              do (with-protect ("Error in socket listener: ~a" :condition)
                   (unwind-protect
                        (when-let ((expr (uiop:slurp-stream-string connection)))
                          (unless (uiop:emptyp expr)
                            (cond ((remote-execution-p *browser*)
                                   (log:info "External evaluation request: ~s" expr)
                                   (eval-expr expr))
                                  ((parse-urls expr)
                                   (ffi-within-renderer-thread
                                    (lambda () (open-urls (parse-urls expr))))
                                   (when (current-window)
                                     (ffi-window-to-foreground
                                      (current-window))))
                                  (t (make-window)))))
                     (ignore-errors (close connection)))))))))

(defun listening-socket-p ()
  (ignore-errors
   (iolib:with-open-socket (s :address-family :local
                              :remote-filename (uiop:native-namestring
                                                (files:expand *socket-file*)))
     (iolib:socket-connected-p s))))

(defvar *independent-context* nil
  "Previous `XDG_DATA_HOME' while an independent REPL start is running.
NIL when this image is using the default data directory.")

(defvar *independent-cache-path* nil
  "CEF cache directory for an independent REPL start, or NIL.")

(defun independent-context-root ()
  "Directory that holds one REPL instance's private socket, history, and cache."
  (uiop:ensure-directory-pathname
   (format nil "/tmp/nyxt-repl-~d/"
           #+sbcl (sb-unix:unix-getpid)
           #-sbcl 0)))

(defun prepare-independent-context (options)
  "Give OPTIONS a private socket, history directory, and CEF cache.
The running Nyxt keeps the default socket, history, and `~/.cache/cl-cef'."
  (let* ((root (independent-context-root))
         (data-home (uiop:ensure-directory-pathname
                     (merge-pathnames "data/" root)))
         (cache (uiop:ensure-directory-pathname
                 (merge-pathnames "cache/cl-cef/" root)))
         (socket (or (getf options :socket)
                     (uiop:native-namestring
                      (merge-pathnames "nyxt.socket" root)))))
    (ensure-directories-exist data-home)
    (ensure-directories-exist cache)
    (setf *independent-context* (uiop:getenv "XDG_DATA_HOME")
          *independent-cache-path* (uiop:native-namestring cache))
    (setf (uiop:getenv "XDG_DATA_HOME") (uiop:native-namestring data-home))
    (format t "Starting Nyxt in an independent context.~%Socket: ~a~%Cache: ~a~%Data: ~a~%"
            socket *independent-cache-path* data-home)
    (append (list :socket socket) options)))

(defun restore-independent-context ()
  "Put back `XDG_DATA_HOME' saved by `prepare-independent-context'."
  (when *independent-cache-path*
    (setf (uiop:getenv "XDG_DATA_HOME") (or *independent-context* "")
          *independent-context* nil
          *independent-cache-path* nil)))

(defun apply-independent-cache-path (browser)
  "Point BROWSER at `*independent-cache-path*' when that path is set."
  (when *independent-cache-path*
    (let* ((package (find-package :cef))
           (accessor (and package (find-symbol "CACHE-PATH" package))))
      (when (and accessor (fboundp accessor) (fboundp `(setf ,accessor)))
        (funcall (fdefinition `(setf ,accessor))
                 *independent-cache-path*
                 browser)))))

(-> listen-or-query-socket ((or null (cons quri:uri *))) *)
(defun listen-or-query-socket (urls)
  "If another Nyxt is listening on the socket, tell it to open URLS.
Otherwise bind socket and return the listening thread."
  (let ((socket-path (files:expand *socket-file*)))
    (if (listening-socket-p) ;; Check if Nyxt is already running.
        (iolib:with-open-socket
            (s :address-family :local
               :remote-filename (uiop:native-namestring socket-path))
          (if urls
            (progn
              (log:info "Nyxt started, trying to open URL(s): ~{~a~^, ~}" urls)
              (format s "~s" `(open-urls ,@(mapcar #'quri:render-uri urls))))
            (progn
              (log:info "Nyxt started, opening new window.")
              (format s "~s" `(make-window)))))
        (progn
          (uiop:delete-file-if-exists socket-path)
          (run-thread "socket listener"
            (listen-socket))))))

(defun remote-eval (expr)
  "If another Nyxt is listening on the socket, tell it to evaluate EXPR."
  (if (listening-socket-p)
      (iolib:with-open-socket (s :address-family :local
                                 :remote-filename (uiop:native-namestring
                                                   (files:expand *socket-file*)))
        (write-string expr s))
      (progn
        (log:info "No instance running.")
        (uiop:quit 0 #+bsd nil))))

(eval-always
  (defvar %start-args
    (mapcar (compose #'intern #'symbol-name #'opts::name) opts::*options*)))

(export-always 'start)
(defun start #.(append '(&rest options &key urls independent) %start-args)
  #.(format nil "Parse command line or REPL options then start the browser.
Load URLS if any (a list of strings).

This function focuses on OPTIONS parsing.  For the actual startup procedure, see
`start-browser'.

The OPTIONS are the same as the command line options.

When INDEPENDENT is true, start a separate instance with its own socket,
CEF cache, and history directory.

~a" (with-output-to-string (s) (opts:describe :stream s)))
  (declare #.(cons 'ignorable (append '(independent) %start-args)))
  #+(and darwin sbcl)
  (ensure-darwin-high-fd-poll)
  (ensure-ssl-cert-file)
  ;; Nyxt extensions should be made accessible straight from the beginning,
  ;; e.g. before a script is run.
  (pushnew 'nyxt-source-registry asdf:*default-source-registries*)
  (asdf:clear-configuration)
  (let ((source-directory (files:expand *source-directory*)))
    (if (uiop:directory-exists-p source-directory)
        (set-nyxt-source-location source-directory)
        (log:debug "Nyxt source directory not found.")))
  ;; Initialize the lparallel kernel.
  (initialize-lparallel-kernel)
  ;; Options should be accessible anytime, even when run from the REPL.
  (setf *options* options)
  (destructuring-bind (&key verbose help version
                         system-information load eval quit remote
                       &allow-other-keys)
      options
    (if verbose
        (progn
          (log:config :debug)
          (format t "Arguments parsed: ~a and ~a~&" options urls))
        (log:config :pattern *log-pattern*))
    (cond
      (help
       (opts:describe :prefix "nyxt [options] [URLs]"))
      (version
       (format t "Nyxt version ~a~&" +version+))
      (system-information
       (princ (system-information)))
      ((or remote (and (or load eval) quit))
       (start-load-or-eval))
      (t
       (with-protect ("Error: ~a" :condition)
         (when independent
           (setf options (prepare-independent-context options)
                 *options* options))
         (unwind-protect
              (start-browser urls)
           (unless *browser*
             (restore-independent-context))))))
    (unless *run-from-repl-p* (uiop:quit 0 #+bsd nil))))

(defun load-or-eval (&key remote)
  (when remote
    (log:info "Probing remote instance listening to ~a."
              (files:expand *socket-file*)))
  (loop for (opt value . nil) on *options*
        do (match opt
             (:load (let ((value (uiop:truename* value)))
                      (if remote
                          (remote-eval (format nil "~s" `(load-lisp ,value)))
                          (load-lisp value))))
             (:eval (if remote
                        (remote-eval value)
                        (eval-expr value)))))
  (when (and remote (not (getf *options* :quit)))
    (log:info "Reading s-expressions from standard input (end with Ctrl+d).")
    (handler-case (loop for sexp = (read)
                        do (remote-eval (write-to-string sexp)))
      (end-of-file ()
        (log:info "Quitting interpreter."))))
  (when remote
    (uiop:quit 0 #+bsd nil)))

(defun start-load-or-eval ()
  "Evaluate Lisp.
The evaluation may happen on its own instance or on an already running instance."
  (let ((remote (getf *options* :remote)))
    (unless remote
      (let ((user-package (find-package :nyxt-user)))
        (load-lisp (files:expand *auto-config-file*) :package user-package)
        (load-lisp (files:expand *config-file*) :package user-package)))
    (load-or-eval :remote remote)))

(defun start-browser (url-strings)
  "Start Nyxt.
First load `*auto-config-file*' if any.
Then load `*config-file*' if any.
Instantiate `*browser*'.
Finally, run the browser, load URL-STRINGS if any, then run
`after-init-hook'."
  (restart-case
      (progn
        (when *browser*
          (error 'browser-already-started
                 :message "Another global browser instance is already running."))
        (let ((log-path (files:expand *log-file*)))
          (unless (files:nil-pathname-p log-path)
            (uiop:delete-file-if-exists log-path) ; Otherwise `log4cl' appends.
            (log:config :backup nil :pattern *log-pattern* :daily log-path)))
        (format t "Nyxt version ~a~&" +version+)
        (log:info "Source location: ~s" (files:expand *source-directory*))
        (install *renderer*)
        (let* ((urls (remove-if #'url-empty-p (mapcar #'url url-strings)))
               (startup-timestamp (time:now))
               (startup-error-reporter nil))
          (if (or (null (files:expand *socket-file*))
                  (not (listening-socket-p)))
              (progn
                (load-lisp (files:expand *auto-config-file*)
                           :package (find-package :nyxt-user))
                (multiple-value-bind (condition backtrace)
                    (load-lisp (files:expand *config-file*)
                               :package (find-package :nyxt-user))
                  (when backtrace
                    (setf startup-error-reporter
                          (lambda ()
                            (echo-warning "~a" condition)
                            (error-in-new-window "Configuration file errors"
                                                 (princ-to-string condition)
                                                 backtrace)))))
                (load-or-eval :remote nil)
                (setf *browser*
                      (make-instance
                       'browser
                       :startup-error-reporter-function startup-error-reporter
                       :startup-timestamp startup-timestamp
                       :socket-thread
                       (unless
                           (nfiles:nil-pathname-p (files:expand *socket-file*))
                         (listen-or-query-socket urls))))
                (apply-independent-cache-path *browser*)
                (when (or (getf *options* :mcp) (getf *options* :mcp-port))
                  (start-mcp-server (or (getf *options* :mcp-port) 0)))
                ;; This must be done in a separate thread because the calling
                ;; thread may have set `*package*' as an initial-binding (see
                ;; `bt:make-thread'), as is the case with the SLY mrepl thread.
                (bt:make-thread (lambda () (in-package :nyxt-user)))
                (ffi-initialize *browser* urls startup-timestamp)
                (lpara:force (slot-value *browser* 'startup-promise)))
              (listen-or-query-socket urls))))
    (quit ()
      :report "Run `nyxt:quit' and try again."
      (quit)
      (start-browser url-strings))
    (force-quit ()
      :report "Run `nyxt:quit' and set `*browser*' to NIL in any case."
      (ignore-errors (quit))
      (setf *browser* nil)
      (start-browser url-strings))))

(defun restart-with-message (&key condition backtrace)
  (flet ((set-error-message (condition backtrace)
           (let ((*package* (find-package :cl)))
             (write-to-string
              `(hooks:add-hook
                (nyxt:after-init-hook nyxt:*browser*)
                (make-instance
                 'hooks:handler
                 :fn (lambda ()
                       (setf (nyxt::startup-error-reporter-function *browser*)
                             (lambda ()
                               (nyxt:echo-warning
                                "Restarted due to configuration error: ~a"
                                ,(princ-to-string condition))
                               (nyxt::error-in-new-window
                                "Initialization error"
                                ,(princ-to-string condition)
                                ,backtrace))))
                 :name 'error-reporter))))))
    (log:warn "Restarting with ~s."
              (append (uiop:raw-command-line-arguments) '("--no-config"
                                                          "--no-auto-config")))
    (uiop:launch-program (append (uiop:raw-command-line-arguments)
                                 `("--no-config"
                                   "--no-auto-config"
                                   "--eval"
                                   ,(set-error-message condition backtrace))))
    (quit 1)))

(define-command nyxt-init-time ()
  "Return the duration of Nyxt initialization."
  (echo "~,2f seconds" (slot-value *browser* 'init-time)))
