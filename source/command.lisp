;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt)

(defvar *command-list* '()
  "The list of known commands, for internal use only.")

(defvar *command-list-generation* 0
  "Incremented whenever `*command-list*' changes.")

(define-class command (standard-generic-function)
  ((visibility
    :mode
    :type (member :global :mode :anonymous)
    :reader t
    :writer nil
    :documentation "Sets whether command is listed in `command-source'.

- `:global' always lists it.  This is mostly useful for third-party packages to
define globally-accessible commands without polluting the official Nyxt
packages.

- `:mode' lists it when the corresponding mode is active.

- `:anonymous' never lists it.")
   (last-access
    (time:now)
    :type time:timestamp
    :documentation "Last time this command was called from prompt buffer.
Useful to sort the commands by most recent use."))
  (:metaclass closer-mop:funcallable-standard-class)
  (:export-class-name-p t)
  (:export-accessor-names-p t)
  (:export-predicate-name-p t)
  (:documentation "Commands are interactive functions.
(As in Emacs.)

Commands are funcallable.

We need a `command' class for multiple reasons:
- Identify commands uniquely.

- Customize prompt buffer display value with properties.

- Last access: This is useful to sort command by the time they were last
  called.  The only way to do this is to persist the command instances.

Since they are generic functions, they can be specialize with `:before',
`:after' and `:around' qualifiers, effectively acting as hooks.
These specializations are reserved to the user."))

(defmethod name ((command command))
  "A useful shortcut."
  (closer-mop:generic-function-name command))

(defun initialize-command (command lambda-expression)
  (when (uiop:emptyp (closer-mop:generic-function-name command))
    (alex:required-argument 'name))
  (when lambda-expression
    ;; `closer-mop:ensure-method' calls `add-method' which reinitializes the
    ;; command / generic function, thus running `initialize-command' twice each
    ;; time.  TODO: Can we avoid this?
    (closer-mop:ensure-method command lambda-expression)
    (when (uiop:emptyp (documentation command t))
      (let ((doc (nth-value 2 (alex:parse-body (rest (rest lambda-expression)) :documentation t))))
        (if (and (uiop:emptyp doc)
                 (not (eq :anonymous (visibility command))))
            (error "Command ~a requires documentation." (name command))
            (setf (documentation command 'function) doc)))))
  (unless (eq :anonymous (visibility command))
    ;; Overwrite previous command:
    (setf *command-list* (delete (closer-mop:generic-function-name command) *command-list*
                                 :key #'closer-mop:generic-function-name))
    (push command *command-list*)
    (incf *command-list-generation*)))

(defmethod initialize-instance :after ((command command) &key lambda-expression &allow-other-keys)
  (initialize-command command lambda-expression))
(defmethod reinitialize-instance :after ((command command) &key lambda-expression &allow-other-keys)
  (initialize-command command lambda-expression))

(defun find-command (name)
  (find name *command-list* :key #'name))

;; TODO: Can we use `alex:named-lambda'?  How do we get the name then?
(export-always 'make-command)
(defun make-command (name lambda-expression &optional (visibility :anonymous))
  "Return an non-globally defined command named NAME."
  (make-instance 'command :name name
                          :lambda-expression lambda-expression
                          :visibility visibility))

(export-always 'lambda-command)
(defmacro lambda-command (name args &body body)
  "ARGS may only be a list of required arguments (optional and keyword argument
not allowed).

Example:

\(let ((source (make-my-source)))
  (lambda-command open-file* (files)
    \"Open files in some way.\"
    ;; Note that `source' is captured in the closure.
    (mapc (opener source) files)))"
  (let ((doc (nth-value 2 (alex:parse-body body :documentation t))))
    (alex:with-gensyms (closed-over-body)
      ;; Warning: `make-command' takes a lambda-expression as an unevaluated list,
      ;; thus the BODY environment is not that of the lexical environment
      ;; (closures would thus fail to close over).  To avoid this problem, we capture
      ;; the lexical environment in a lambda.
      ;;
      ;; Note that this relies on the assumption that ARGS is just a list of
      ;; _required arguments_, which is a same assumption for prompt buffer actions.
      ;; We could remove this limitation with some argument parsing.
      `(let ((,closed-over-body (lambda ,args ,@body)))
         (make-command ',name
                       (list 'lambda ',args ,doc (list 'apply ,closed-over-body  '(list ,@args))))))))

(export-always 'lambda-mapped-command)
(defmacro lambda-mapped-command (function-symbol)
  "Define a command which `mapcar's FUNCTION-SYMBOL over a list of arguments."
  (let ((name (intern (str:concat (string function-symbol) "-*"))))
    `(lambda-command ,name (arg-list)
       ,(documentation function-symbol 'function)
       (mapcar ',function-symbol arg-list))))

(export-always 'lambda-unmapped-command)
(defmacro lambda-unmapped-command (function-symbol)
  "Define a command which calls FUNCTION-SYMBOL over the first element of a list
of arguments."
  (let ((name (intern (str:concat (string function-symbol) "-1"))))
    `(lambda-command ,name (arg-list)
       ,(documentation function-symbol 'function)
       (,function-symbol (first arg-list)))))

(eval-always
  (defun generalize-lambda-list (lambda-list)
    "Return a lambda-list compatible with generic-function definitions.
Generic function lambda lists differ from ordinary lambda list in some ways;
see HyperSpec '3.4.2 Generic Function Lambda Lists'."
    (multiple-value-bind (required optional rest keywords aok? aux key?)
        (alex:parse-ordinary-lambda-list
         (closer-mop:extract-lambda-list lambda-list))
      (declare (ignore aux))
      (sera:unparse-ordinary-lambda-list required (mapcar #'first optional) rest (mapcar #'cadar keywords) aok? nil key?))))

(export-always 'define-command)
(defmacro define-command (name (&rest arglist) &body body)
  "Define new command NAME.
`define-command' syntax is similar to `defmethod'.

Example:

\(define-command play-video-in-current-page (buffer)
  \"Play video in BUFFER.\"
  (uiop:run-program (list \"mpv\" (render-url (url buffer)))))"
  (let ((doc (or (nth-value 2 (alex:parse-body body :documentation t)) "")))
    `(progn
       (export-always ',name (symbol-package ',name))
       ;; Warning: We use `defgeneric' instead of `make-instance' (or even
       ;; `ensure-generic-function') so that the compiler stores source location
       ;; information (for "go to definition" to work).
       (sera:lret ((gf (defgeneric ,name (,@(generalize-lambda-list arglist))
                         (:documentation ,doc)
                         (:method (,@arglist) ,@body)
                         (:generic-function-class command))))
         (setf (slot-value gf 'visibility) :mode)))))

(export-always 'define-command-global)
(defmacro define-command-global (name (&rest arglist) &body body)
  "Like `define-command' but mark the command as global.
This means it will be listed in `command-source' when the global option is on.
This is mostly useful for third-party packages to define globally-accessible
commands without polluting Nyxt packages."
  `(sera:lret ((cmd (define-command ,name (,@arglist) ,@body)))
     (setf (slot-value cmd 'visibility) :global)))

(export-always 'delete-command)
(defun delete-command (name)
  "Remove command NAME, if any.
Any function or macro definition of NAME is also removed,
regardless of whether NAME is defined as a command."
  (setf *command-list* (delete name *command-list* :key #'name))
  (incf *command-list-generation*)
  (fmakunbound name))

(-> list-all-maybe-subpackages () (list-of types:package-designator))
(defun list-all-maybe-subpackages ()
  (remove-if-not (lambda (pkg) (find #\/ (package-name pkg)))
                 (list-all-packages)))

(export-always 'subpackage-p)
(-> subpackage-p (types:package-designator types:package-designator) (values boolean &optional))
(defun subpackage-p (subpackage package)
  "Return non-nil if SUBPACKAGE is a subpackage of PACKAGE or is PACKAGE itself.
A subpackage has a name that starts with that of PACKAGE followed by a '/' separator."
  (or (eq (find-package subpackage) (find-package package))
      (uiop:string-prefix-p (uiop:strcat (package-name package) "/")
                            (package-name subpackage))))

(export-always 'subpackages)
(-> subpackages (types:package-designator) (list-of types:package-designator))
(defun subpackages (package)
  "Return all subpackages of PACKAGE, including itself."
  (append (list package)
          (remove-if-not (lambda (p) (subpackage-p p package))
                         (list-all-maybe-subpackages))))

(-> nyxt-subpackage-p (types:package-designator) boolean)
(defun nyxt-subpackage-p (package)
  "Return non-nil if PACKAGE is a sub-package of `nyxt'."
  (subpackage-p package :nyxt))

(-> nyxt-user-subpackage-p (types:package-designator) boolean)
(defun nyxt-user-subpackage-p (package)
  "Return non-nil if PACKAGE is a sub-package of `nyxt' or `nyxt-user'."
  (subpackage-p package :nyxt-user))

(defun nyxt-packages ()
  "Return all Nyxt packages.
See also `nyxt-user-packages', `nyxt-extension-packages' and `non-nyxt-packages'."
  (sera:filter #'nyxt-subpackage-p (list-all-packages)))

(defun nyxt-user-packages ()
  "Return all Nyxt user packages."
  (sera:filter #'nyxt-user-subpackage-p (list-all-packages)))

(defun nyxt-extension-packages ()
  "Return all the Nyxt extension packages.
A package is considered an extension one if its name is \"nx-\"-prefixed."
  (remove-if-not (curry #'str:starts-with-p "NX-") (list-all-packages)
                 :key #'package-name))

(defun non-nyxt-packages ()
  "Return the packages that are not related to Nyxt.
It's the complement of `nyxt-packages' and `nyxt-user-packages'."
  (set-difference (list-all-packages)
                  (append (nyxt-packages) (nyxt-user-packages))))

(define-class slot ()
  ((name nil
         :type (or symbol null))
   (class-sym nil
              :type (or symbol null))))

(defun class-slots (class-sym &key (visibility :any))
  "Return the list of slots with VISIBILITY."
  (sym:filter-symbols visibility (mopu:slot-names class-sym)))

(defmethod prompter:object-attributes ((slot slot) (source prompter:source))
  (declare (ignore source))
  `(("Name" ,(string (name slot)))
    ("Class" ,(string (class-sym slot)))))

(defun package-slots (packages &optional (visibility :any))
  "Return the list of all slot symbols in PACKAGES.
See `sym:package-symbols'."
  (mappend (lambda (class-sym)
             (mapcar (lambda (slot) (make-instance 'slot
                                                   :name slot
                                                   :class-sym class-sym))
                     (class-slots class-sym :visibility visibility)))
           (sym:package-classes packages)))

(sym:define-symbol-type command (function)
  (command-p (ignore-errors (symbol-function sym:%symbol%))))

(defvar *mode-command-packages* (make-hash-table :test #'eq)
  "Packages whose commands belong to a mode symbol, including parent modes.")

(defun mode-command-packages (mode-symbol)
  "Return the packages whose commands MODE-SYMBOL lists.
The result is cached. Parent mode packages are included."
  (or (gethash mode-symbol *mode-command-packages*)
      (setf (gethash mode-symbol *mode-command-packages*)
            (let ((packages (list (symbol-package mode-symbol))))
              (dolist (superclass (mopu:superclasses mode-symbol))
                (let ((name (class-name superclass)))
                  (when (funcall (symbol-function (find-symbol "MODE-SYMBOL-P" :nsymbols))
                                 name)
                    (pushnew (symbol-package name) packages :test #'eq))))
              packages))))

(defun list-commands (&key global-p mode-symbols)
  "List commands.
Commands are instances of the `command' class.
When MODE-SYMBOLS are provided, list only the commands that belong to the
corresponding mode packages or of a parent mode packages.  Otherwise list all
commands. Additionally, list all commands within the Nyxt package.
With MODE-SYMBOLS and GLOBAL-P, include global commands."
  ;; TODO: Make sure we list commands of inherited modes.
  (if mode-symbols
      (let ((packages (make-hash-table :test #'eq)))
        (dolist (mode-symbol mode-symbols)
          (dolist (package (mode-command-packages mode-symbol))
            (setf (gethash package packages) t)))
        (remove-if
         (lambda (command)
           (and (or (not global-p)
                    (not (eq :global (visibility command))))
                (not (gethash (symbol-package (name command)) packages))))
         *command-list*))
      *command-list*))

(defun list-mode-commands (mode-symbol)
  "List commands.
Commands are instances of the `command' class.  Only commands defined within the
context of a mode are listed."
  (remove-if-not
   (lambda (command)
     (eq (symbol-package (name command))
         (symbol-package mode-symbol)))
   *command-list*))

(defun command-required-argument (command)
  "Return COMMAND's first required argument symbol, or nil."
  (when (typep command 'generic-function)
    (first (closer-mop:generic-function-argument-precedence-order command))))

(defun command-primary-method (command)
  "Return COMMAND's primary method, or nil."
  (when (typep command 'generic-function)
    (let ((methods (closer-mop:generic-function-methods command)))
      (or (find nil methods :key #'method-qualifiers)
          (first methods)))))

(defun command-first-specializer (command)
  "Return the first specializer class of COMMAND's primary method, or nil."
  (when-let ((method (command-primary-method command)))
    (let ((specializer (first (closer-mop:method-specializers method))))
      (when (typep specializer 'class)
        specializer))))

(defun mode-command-enabled-p (command buffer)
  "Whether COMMAND's mode is enabled in BUFFER, or COMMAND is not mode-scoped."
  (let ((cmd-pkg (and (command-p command)
                      (eq :mode (visibility command))
                      (symbol-package (name command)))))
    (or (null cmd-pkg)
        (eq cmd-pkg (find-package :nyxt))
        (and (modable-buffer-p buffer)
             (some (lambda (mode)
                     (let ((mode-sym (sera:class-name-of mode)))
                       (or (eq cmd-pkg (symbol-package mode-sym))
                           (some (lambda (super)
                                   (eq cmd-pkg (symbol-package (class-name super))))
                                 (mopu:superclasses mode-sym)))))
                   (enabled-modes buffer))))))

(defun command-arguments (command buffer)
  "Return the argument list to invoke COMMAND from BUFFER, and whether it can run."
  (let ((argument (command-required-argument command))
        (specializer (command-first-specializer command)))
    (cond
      ((and buffer (context-buffer-p buffer) (dead-buffer-p buffer))
       (values nil nil))
      ((null argument)
       (if (or (null buffer) (mode-command-enabled-p command buffer))
           (values nil t)
           (values nil nil)))
      ((and specializer (closer-mop:subclassp specializer (find-class 'mode)))
       (if-let ((mode (or (and buffer
                               (find-mode buffer (class-name specializer)))
                          (when-let ((prompt (and buffer
                                                  (not (prompt-buffer-p buffer))
                                                  (window buffer)
                                                  (current-prompt-buffer (window buffer)))))
                            (find-mode prompt (class-name specializer))))))
         (values (list mode) t)
         (values nil nil)))
      ((and specializer (closer-mop:subclassp specializer (find-class 'window)))
       (if-let ((window (and buffer (window buffer))))
         (values (list window) t)
         (values nil nil)))
      ((and specializer (closer-mop:subclassp specializer (find-class 'prompt-buffer)))
       (if-let ((prompt-buffer (cond
                                 ((typep buffer specializer) buffer)
                                 ((and buffer (window buffer))
                                  (let ((prompt (current-prompt-buffer (window buffer))))
                                    (and (typep prompt specializer) prompt))))))
         (if (mode-command-enabled-p command prompt-buffer)
             (values (list prompt-buffer) t)
             (values nil nil))
         (values nil nil)))
      ((and specializer (closer-mop:subclassp specializer (find-class 'panel-buffer)))
       (if-let ((panel (cond
                         ((typep buffer specializer) buffer)
                         ((and buffer (window buffer))
                          (let ((focused (focused-panel (window buffer))))
                            (and (typep focused specializer) focused))))))
         (if (mode-command-enabled-p command panel)
             (values (list panel) t)
             (values nil nil))
         (values nil nil)))
      ((and buffer
            (or (null specializer) (typep buffer specializer))
            (mode-command-enabled-p command buffer))
       (values (list buffer) t))
      (t
       (values nil nil)))))

(defun run-command (command &optional args)
  (handler-case (apply #'funcall command args)
    (prompt-buffer-canceled ()
      (log:debug "Prompt buffer interrupted")
      nil)))

(defun run (command &optional args)
  "Run COMMAND over ARGS and return its result.
This is blocking, see `run-async' for an asynchronous way to run commands."
  (let ((channel (make-channel 1)))
    (run-thread "run command"
      ;; TODO: This `handler-case' overlaps with `with-protect' from `run-thread'.  Factor them!
      (handler-case (lparallel.queue:push-queue (cons t (run-command command args)) channel)
        (condition (c)
          (lparallel.queue:push-queue (cons nil c) channel))))
    (destructuring-bind (success . value) (lparallel.queue:pop-queue channel)
      (if success
          value
          (echo-warning "Error when running ~a: ~a" command value)))))

(defun run-async (command &optional args)
  "Run COMMAND over ARGS asynchronously.
See `run' for a way to run commands in a synchronous fashion and return the
result."
  (run-thread "run-async command"
    (run-command command args)))

(define-command nothing ()                 ; TODO: Replace with ESCAPE special command that allows dispatched to cancel current key stack.
  "A command that does nothing.
This is useful to override bindings to do nothing."
  (values))
