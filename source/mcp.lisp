;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt)

#+sbcl
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-introspect))

(defvar *mcp-server* nil
  "The running MCP server, or NIL.")

(declaim (special *socket-file*))

(defvar *mcp-lock* (bt:make-lock "nyxt mcp")
  "Serializes eval and compilation against the MCP server.")

(defvar *mcp-package* nil
  "Package used when a tool call does not name one.")

(defvar *mcp-max-body* (* 8 1024 1024)
  "Largest HTTP body the MCP server will read.")

(define-class mcp-server ()
  ((bound-port
    0
    :type integer
    :documentation "TCP port the server is bound to.")
   (acceptor
    nil
    :documentation "Passive socket accepting MCP clients.")
   (accept-thread
    nil
    :documentation "Thread blocked in accept.")
   (session-id
    ""
    :type string
    :documentation "Session id handed to the client at initialize.")
   (shut-p
    nil
    :type boolean
    :documentation "Whether the accept loop should stop."))
  (:documentation "Local MCP server for this Lisp image."))

(-> mcp-url (integer) string)
(defun mcp-url (port)
  "HTTP URL of the MCP endpoint on PORT."
  (format nil "http://127.0.0.1:~d/mcp" port))

(-> mcp-endpoint-file () pathname)
(defun mcp-endpoint-file ()
  "File that holds the MCP URL for the current Nyxt process.
It sits next to the Nyxt socket so a launcher can find it without parsing logs."
  (let ((socket (ignore-errors (files:expand *socket-file*))))
    (if (and socket (not (nfiles:nil-pathname-p socket)))
        (uiop:parse-native-namestring
         (concatenate 'string (uiop:native-namestring socket) ".mcp"))
        (uiop:xdg-runtime-dir "nyxt-mcp.url"))))

(defun mcp-write-endpoint (url)
  "Publish URL where a launcher looks for this process's MCP server."
  (let ((path (mcp-endpoint-file)))
    (ensure-directories-exist path)
    (with-open-file (stream path :direction :output
                                 :if-exists :supersede
                                 :if-does-not-exist :create)
      (write-string url stream)
      (terpri stream))))

(defun json-escape (text)
  "Return TEXT escaped for a JSON string."
  (with-output-to-string (out)
    (loop for char across text
          do (case char
               (#\" (write-string "\\\"" out))
               (#\\ (write-string "\\\\" out))
               (#\Newline (write-string "\\n" out))
               (#\Return (write-string "\\r" out))
               (#\Tab (write-string "\\t" out))
               (t (if (char< char #\Space)
                      (format out "\\u~4,'0x" (char-code char))
                      (write-char char out)))))))

(defun json-encode (value)
  "Encode VALUE as a JSON string.
Hash tables are objects, vectors are arrays. :TRUE, :FALSE, and :NULL are
the JSON literals. NIL is not a value."
  (etypecase value
    (string (format nil "\"~a\"" (json-escape value)))
    (integer (princ-to-string value))
    ((eql :true) "true")
    ((eql :false) "false")
    ((eql :null) "null")
    (vector
     (with-output-to-string (out)
       (write-char #\[ out)
       (loop for item across value
             for first = t then nil
             do (unless first (write-char #\, out))
                (write-string (json-encode item) out))
       (write-char #\] out)))
    (hash-table
     (with-output-to-string (out)
       (write-char #\{ out)
       (let ((first t))
         (maphash (lambda (key item)
                    (unless first (write-char #\, out))
                    (setf first nil)
                    (write-string (json-encode (string key)) out)
                    (write-char #\: out)
                    (write-string (json-encode item) out))
                  value))
       (write-char #\} out)))))

(defun jobj (&rest pairs)
  "JSON object from a flat list of string keys and values."
  (let ((table (make-hash-table :test 'equal)))
    (loop for (key value) on pairs by #'cddr
          do (setf (gethash key table) value))
    table))

(defun json-decode (text)
  "Decode one JSON value.
Object keys keep the spelling they had on the wire."
  (let ((json:*json-identifier-name-to-lisp* #'identity)
        (json:*identifier-name-to-key* (lambda (name) (intern name :keyword))))
    (json:decode-json-from-string text)))

(defun jref (object key)
  "Return (values value present-p) for KEY in a decoded JSON object."
  (if (listp object)
      (let ((cell (assoc (intern key :keyword) object :test #'eq)))
        (if cell
            (values (cdr cell) t)
            (values nil nil)))
      (values nil nil)))

(defun jget (object key)
  "Return the value of KEY in a decoded JSON object, or NIL."
  (nth-value 0 (jref object key)))

(defun mcp-clip (text &optional (limit 100000))
  "Shorten TEXT so one tool result cannot fill the reply."
  (if (<= (length text) limit)
      text
      (concatenate 'string (subseq text 0 limit)
                   (format nil "~%... truncated, ~d characters omitted."
                           (- (length text) limit)))))

(defun mcp-lisp-package (arguments)
  "Package named by ARGUMENTS, or the server default."
  (let ((name (jget arguments "package")))
    (cond
      ((or (null name) (and (stringp name) (zerop (length name))))
       (or *mcp-package* (find-package :nyxt-user)))
      ((stringp name)
       (or (find-package name)
           (error "No package named ~a." name)))
      (t (error "Package must be a string.")))))

(defun mcp-integer (arguments key default)
  "Integer argument KEY, or DEFAULT when it was omitted."
  (let ((value (jget arguments key)))
    (cond
      ((null value) default)
      ((integerp value) value)
      ((stringp value) (parse-integer value))
      (t (error "~a must be an integer." key)))))

(defun mcp-find-symbol (text package)
  "Find the symbol named by TEXT without interning a new one.
TEXT may be a bare name, :keyword, package:external, or package::symbol."
  (let* ((text (string-trim '(#\Space #\Tab #\Newline) text))
         (internal (search "::" text))
         (external (and (not internal) (position #\: text))))
    (cond
      ((zerop (length text))
       (error "Missing symbol name."))
      ((char= (char text 0) #\:)
       (or (find-symbol (string-upcase (subseq text 1)) :keyword)
           (error "No keyword ~a." text)))
      (internal
       (let ((owner (find-package (subseq text 0 internal)))
             (name (subseq text (+ internal 2))))
         (unless owner
           (error "No package ~a." (subseq text 0 internal)))
         (or (find-symbol (string-upcase name) owner)
             (find-symbol name owner)
             (error "No symbol ~a in ~a." name (package-name owner)))))
      (external
       (let ((owner (find-package (subseq text 0 external)))
             (name (subseq text (1+ external))))
         (unless owner
           (error "No package ~a." (subseq text 0 external)))
         (multiple-value-bind (symbol status)
             (find-symbol (string-upcase name) owner)
           (unless symbol
             (multiple-value-setq (symbol status) (find-symbol name owner)))
           (unless (and symbol (eq status :external))
             (error "~a is not an external symbol of ~a."
                    name (package-name owner)))
           symbol)))
      (t
       (or (find-symbol (string-upcase text) package)
           (find-symbol text package)
           (error "No symbol ~a in ~a." text (package-name package)))))))

(defun mcp-read-forms (text package)
  "Read every top-level form in TEXT in PACKAGE.
*READ-EVAL* stays NIL, so #. is refused."
  (let ((*package* package))
    (with-input-from-string (stream text)
      (or (safe-slurp-stream-forms stream)
          (error "No form to read.")))))

(defun format-definition-source (source)
  "One line describing a definition SOURCE."
  #+sbcl
  (if (typep source 'sb-introspect:definition-source)
      (let ((pathname (sb-introspect:definition-source-pathname source)))
        (format nil "~a~@[ character ~d~]"
                (if pathname
                    (uiop:native-namestring pathname)
                    "<no file>")
                (sb-introspect:definition-source-character-offset source)))
      (prin1-to-string source))
  #-sbcl
  (prin1-to-string source))

(defun format-xrefs (xrefs)
  "Render SBCL cross-references, or a raw list when the shape differs."
  (cond
    ((null xrefs) "none")
    ((and (consp (first xrefs))
          #+sbcl (typep (cdr (first xrefs)) 'sb-introspect:definition-source)
          #-sbcl nil)
     (with-output-to-string (stream)
       (dolist (xref xrefs)
         (format stream "~a  ~a~%" (car xref) (format-definition-source (cdr xref))))))
    (t (with-output-to-string (stream)
         (dolist (xref xrefs)
           (format stream "~s~%" xref))))))

(defun mcp-definition-lines (symbol)
  "Source locations SBCL has for SYMBOL."
  #+sbcl
  (with-output-to-string (stream)
    (let ((found nil))
      (dolist (kind '(:variable :constant :symbol-macro :macro :function
                      :generic-function :setf :method :compiler-macro
                      :class :condition :structure :type))
        (dolist (source (ignore-errors
                         (sb-introspect:find-definition-sources-by-name symbol kind)))
          (setf found t)
          (format stream "~a  ~a~%" kind (format-definition-source source))))
      (unless found
        (write-string "none" stream))))
  #-sbcl
  "Source locations are available on SBCL.")

(defun mcp-arglist (symbol)
  "Printed lambda list of SYMBOL, or NIL when it is not a function."
  (when (fboundp symbol)
    (ignore-errors
      (let ((function (symbol-function symbol)))
        (cond
          ((macro-function symbol)
           (format nil "~a" (trivial-arguments:arglist (macro-function symbol))))
          ((special-operator-p symbol) "special operator")
          (t (format nil "~a" (trivial-arguments:arglist function))))))))

(defun mcp-call-with-output (package function)
  "Call FUNCTION in PACKAGE and return values, output, and warnings."
  (let* ((output (make-string-output-stream))
         (notes '())
         (*package* package)
         (*standard-output* output)
         (*error-output* output)
         (*trace-output* output))
    (let ((result (handler-bind ((warning
                                   (lambda (condition)
                                     (push (princ-to-string condition) notes)
                                     (muffle-warning condition))))
                   (with-compilation-unit ()
                     (funcall function)))))
      (values result
              (get-output-stream-string output)
              (nreverse notes)))))

(defun mcp-format-result (package values output notes)
  "Text result of an evaluation or compilation."
  (mcp-clip
   (with-output-to-string (stream)
     (format stream "package: ~a~%" (package-name package))
     (when notes
       (format stream "notes:~%~{  ~a~%~}" notes))
     (when (plusp (length output))
       (format stream "output:~%~a~%" output))
     (format stream "values:~%")
     (if values
         (dolist (value values)
           (prin1 value stream)
           (terpri stream))
         (write-line "; No values" stream)))))

(defun mcp-tool-error (condition)
  "Tool text and the error flag for CONDITION."
  (values
   (mcp-clip
    (format nil "Error: ~a~%~%~a"
            condition
            (with-output-to-string (stream)
              (uiop:print-backtrace :stream stream :condition condition))))
   t))

(defun mcp-run-tool (function arguments)
  "Call FUNCTION on ARGUMENTS. Return the text and whether it failed."
  (handler-case
      (bt:with-lock-held (*mcp-lock*)
        (values (funcall function arguments) nil))
    (error (condition)
      (mcp-tool-error condition))))

(defun mcp-require-string (arguments key)
  "String argument KEY, or an error when it is missing."
  (let ((value (jget arguments key)))
    (unless (and (stringp value) (plusp (length value)))
      (error "Missing ~a." key))
    value))

(defun mcp-tool-eval (arguments)
  "Evaluate FORMS."
  (let* ((package (mcp-lisp-package arguments))
         (forms (mcp-read-forms (mcp-require-string arguments "form") package)))
    (multiple-value-bind (values output notes)
        (mcp-call-with-output
         package
         (lambda ()
           (let ((last nil))
             (dolist (form forms last)
               (setf last (multiple-value-list (eval form)))))))
      (mcp-format-result package values output notes))))

(defun mcp-tool-compile-form (arguments)
  "Compile and evaluate FORMS, keeping the definitions."
  (mcp-tool-eval arguments))

(defun mcp-pathname (arguments key)
  "Pathname argument KEY."
  (uiop:parse-native-namestring (mcp-require-string arguments key)))

(defun mcp-tool-compile-file (arguments)
  "Compile a file and report notes without loading it."
  (let* ((path (mcp-pathname arguments "path"))
         (notes '())
         (output-text (make-string-output-stream)))
    (multiple-value-bind (output warnings-p failure-p)
        (let ((*error-output* output-text)
              (*standard-output* output-text))
          (handler-bind ((warning
                           (lambda (condition)
                             (push (princ-to-string condition) notes)
                             (muffle-warning condition))))
            (compile-file path)))
      (format nil "output: ~a~%warnings: ~a~%failure: ~a~%~@[notes:~%~{  ~a~%~}~]~@[compiler output:~%~a~]"
              (if output (uiop:native-namestring output) "none")
              warnings-p failure-p
              (nreverse notes)
              (let ((text (get-output-stream-string output-text)))
                (when (plusp (length text)) text))))))

(defun mcp-tool-load-file (arguments)
  "Load a file. On SBCL, LOAD compiles Lisp source as it reads it."
  (let* ((path (mcp-pathname arguments "path"))
         (package (mcp-lisp-package arguments))
         (*package* package))
    (load path)
    (format nil "Loaded ~a in package ~a."
            (uiop:native-namestring path)
            (package-name package))))

(defun mcp-tool-compile-and-load (arguments)
  "Compile a file, then load the fasl. This is SLIME's compile-and-load."
  (let ((compiled (mcp-tool-compile-file arguments))
        (loaded (mcp-tool-load-file arguments)))
    (format nil "~a~%~a" compiled loaded)))

(defun mcp-tool-macroexpand (arguments)
  "Macroexpand FORM once, or fully when FULL is true."
  (let* ((package (mcp-lisp-package arguments))
         (forms (mcp-read-forms (mcp-require-string arguments "form") package))
         (*package* package)
         (form (first forms))
         (full (jget arguments "full")))
    (multiple-value-bind (expansion expanded-p)
        (if full
            (macroexpand form)
            (macroexpand-1 form))
      (with-output-to-string (stream)
        (format stream "expanded: ~a~%" expanded-p)
        (pprint expansion stream)))))

(defun mcp-tool-describe-symbol (arguments)
  "Document SYMBOL the way the SLIME inspector and describe do."
  (let* ((package (mcp-lisp-package arguments))
         (symbol (mcp-find-symbol (mcp-require-string arguments "symbol") package)))
    (with-output-to-string (stream)
      (format stream "~a~%" symbol)
      (format stream "package: ~a~%" (package-name (symbol-package symbol)))
      (let ((arglist (mcp-arglist symbol)))
        (when arglist
          (format stream "arglist: ~a~%" arglist)))
      (when (fboundp symbol)
        (format stream "function documentation:~%~a~%"
                (or (documentation symbol 'function) "none")))
      (when (boundp symbol)
        (format stream "value documentation:~%~a~%"
                (or (documentation symbol 'variable) "none"))
        (format stream "value: ")
        (prin1 (symbol-value symbol) stream)
        (terpri stream))
      (when (find-class symbol nil)
        (format stream "class documentation:~%~a~%"
                (or (documentation symbol 'type) "none")))
      (format stream "definitions:~%~a~%" (mcp-definition-lines symbol)))))

(defun mcp-tool-arglist (arguments)
  "Lambda list of SYMBOL."
  (let ((symbol (mcp-find-symbol (mcp-require-string arguments "symbol")
                                 (mcp-lisp-package arguments))))
    (or (mcp-arglist symbol)
        (error "~a is not a function." symbol))))

(defun mcp-tool-find-definition (arguments)
  "Source locations of SYMBOL."
  (mcp-definition-lines
   (mcp-find-symbol (mcp-require-string arguments "symbol")
                    (mcp-lisp-package arguments))))

(defun mcp-tool-apropos (arguments)
  "Symbols whose names contain STRING."
  (let* ((string (mcp-require-string arguments "string"))
         (package-name (jget arguments "package"))
         (package (when (and (stringp package-name) (plusp (length package-name)))
                    (or (find-package package-name)
                        (error "No package named ~a." package-name))))
         (matches (apropos-list string package))
         (shown (subseq matches 0 (min 200 (length matches)))))
    (with-output-to-string (stream)
      (format stream "~d matches~@[ (showing 200)~]~%"
              (length matches)
              (> (length matches) 200))
      (dolist (symbol shown)
        (format stream "~a~@[ ~a~]~%"
                symbol
                (mcp-arglist symbol))))))

(defun mcp-tool-completions (arguments)
  "Symbols in PACKAGE whose names start with PREFIX."
  (let* ((prefix (string-upcase (mcp-require-string arguments "prefix")))
         (package (mcp-lisp-package arguments))
         (matches '()))
    (do-symbols (symbol package)
      (when (and (eq (symbol-package symbol) package)
                 (str:starts-with-p prefix (symbol-name symbol)))
        (push symbol matches)))
    (setf matches (subseq (sort matches #'string< :key #'symbol-name)
                          0 (min 200 (length matches))))
    (with-output-to-string (stream)
      (dolist (symbol matches)
        (format stream "~a~@[ ~a~]~%" symbol (mcp-arglist symbol))))))

(defun mcp-xref-tool (function)
  "Tool that prints the cross-references FUNCTION returns for a symbol."
  (lambda (arguments)
    #+sbcl
    (format-xrefs
     (funcall function
              (mcp-find-symbol (mcp-require-string arguments "symbol")
                               (mcp-lisp-package arguments))))
    #-sbcl
    (declare (ignore function arguments))
    #-sbcl
    "Cross-references are available on SBCL."))

(defun mcp-tool-callees (arguments)
  "Functions called by SYMBOL."
  #+sbcl
  (let ((symbol (mcp-find-symbol (mcp-require-string arguments "symbol")
                                 (mcp-lisp-package arguments))))
    (unless (fboundp symbol)
      (error "~a is not a function." symbol))
    (format-xrefs (sb-introspect:find-function-callees (symbol-function symbol))))
  #-sbcl
  (declare (ignore arguments))
  #-sbcl
  "Callees are available on SBCL.")

(defun mcp-tool-class-info (arguments)
  "Superclasses, subclasses, and slots of CLASS."
  (let* ((symbol (mcp-find-symbol (mcp-require-string arguments "symbol")
                                  (mcp-lisp-package arguments)))
         (class (find-class symbol)))
    (closer-mop:finalize-inheritance class)
    (with-output-to-string (stream)
      (format stream "class: ~a~%" symbol)
      (format stream "superclasses: ~{~a~^, ~}~%"
              (mapcar #'class-name (closer-mop:class-direct-superclasses class)))
      (format stream "subclasses: ~{~a~^, ~}~%"
              (mapcar #'class-name (closer-mop:class-direct-subclasses class)))
      (dolist (slot (closer-mop:class-slots class))
        (format stream "~a~@[  ~a~]~@[  initargs ~a~]~%"
                (closer-mop:slot-definition-name slot)
                (closer-mop:slot-definition-type slot)
                (closer-mop:slot-definition-initargs slot))
        (when-let ((doc (documentation slot t)))
          (format stream "  ~a~%" doc))))))

(defun mcp-tool-methods (arguments)
  "Methods of the generic function SYMBOL."
  (let* ((symbol (mcp-find-symbol (mcp-require-string arguments "symbol")
                                  (mcp-lisp-package arguments)))
         (function (and (fboundp symbol) (symbol-function symbol))))
    (unless (typep function 'generic-function)
      (error "~a is not a generic function." symbol))
    (with-output-to-string (stream)
      (format stream "arglist: ~a~%" (mcp-arglist symbol))
      (dolist (method (closer-mop:generic-function-methods function))
        (format stream "~a ~a~%"
                (or (method-qualifiers method) "primary")
                (mapcar (lambda (specializer)
                          (if (typep specializer 'class)
                              (class-name specializer)
                              specializer))
                        (closer-mop:method-specializers method)))))))

(defun mcp-tool-disassemble (arguments)
  "Disassembly of SYMBOL."
  (let ((symbol (mcp-find-symbol (mcp-require-string arguments "symbol")
                                 (mcp-lisp-package arguments))))
    (unless (fboundp symbol)
      (error "~a is not a function." symbol))
    (mcp-clip
     (with-output-to-string (stream)
       (disassemble (symbol-function symbol) :stream stream)))))

(defun mcp-tool-trace (arguments)
  "Trace SYMBOL."
  (let ((symbol (mcp-find-symbol (mcp-require-string arguments "symbol")
                                 (mcp-lisp-package arguments))))
    (eval `(trace ,symbol))
    (format nil "Tracing ~a." symbol)))

(defun mcp-tool-untrace (arguments)
  "Untrace SYMBOL, or every traced function when SYMBOL is omitted."
  (let ((name (jget arguments "symbol")))
    (if (and (stringp name) (plusp (length name)))
        (let ((symbol (mcp-find-symbol name (mcp-lisp-package arguments))))
          (eval `(untrace ,symbol))
          (format nil "Untraced ~a." symbol))
        (progn
          (untrace)
          "Untraced every function."))))

(defun mcp-tool-traced (arguments)
  "Names of traced functions."
  (declare (ignore arguments))
  (format nil "~{~a~%~}" (trace)))

(defun mcp-tool-packages (arguments)
  "Package names."
  (declare (ignore arguments))
  (format nil "~{~a~%~}"
          (sort (mapcar #'package-name (list-all-packages)) #'string<)))

(defun mcp-tool-exports (arguments)
  "External symbols of PACKAGE."
  (let ((package (mcp-lisp-package arguments))
        (names '()))
    (do-external-symbols (symbol package)
      (when (eq (symbol-package symbol) package)
        (push (symbol-name symbol) names)))
    (format nil "~{~a~%~}" (sort names #'string<))))

(defun mcp-tool-set-package (arguments)
  "Make PACKAGE the default for later tool calls."
  (let ((package (mcp-lisp-package arguments)))
    (setf *mcp-package* package)
    (format nil "Package is ~a." (package-name package))))

(defun mcp-tool-undefine (arguments)
  "Remove the function or macro definition of SYMBOL."
  (let ((symbol (mcp-find-symbol (mcp-require-string arguments "symbol")
                                 (mcp-lisp-package arguments))))
    (fmakunbound symbol)
    (format nil "Unbound function ~a." symbol)))

(defun mcp-tool-threads (arguments)
  "Lisp threads."
  (declare (ignore arguments))
  (with-output-to-string (stream)
    (dolist (thread (bt:all-threads))
      (format stream "~a~%" (bt:thread-name thread)))))

(defun mcp-tool-log (arguments)
  "Last LINES of the Nyxt log."
  (let ((path (ignore-errors (files:expand *log-file*)))
        (count (mcp-integer arguments "lines" 80)))
    (unless (and path (uiop:file-exists-p path))
      (error "No Nyxt log yet."))
    (let ((lines (uiop:read-file-lines path)))
      (format nil "~{~a~%~}" (last lines count)))))

(defun mcp-tool-messages (arguments)
  "Recent Nyxt message-buffer lines, newest first."
  (let ((count (mcp-integer arguments "lines" 40)))
    (unless *browser*
      (error "Nyxt has no browser yet."))
    (format nil "~{~a~%~}" (subseq (messages-content *browser*)
                                   0
                                   (min count (length (messages-content *browser*)))))))

(defun mcp-properties (specs)
  "JSON object schema. SPECS are (name description required-p)."
  (let ((properties (make-hash-table :test 'equal))
        (required '()))
    (dolist (spec specs)
      (destructuring-bind (name description &optional required-p) spec
        (setf (gethash name properties)
              (jobj "type" "string" "description" description))
        (when required-p
          (push name required))))
    (jobj "type" "object"
          "properties" properties
          "required" (coerce (nreverse required) 'vector))))

(defparameter *mcp-tools*
  (list
   (list "eval"
         "Evaluate Lisp forms. Definitions stay in the image. This is the SLIME listener."
         (mcp-properties '(("form" "One or more top-level forms." t)
                           ("package" "Package name. Defaults to the server package.")))
         #'mcp-tool-eval)
   (list "compile-form"
         "Compile and evaluate forms, including their compiler notes."
         (mcp-properties '(("form" "Top-level forms to compile." t)
                           ("package" "Package name.")))
         #'mcp-tool-compile-form)
   (list "compile-file"
         "Compile a Lisp file and return the fasl path and compiler notes."
         (mcp-properties '(("path" "Native path of the source file." t)))
         #'mcp-tool-compile-file)
   (list "load-file"
         "Load a Lisp file into the image."
         (mcp-properties '(("path" "Native path of the file." t)
                           ("package" "Package to bind while loading.")))
         #'mcp-tool-load-file)
   (list "compile-and-load"
         "Compile a file and load it. This is SLIME compile-and-load."
         (mcp-properties '(("path" "Native path of the source file." t)
                           ("package" "Package to bind while loading.")))
         #'mcp-tool-compile-and-load)
   (list "macroexpand"
         "Macroexpand a form. Set full to any non-empty string for MACROEXPAND."
         (mcp-properties '(("form" "Form to expand." t)
                           ("full" "Non-empty to expand all the way.")
                           ("package" "Package name.")))
         #'mcp-tool-macroexpand)
   (list "describe-symbol"
         "Documentation, argument list, value, and source location of a symbol."
         (mcp-properties '(("symbol" "Symbol name, possibly package-qualified." t)
                           ("package" "Package used for an unqualified name.")))
         #'mcp-tool-describe-symbol)
   (list "arglist"
         "Lambda list of a function, macro, or generic function."
         (mcp-properties '(("symbol" "Function name." t)
                           ("package" "Package used for an unqualified name.")))
         #'mcp-tool-arglist)
   (list "find-definition"
         "Source locations of a symbol."
         (mcp-properties '(("symbol" "Symbol name." t)
                           ("package" "Package used for an unqualified name.")))
         #'mcp-tool-find-definition)
   (list "apropos"
         "Symbols whose names contain a string."
         (mcp-properties '(("string" "Substring of the symbol name." t)
                           ("package" "Limit the search to this package.")))
         #'mcp-tool-apropos)
   (list "completions"
         "Symbols in a package whose names start with a prefix."
         (mcp-properties '(("prefix" "Start of the symbol name." t)
                           ("package" "Package to search.")))
         #'mcp-tool-completions)
   (list "who-calls"
         "Callers of a function."
         (mcp-properties '(("symbol" "Function name." t)
                           ("package" "Package used for an unqualified name.")))
         (mcp-xref-tool #+sbcl #'sb-introspect:who-calls #-sbcl nil))
   (list "who-references"
         "Forms that reference a symbol."
         (mcp-properties '(("symbol" "Symbol name." t)
                           ("package" "Package used for an unqualified name.")))
         (mcp-xref-tool #+sbcl #'sb-introspect:who-references #-sbcl nil))
   (list "who-binds"
         "Forms that bind a variable."
         (mcp-properties '(("symbol" "Variable name." t)
                           ("package" "Package used for an unqualified name.")))
         (mcp-xref-tool #+sbcl #'sb-introspect:who-binds #-sbcl nil))
   (list "who-sets"
         "Forms that set a variable."
         (mcp-properties '(("symbol" "Variable name." t)
                           ("package" "Package used for an unqualified name.")))
         (mcp-xref-tool #+sbcl #'sb-introspect:who-sets #-sbcl nil))
   (list "who-macroexpands"
         "Forms that macroexpand a macro."
         (mcp-properties '(("symbol" "Macro name." t)
                           ("package" "Package used for an unqualified name.")))
         (mcp-xref-tool #+sbcl #'sb-introspect:who-macroexpands #-sbcl nil))
   (list "who-specializes"
         "Methods that specialize a class."
         (mcp-properties '(("symbol" "Class name." t)
                           ("package" "Package used for an unqualified name.")))
         (mcp-xref-tool #+sbcl #'sb-introspect:who-specializes-directly #-sbcl nil))
   (list "callees"
         "Functions called by a function."
         (mcp-properties '(("symbol" "Function name." t)
                           ("package" "Package used for an unqualified name.")))
         #'mcp-tool-callees)
   (list "class-info"
         "Superclasses, subclasses, and slots of a class."
         (mcp-properties '(("symbol" "Class name." t)
                           ("package" "Package used for an unqualified name.")))
         #'mcp-tool-class-info)
   (list "methods"
         "Methods of a generic function."
         (mcp-properties '(("symbol" "Generic function name." t)
                           ("package" "Package used for an unqualified name.")))
         #'mcp-tool-methods)
   (list "disassemble"
         "Disassembly of a function."
         (mcp-properties '(("symbol" "Function name." t)
                           ("package" "Package used for an unqualified name.")))
         #'mcp-tool-disassemble)
   (list "trace"
         "Trace a function."
         (mcp-properties '(("symbol" "Function name." t)
                           ("package" "Package used for an unqualified name.")))
         #'mcp-tool-trace)
   (list "untrace"
         "Stop tracing a function, or every function when symbol is omitted."
         (mcp-properties '(("symbol" "Function name.")
                           ("package" "Package used for an unqualified name.")))
         #'mcp-tool-untrace)
   (list "traced"
         "List traced functions."
         (mcp-properties '())
         #'mcp-tool-traced)
   (list "packages"
         "List package names."
         (mcp-properties '())
         #'mcp-tool-packages)
   (list "exports"
         "External symbols of a package."
         (mcp-properties '(("package" "Package name." t)))
         #'mcp-tool-exports)
   (list "set-package"
         "Set the package used when a later call does not name one."
         (mcp-properties '(("package" "Package name." t)))
         #'mcp-tool-set-package)
   (list "undefine"
         "Remove a function or macro definition."
         (mcp-properties '(("symbol" "Function name." t)
                           ("package" "Package used for an unqualified name.")))
         #'mcp-tool-undefine)
   (list "threads"
         "List Lisp threads."
         (mcp-properties '())
         #'mcp-tool-threads)
   (list "log"
         "Last lines of the Nyxt log."
         (mcp-properties '(("lines" "How many lines to return.")))
         #'mcp-tool-log)
   (list "messages"
         "Recent Nyxt echo-area messages, newest first."
         (mcp-properties '(("lines" "How many messages to return.")))
         #'mcp-tool-messages))
  "MCP tools. Each entry is name, description, JSON schema, and function.")

(defun mcp-tool (name)
  "Tool entry named NAME, or NIL."
  (find name *mcp-tools* :key #'first :test #'string=))

(defun mcp-tool-descriptors ()
  "JSON array of tool descriptors."
  (coerce
   (mapcar (lambda (tool)
             (jobj "name" (first tool)
                   "description" (second tool)
                   "inputSchema" (third tool)))
           *mcp-tools*)
   'vector))

(defun mcp-call-tool (name arguments)
  "Result object for a tools/call of NAME."
  (let ((tool (mcp-tool name)))
    (unless tool
      (return-from mcp-call-tool
        (let ((item (jobj "type" "text" "text" (format nil "No tool named ~a." name)))
              (result (jobj "isError" :true)))
          (setf (gethash "content" result) (vector item))
          result)))
    (multiple-value-bind (text error-p)
        (mcp-run-tool (fourth tool) arguments)
      (let ((result (jobj "isError" (if error-p :true :false))))
        (setf (gethash "content" result)
              (vector (jobj "type" "text" "text" text)))
        result))))

(defun mcp-supported-protocol (requested)
  "Protocol version to answer with."
  (if (member requested '("2024-11-05" "2025-03-26" "2025-06-18") :test #'string=)
      requested
      "2024-11-05"))

(defun mcp-initialize-result (params)
  "Result of an initialize request."
  (jobj "protocolVersion" (mcp-supported-protocol (jget params "protocolVersion"))
        "capabilities" (jobj "tools" (jobj "listChanged" :false))
        "serverInfo" (jobj "name" "nyxt" "version" +version+)
        "instructions"
        "Lisp image inside Nyxt. Eval and compile run in nyxt-user unless package is set. The server listens on 127.0.0.1 only."))

(defun mcp-envelope (id id-p result error)
  "JSON-RPC response object. ID-P is whether the request had an id."
  (let ((table (jobj "jsonrpc" "2.0")))
    (setf (gethash "id" table)
          (cond ((or (not id-p) (null id)) :null)
                (t id)))
    (if error
        (setf (gethash "error" table) error)
        (setf (gethash "result" table) result))
    table))

(defun mcp-rpc-error (id id-p code message)
  "JSON-RPC error response."
  (mcp-envelope id id-p nil
                (jobj "code" code "message" message)))

(defun mcp-list-result (id id-p key)
  "Empty list result used by resource and prompt methods."
  (let ((result (jobj)))
    (setf (gethash key result) (vector))
    (mcp-envelope id id-p result nil)))

(defun mcp-dispatch (message)
  "Handle one decoded JSON-RPC message.
Return a response object, or NIL when MESSAGE is a notification."
  (let ((method (jget message "method")))
    (multiple-value-bind (id id-p) (jref message "id")
      (cond
        ((not (stringp method))
         (mcp-rpc-error id id-p -32600 "The request has no method."))
        ((string= method "notifications/initialized")
         nil)
        ((and (str:starts-with-p "notifications/" method) (not id-p))
         nil)
        ((string= method "initialize")
         (mcp-envelope id id-p (mcp-initialize-result (jget message "params")) nil))
        ((string= method "ping")
         (mcp-envelope id id-p (jobj) nil))
        ((string= method "tools/list")
         (mcp-envelope id id-p (jobj "tools" (mcp-tool-descriptors)) nil))
        ((string= method "tools/call")
         (let* ((params (jget message "params"))
                (name (jget params "name")))
           (unless (stringp name)
             (return-from mcp-dispatch
               (mcp-rpc-error id id-p -32602 "tools/call needs a name.")))
           (mcp-envelope id id-p
                         (mcp-call-tool name (jget params "arguments"))
                         nil)))
        ((string= method "resources/list")
         (mcp-list-result id id-p "resources"))
        ((string= method "resources/templates/list")
         (mcp-list-result id id-p "resourceTemplates"))
        ((string= method "prompts/list")
         (mcp-list-result id id-p "prompts"))
        ((not id-p)
         nil)
        (t
         (mcp-rpc-error id id-p -32601
                        (format nil "Unknown method ~a." method)))))))

(defun mcp-handle-json (text)
  "Answer one JSON-RPC message. Return response JSON, or NIL for a notification."
  (handler-case
      (let ((message (json-decode text)))
        (let ((response (mcp-dispatch message)))
          (when response
            (json-encode response))))
    (error (condition)
      (json-encode (mcp-rpc-error nil t -32700
                                  (format nil "Invalid JSON-RPC message: ~a" condition))))))

(-> mcp-read-some-line (stream) t)
(defun mcp-read-some-line (stream)
  "Read bytes through the next newline. Return them without the newline.
NIL at end of file. A carriage return before the newline is dropped."
  (let ((bytes (make-array 0 :element-type '(unsigned-byte 8)
                             :adjustable t :fill-pointer 0)))
    (loop for byte = (read-byte stream nil nil)
          do (cond
               ((null byte)
                (return (when (plusp (length bytes)) bytes)))
               ((= byte 10)
                (when (and (plusp (length bytes))
                           (= (aref bytes (1- (length bytes))) 13))
                  (vector-pop bytes))
                (return bytes))
               (t
                (when (>= (length bytes) *mcp-max-body*)
                  (error "MCP message is too large."))
                (vector-push-extend byte bytes))))))

(-> mcp-content-length-line-p ((vector (unsigned-byte 8))) boolean)
(defun mcp-content-length-line-p (bytes)
  "Whether BYTES is a Content-Length header line."
  (let ((prefix "content-length:"))
    (and (>= (length bytes) (length prefix))
         (loop for i from 0 below (length prefix)
               always (char-equal (code-char (aref bytes i))
                                  (char prefix i))))))

(-> mcp-header-length ((vector (unsigned-byte 8))) integer)
(defun mcp-header-length (line)
  "Integer after the colon in a Content-Length LINE."
  (let* ((text (flexi-streams:octets-to-string line :external-format :utf-8))
         (value (parse-integer text :start (1+ (position #\: text))
                                    :junk-allowed t)))
    (unless (and value (>= value 0) (<= value *mcp-max-body*))
      (error "MCP Content-Length is ~a." value))
    value))

(-> mcp-read-framed (stream (vector (unsigned-byte 8))) string)
(defun mcp-read-framed (stream first-line)
  "Read the body declared by FIRST-LINE and the rest of its headers."
  (let ((length (mcp-header-length first-line)))
    (loop for line = (mcp-read-some-line stream)
          do (cond
               ((null line)
                (error "MCP headers ended before the body."))
               ((zerop (length line))
                (return))
               ((mcp-content-length-line-p line)
                (setf length (mcp-header-length line)))))
    (let ((buffer (make-array length :element-type '(unsigned-byte 8))))
      (loop for start = 0 then (+ start got)
            while (< start length)
            for got = (read-sequence buffer stream :start start)
            do (when (zerop got)
                 (error 'end-of-file :stream stream)))
      (flexi-streams:octets-to-string buffer :external-format :utf-8))))

(-> mcp-read-message (stream) (or null string))
(defun mcp-read-message (stream)
  "Read one JSON-RPC message from binary STREAM.
A message is one JSON line, or Content-Length headers and a body.
NIL at end of file."
  (loop for line = (mcp-read-some-line stream)
        do (cond
             ((null line) (return nil))
             ((zerop (length line)))
             ((mcp-content-length-line-p line)
              (return (mcp-read-framed stream line)))
             (t (return (flexi-streams:octets-to-string
                         line :external-format :utf-8))))))

(-> mcp-write-message (stream string) t)
(defun mcp-write-message (stream text)
  "Write TEXT as one newline-delimited JSON-RPC message."
  (let ((octets (flexi-streams:string-to-octets
                 (remove #\Return (remove #\Newline text))
                 :external-format :utf-8)))
    (write-sequence octets stream)
    (write-byte 10 stream)
    (finish-output stream)))

(export-always 'serve-mcp-stdio)
(defun serve-mcp-stdio (&key (input *standard-input*) (output *standard-output*))
  "Answer MCP messages on binary streams INPUT and OUTPUT until INPUT ends.
A notification gets no reply."
  (handler-case
      (loop for body = (mcp-read-message input)
            while body
            for response = (mcp-handle-json body)
            when response
              do (mcp-write-message output response))
    (end-of-file ())
    (error (condition)
      (log:warn "MCP stdio stopped: ~a" condition)))
  nil)

(defun mcp-header-value (lines name)
  "Value of header NAME in the raw header LINES."
  (let ((prefix (format nil "~a:" name)))
    (loop for line in lines
          when (str:starts-with-p prefix line :ignore-case t)
            return (string-trim '(#\Space #\Tab) (subseq line (length prefix))))))

(defun mcp-headers-complete-p (bytes)
  "Whether BYTES ends a header block. Clients send either CRLF or LF."
  (let ((end (length bytes)))
    (and (>= end 2)
         (= (aref bytes (- end 1)) 10)
         (or (= (aref bytes (- end 2)) 10)
             (and (>= end 4)
                  (= (aref bytes (- end 2)) 13)
                  (= (aref bytes (- end 3)) 10)
                  (= (aref bytes (- end 4)) 13))))))

(defun mcp-read-headers (stream)
  "Read an HTTP header block from STREAM. Return the header lines."
  (let ((bytes (make-array 0 :element-type '(unsigned-byte 8)
                             :adjustable t :fill-pointer 0)))
    (loop for byte = (read-byte stream nil nil)
          do (unless byte
               (error 'end-of-file :stream stream))
             (when (> (length bytes) 65536)
               (error "MCP request headers are too large."))
             (vector-push-extend byte bytes)
             (when (mcp-headers-complete-p bytes)
               (return)))
    (let* ((text (flexi-streams:octets-to-string bytes :external-format :utf-8))
           (lines (uiop:split-string text :separator '(#\Return #\Newline))))
      (delete-if (lambda (line) (zerop (length line))) lines))))

(defun mcp-read-body (stream headers)
  "Read the body whose size is declared in HEADERS."
  (let ((declared (mcp-header-value headers "Content-Length")))
    (if (or (null declared) (zerop (length declared)))
        ""
        (let ((count (parse-integer declared)))
          (when (or (minusp count) (> count *mcp-max-body*))
            (error "MCP body is ~d bytes." count))
          (flexi-streams:octets-to-string
           (let ((buffer (make-array count :element-type '(unsigned-byte 8))))
             (loop for start = 0 then (+ start got)
                   while (< start count)
                   for got = (read-sequence buffer stream :start start)
                   do (when (zerop got)
                        (error 'end-of-file :stream stream)))
             buffer)
           :external-format :utf-8)))))

(defun mcp-write-bytes (stream status reason body)
  "Write an HTTP response. BODY is a string."
  (let ((octets (flexi-streams:string-to-octets body :external-format :utf-8)))
    (mcp-write-ascii stream
                     (format nil "HTTP/1.1 ~d ~a" status reason))
    (mcp-crlf stream)
    (mcp-write-ascii stream "Content-Type: application/json")
    (mcp-crlf stream)
    (mcp-write-ascii stream (format nil "Content-Length: ~d" (length octets)))
    (mcp-crlf stream)
    (mcp-write-ascii stream "Connection: close")
    (mcp-crlf stream)
    (when (and *mcp-server* (plusp (length (session-id *mcp-server*))))
      (mcp-write-ascii stream
                       (format nil "Mcp-Session-Id: ~a" (session-id *mcp-server*)))
      (mcp-crlf stream))
    (mcp-crlf stream)
    (write-sequence octets stream)
    (finish-output stream)))

(defun mcp-write-ascii (stream text)
  "Write TEXT as UTF-8 octets."
  (write-sequence (flexi-streams:string-to-octets text :external-format :utf-8)
                  stream))

(defun mcp-crlf (stream)
  "Write a CRLF."
  (write-byte 13 stream)
  (write-byte 10 stream))

(defun mcp-serve-client (server stream)
  "Answer one HTTP request on STREAM."
  (let* ((headers (mcp-read-headers stream))
         (request (first headers))
         (parts (uiop:split-string request :separator " "))
         (method (first parts))
         (path (second parts)))
    (cond
      ((not (member path '("/mcp" "/mcp/") :test #'string=))
       (mcp-write-bytes stream 404 "Not Found"
                        (json-encode (jobj "error" "The MCP endpoint is /mcp."))))
      ((string-equal method "GET")
       (mcp-write-bytes stream 200 "OK"
                        (json-encode (jobj "name" "nyxt"
                                           "url" (mcp-url (bound-port server))))))
      ((not (string-equal method "POST"))
       (mcp-write-bytes stream 405 "Method Not Allowed"
                        (json-encode (jobj "error" "POST a JSON-RPC message."))))
      (t
       (let* ((body (mcp-read-body stream headers))
              (response (mcp-handle-json body)))
         (if response
             (mcp-write-bytes stream 200 "OK" response)
             (mcp-write-bytes stream 202 "Accepted" "")))))))

(defun mcp-listen (server)
  "Accept clients until SERVER is closed."
  (unwind-protect
       (handler-case
           (loop until (shut-p server)
                 do (let ((client (iolib:accept-connection (acceptor server)
                                                           :wait t)))
                      (when client
                        (run-thread "mcp client"
                          (unwind-protect
                               (handler-case
                                   (mcp-serve-client server client)
                                 (end-of-file ())
                                 (error (condition)
                                   (log:debug "MCP client failed: ~a" condition)))
                            (ignore-errors (close client)))))))
         (error (condition)
           (unless (shut-p server)
             (log:warn "MCP server stopped: ~a" condition))))
    (ignore-errors (close (acceptor server)))))

(defun mcp-shutdown (server)
  "Close SERVER's socket and stop its accept thread."
  (setf (shut-p server) t)
  (ignore-errors (close (acceptor server)))
  (when (accept-thread server)
    (destroy-thread* (accept-thread server))))

(-> enable-mcp-server (&optional integer) string)
(defun enable-mcp-server (&optional (port 0))
  "Start an MCP server on 127.0.0.1 port PORT. Return its URL.
PORT 0 asks the operating system for a free port. A server that is already
listening on PORT, or on any port when PORT is 0, is left in place."
  (bt:with-lock-held (*mcp-lock*)
    (when (and *mcp-server* (not (shut-p *mcp-server*)))
      (let ((current (bound-port *mcp-server*)))
        (when (or (zerop port) (= port current))
          (return-from enable-mcp-server (mcp-url current)))))
    (when *mcp-server*
      (mcp-shutdown *mcp-server*)
      (setf *mcp-server* nil))
    (let* ((socket (iolib:make-socket :connect :passive
                                      :address-family :internet
                                      :type :stream
                                      :local-host "127.0.0.1"
                                      :local-port port
                                      :reuse-address t))
           (bound (iolib:local-port socket))
           (server (make-instance 'mcp-server
                                  :bound-port bound
                                  :acceptor socket
                                  :session-id (format nil "~32,'0x" (random (ash 1 128))))))
      (setf (accept-thread server)
            (run-thread "mcp server"
              (mcp-listen server)))
      (setf *mcp-server* server)
      (let ((url (mcp-url bound)))
        (mcp-write-endpoint url)
        (format t "MCP listening at ~a~&" url)
        (finish-output)
        (log:info "MCP listening at ~a" url)
        url))))

(-> disable-mcp-server () (values boolean &optional))
(defun disable-mcp-server ()
  "Stop the MCP server. Return T when one was running."
  (bt:with-lock-held (*mcp-lock*)
    (cond
      (*mcp-server*
       (mcp-shutdown *mcp-server*)
       (setf *mcp-server* nil)
       (uiop:delete-file-if-exists (mcp-endpoint-file))
       (log:info "MCP server stopped.")
       t)
      (t nil))))

(define-command-global start-mcp-server (&optional (port 0))
  "Start the MCP server on PORT and show its URL."
  (let ((url (enable-mcp-server port)))
    (echo "MCP server at ~a." url)
    url))

(define-command-global stop-mcp-server ()
  "Stop the MCP server."
  (if (disable-mcp-server)
      (echo "MCP server stopped.")
      (echo "MCP server is not running.")))
