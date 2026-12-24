;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt)

(defun description-constructor (lister &key (test #'eql))
  "LISTER is a function that returns a list of symbols or objects representing them
from the given packages. TEST is a function that checks for equality for the purpose of
deduplicating the result.
See `sym:package-functions' for an example of LISTER."
  (lambda (source)
    (delete-duplicates
     (append
      (funcall lister (packages source) (visibility source))
      (funcall lister (internal-visibility-packages source) :internal)
      (funcall lister (external-visibility-packages source) :external)
      (funcall lister (inherited-visibility-packages source) :inherited))
     :test test)))

(define-class describe-nyxt-source (prompter:source)
  ((visibility
    :any
    :type (member :internal :external :inherited :any)
    :documentation "Include symbol of this visibility from `packages'.")
   (packages
    (nyxt-user-packages)
    :type (maybe (list-of package))
    :documentation "Include symbols of `visibility' from the given packages.")
   (internal-visibility-packages
    nil
    :type (maybe (list-of package))
    :documentation "Include internal symbols from the given packages.")
   (external-visibility-packages
    (nyxt-packages)
    :type (maybe (list-of package))
    :documentation "Include internal symbols from the given packages.")
   (inherited-visibility-packages
    nil
    :type (maybe (list-of package))
    :documentation "Include internal symbols from the given packages.")
   (prompter:name (alex:required-argument 'prompter:name))
   (prompter:constructor (alex:required-argument 'prompter:constructor))
   (prompter:filter-preprocessor #'prompter:filter-exact-matches))
  (:export-class-name-p nil)              ; Internal class.
  (:export-accessor-names-p t))

(define-class describe-non-nyxt-source (describe-nyxt-source)
  ((packages
    nil
    :type (maybe (list-of package))
    :documentation "Include symbols of `visibility' from the given packages.")
   (external-visibility-packages
    (non-nyxt-packages)
    :type (maybe (list-of package))
    :documentation "Include internal symbols from the given packages."))
  (:export-class-name-p nil)              ; Internal class.
  (:export-accessor-names-p t))

(define-class describe-internal-source (describe-nyxt-source)
  ((packages
    nil
    :type (maybe (list-of package))
    :documentation "Include symbols of `visibility' from the given packages.")
   (internal-visibility-packages
    (nyxt-packages)
    :type (maybe (list-of package))
    :documentation "Include internal symbols from the given packages.")
   (external-visibility-packages
    nil
    :type (maybe (list-of package))
    :documentation "Include internal symbols from the given packages."))
  (:export-class-name-p nil)              ; Internal class.
  (:export-accessor-names-p t))

(define-class function-source (describe-nyxt-source)
  ((prompter:name "Functions")
   (prompter:constructor (description-constructor #'sym:package-functions)))
  (:export-accessor-names-p t))

(define-class function-non-nyxt-source (function-source describe-non-nyxt-source)
  ((prompter:name "Non-Nyxt Functions")))

(define-class function-internal-source (function-source describe-internal-source)
  ((prompter:name "Internal Functions")))

(defun first-line (string)
  "Return first non-empty line in STRING."
  (find-if (complement #'uiop:emptyp) (sera:lines string)))

(-> package-display-name (string) (values string &optional))
(defun package-display-name (name)
  "Return NAME with its first character uppercase and the rest lowercase."
  (if (uiop:emptyp name)
      ""
      (str:concat (string-upcase (subseq name 0 1))
                  (string-downcase (subseq name 1)))))

(-> variable-display-name (symbol) (values string &optional))
(defun variable-display-name (symbol)
  "Return SYMBOL's name in lowercase, with a leading colon when it is a keyword."
  (let ((name (string-downcase (symbol-name symbol))))
    (if (keywordp symbol)
        (str:concat ":" name)
        name)))

(-> variable-kind (symbol) (values string &optional))
(defun variable-kind (symbol)
  "Return whether SYMBOL is a constant or a special variable."
  (if (constantp symbol)
      "constant"
      "special"))

(-> documentation-paragraphs ((maybe string)) (values (list-of string) &optional))
(defun documentation-paragraphs (string)
  "Return the non-empty paragraphs of STRING, each collapsed to one line."
  (if (null string)
      '()
      (let ((paragraphs '())
            (lines '()))
        (flet ((collect ()
                 (when lines
                   (push (str:join " " (nreverse lines)) paragraphs)
                   (setf lines '()))))
          (dolist (line (sera:lines string))
            (if (uiop:emptyp (str:trim line))
                (collect)
                (push (str:trim line) lines)))
          (collect))
        (nreverse paragraphs))))

(defmethod prompter:object-attributes ((symbol symbol) (source prompter:source))
  (declare (ignore source))
  `(("Name" ,(prini-to-string symbol) (:width 1))
    ("Documentation" ,(or (cond
                            ((fboundp symbol)
                             (first-line (documentation symbol 'function)))
                            ((and (find-class symbol nil)
                                  (mopu:subclassp (find-class symbol)
                                                  (find-class 'standard-object)))
                             (first-line (documentation symbol 'type)))
                            ((find-package symbol)
                             (first-line (documentation (find-package symbol) t)))
                            (t
                             (first-line (documentation symbol 'variable))))
                          "")
                     (:width 4))
    ("Visibility" ,(prini-to-string (sym:symbol-visibility symbol)) (:width 1))))

;; Note that `package-source' is populated by symbols, not packages.
(defmethod prompter:object-attributes ((package package) (source prompter:source))
  (declare (ignore source))
  `(("Name" ,(package-name package) (:width 1))
    ("Documentation" ,(or (first-line (documentation package t)) "") (:width 4))
    ("Nicknames" ,(append (package-nicknames package)
                          ;; Old ASDF/UIOP don't know about package-local-nicknames.
                          (ignore-errors (uiop:symbol-call
                                          :uiop :package-local-nicknames package)))
                 (:width 1))))

(define-class class-source (describe-nyxt-source)
  ((prompter:name "Classes")
   (prompter:constructor (description-constructor #'sym:package-classes)))
  (:export-accessor-names-p t))

(define-class class-non-nyxt-source (class-source describe-non-nyxt-source)
  ((prompter:name "Non-Nyxt Classes")))

(define-class class-internal-source (class-source describe-internal-source)
  ((prompter:name "Internal Classes")))

(define-class slot-source (describe-nyxt-source)
  ((prompter:name "Slots")
   (prompter:constructor
    (description-constructor #'package-slots
                             :test (lambda (slot-a slot-b)
                                     (equal `(,(name slot-a) ,(class-sym slot-a))
                                            `(,(name slot-b) ,(class-sym slot-b)))))))
  (:export-accessor-names-p t))

(define-class slot-non-nyxt-source (slot-source describe-non-nyxt-source)
  ((prompter:name "Non-Nyxt Slots")))

(define-class slot-internal-source (slot-source describe-internal-source)
  ((prompter:name "Internal Slots")))

(defun non-keyword-package-variables (packages visibility)
  (remove-if #'keywordp (sym:package-variables packages visibility)))

(define-class variable-source (describe-nyxt-source)
  ((prompter:name "Variables")
   (prompter:constructor (description-constructor #'non-keyword-package-variables)))
  (:export-accessor-names-p t))

(define-class variable-non-nyxt-source (variable-source describe-non-nyxt-source)
  ((prompter:name "Non-Nyxt Variables")))

(define-class variable-internal-source (variable-source describe-internal-source)
  ((prompter:name "Internal Variables")))

(define-class package-source (prompter:source)
  ((prompter:name "Packages")
   (prompter:constructor (mapcar (compose #'intern #'package-name) (list-all-packages)))
   (prompter:filter-preprocessor #'prompter:filter-exact-matches)))

(define-internal-page-command-global describe-any (&key input)
    (buffer (format nil "*Describe-~a*" input) 'nyxt/mode/help:help-mode)
  "Inspect anything and show it in a help buffer.
When input exists, list all the symbols that may match it.
Otherwise prompt for matches."
  (when (symbolp input)
      (labels ((doc-line (object doc-type)
                 "Return the first documentation line of OBJECT, or an empty string."
                 (alex:if-let ((doc (documentation object doc-type)))
                   (or (first-line doc) "")
                   ""))
               (sense-row (kind url detail &optional title)
                 "Present one meaning of the name as a row."
                 (let ((caption (or title detail)))
                   (spinneret:with-html
                     (:li
                      (:a :href url
                          :title (unless (uiop:emptyp caption) caption)
                          (:span kind)
                          (:span detail)))))
                 nil))
        (spinneret:with-html-string
          (:nstyle
            '(h1
              :margin "0"
              :overflow "hidden"
              :text-overflow "ellipsis"
              :white-space "nowrap")
            '(.summary
              :max-width "80ch"
              :margin "17px 0"
              :font-size "17px"
              :line-height "24px"))
          (:h1 (variable-display-name input))
          (:p :class "summary" "This name refers to more than one thing.")
          (:ul :class "list"
               (when (boundp input)
                 (sense-row "Variable"
                            (nyxt-url 'describe-variable :variable input)
                            (doc-line input 'variable)))
               (cond
                 ((sym:mode-symbol-p input)
                  (sense-row "Mode"
                             (nyxt-url 'describe-class :class input)
                             (doc-line input 'type)))
                 ((sym:class-symbol-p input)
                  (sense-row "Class"
                             (nyxt-url 'describe-class :class input)
                             (doc-line input 'type)))
                 (t nil))
               (cond
                 ((sym:command-symbol-p input)
                  (sense-row "Command"
                             (nyxt-url 'describe-function :fn input)
                             (doc-line input 'function)))
                 ((sym:macro-symbol-p input)
                  (sense-row "Macro"
                             (nyxt-url 'describe-function :fn input)
                             (doc-line input 'function)))
                 ((sym:function-symbol-p input)
                  (sense-row "Function"
                             (nyxt-url 'describe-function :fn input)
                             (doc-line input 'function)))
                 (t nil))
               (alex:when-let ((package (find-package input)))
                 (sense-row "Package"
                            (nyxt-url 'describe-package :package (package-name package))
                            (doc-line package t)))
               (dolist (class (sym:package-classes
                               (union (nyxt-packages) (list (symbol-package input)))
                               :external))
                 (when (find input (class-slots class))
                   (sense-row "Slot"
                              (nyxt-url 'describe-slot :class class :name input)
                              (variable-display-name class)))))))))

(defmethod describe-any :around (&key (input nil input-supplied-p)
                                   %buffer%)
  (declare (ignorable input %buffer%))
  (cond
    ((and input-supplied-p (symbolp input))
     (call-next-method))
    (t
     (let ((sources
             (list (make-instance
                    'command-source
                    :actions-on-return (lambda-command describe-command* (commands)
                                         (describe-command :command (name (first commands)))))
                   (make-instance
                    'mode-source
                    :actions-on-return (lambda-command describe-command* (modes)
                                         (describe-mode :mode (first modes))))
                   (make-instance
                    'variable-source
                    :actions-on-return (lambda-command describe-variable* (variables)
                                         (describe-variable :variable (first variables))))
                   (make-instance
                    'function-source
                    :actions-on-return (lambda-command describe-function* (functions)
                                         (describe-function :fn (first functions))))
                   (make-instance
                    'class-source
                    :actions-on-return (lambda-command describe-class* (classes)
                                         (describe-class :class (first classes))))
                   (make-instance
                    'slot-source
                    :actions-on-return (lambda-command describe-slot** (slots)
                                         (describe-slot :class (class-sym (first slots))
                                                        :name (name (first slots)))))
                   (make-instance
                    'variable-non-nyxt-source
                    :actions-on-return (lambda-command describe-variable* (variables)
                                         (describe-variable :variable (first variables))))
                   (make-instance
                    'function-non-nyxt-source
                    :actions-on-return (lambda-command describe-function* (functions)
                                         (describe-function :fn (first functions))))
                   (make-instance
                    'class-non-nyxt-source
                    :actions-on-return (lambda-command describe-class* (classes)
                                         (describe-class :class (first classes))))
                   (make-instance
                    'slot-non-nyxt-source
                    :actions-on-return (lambda-command describe-slot** (slots)
                                         (describe-slot :class (class-sym (first slots))
                                                        :name (name (first slots)))))
                   (make-instance
                    'variable-internal-source
                    :actions-on-return (lambda-command describe-variable* (variables)
                                         (describe-variable :variable (first variables))))
                   (make-instance
                    'function-internal-source
                    :actions-on-return (lambda-command describe-function* (functions)
                                         (describe-function :fn (first functions))))
                   (make-instance
                    'class-internal-source
                    :actions-on-return (lambda-command describe-class* (classes)
                                         (describe-class :class (first classes))))
                   (make-instance
                    'slot-internal-source
                    :actions-on-return (lambda-command describe-slot** (slots)
                                         (describe-slot :class (class-sym (first slots))
                                                        :name (name (first slots))))))))
       (prompt
        :prompt "Describe"
        :input input
        :sources sources)))))

(-> value-title (t) (values string &optional))
(defun value-title (value)
  "Return a single-line print of VALUE."
  (let ((*print-lines* 1)
        (*print-length* *inspector-print-length*))
    (str:trim (str:replace-all (string #\Newline) " "
                               (prini-to-string value :pretty nil :circle t)))))

(-> describe-value-css (string string string string) (values string &optional))
(defun describe-value-css (primary on-background action background-)
  "Return the stylesheet for a value's type line and structure.
PRIMARY, ON-BACKGROUND, ACTION, and BACKGROUND- are the theme colors."
  (reduce #'uiop:strcat
          (mapcar #'lass:compile-and-write
                  (list
                   `(.facts
                     :display "flex"
                     :flex-wrap "wrap"
                     :gap "7px 17px"
                     :margin "17px 0 0"
                     :font-size "11px"
                     :line-height "17px"
                     :color ,primary)
                   `(".facts a"
                     :color ,primary
                     :text-decoration "none"
                     :opacity "1")
                   `(".facts a:hover"
                     :color ,action
                     :opacity "1")
                   `(".facts a:focus-visible"
                     :outline "2px solid"
                     :outline-color ,action
                     :outline-offset "2px")
                   `(h2
                     :margin "55px 0 7px"
                     :font-size "24px"
                     :font-weight "600"
                     :line-height "37px"
                     :color ,on-background)
                   '("h2:first-of-type"
                     :margin-top "37px")
                   '(.value
                     :margin "0"
                     :min-width "0"
                     :max-width "100%"
                     :font-size "17px"
                     :line-height "24px")
                   '(".value div"
                     :max-width "100%"
                     :min-width "0")
                   `(".value pre, .value code"
                     :margin "0"
                     :padding "0"
                     :border-radius "0"
                     :background-color "transparent"
                     :color ,on-background
                     :font-size "17px"
                     :line-height "24px")
                   '(".value ul"
                     :list-style "none"
                     :margin "0"
                     :padding "0")
                   '(".value li"
                     :font-size "17px"
                     :line-height "24px")
                   '(".value dl"
                     :display "block"
                     :margin "0")
                   `(".value dt"
                     :margin "17px 0 0"
                     :padding "0"
                     :border-radius "0"
                     :background-color "transparent"
                     :font-size "17px"
                     :font-weight "400"
                     :line-height "24px"
                     :color ,on-background)
                   '(".value dt:first-of-type"
                     :margin-top "0")
                   `(".value dd"
                     :margin "0"
                     :max-width "100%"
                     :min-width "0"
                     :overflow-x "auto"
                     :font-size "11px"
                     :line-height "17px"
                     :color ,primary)
                   `(".value dd li, .value dd code, .value dd a, .value dd pre"
                     :font-size "11px"
                     :line-height "17px"
                     :color ,primary)
                   `(".value a, .value a.link"
                     :color ,on-background
                     :text-decoration "none"
                     :opacity "1")
                   '(".value a:hover"
                     :opacity "1")
                   `(".value a:focus-visible"
                     :outline "2px solid"
                     :outline-color ,action
                     :outline-offset "2px")
                   `(".value dd a, .value dd a.link"
                     :color ,primary)
                   '(".value table"
                     :width "auto"
                     :margin "0"
                     :border "none"
                     :border-collapse "separate"
                     :border-spacing "0")
                   '(".value caption"
                     :display "none")
                   `(".value th, .value td"
                     :border "none"
                     :border-radius "0"
                     :background-color "transparent"
                     :color ,on-background
                     :font-size "17px"
                     :font-weight "400"
                     :line-height "24px"
                     :text-align "left"
                     :vertical-align "middle"
                     :padding "0 17px 0 0"
                     :height "44px"
                     :white-space "nowrap"
                     :box-shadow ,(format nil "inset 0 -1px 0 ~a" background-))
                   `(".value th"
                     :height "auto"
                     :padding "0 17px 7px 0"
                     :font-size "11px"
                     :font-weight "600"
                     :line-height "17px"
                     :color ,primary
                     :box-shadow "none")
                   '(".value th:last-child, .value td:last-child"
                     :padding-right "0")
                   '(".value tr:last-child td, .value tr:last-child th"
                     :box-shadow "none")
                   `(".value tbody tr:hover td"
                     :background-color ,background-
                     :box-shadow "none")
                   '(".value tbody tr:has(+ tr:hover) td"
                     :box-shadow "none")
                   '(".value tbody tr:hover td:first-child"
                     :border-top-left-radius "7px"
                     :border-bottom-left-radius "7px")
                   '(".value tbody tr:hover td:last-child"
                     :border-top-right-radius "7px"
                     :border-bottom-right-radius "7px")))))

(define-internal-page describe-value
    (&key id)
    (:title "*Help-value*" :page-mode 'nyxt/mode/help:help-mode)
  "Inspect value under ID and show it in a help buffer."
  (let ((value (and id (inspected-value id))))
    (spinneret:with-html-string
      (:nstyle
        '(h1
          :margin "0"
          :overflow "hidden"
          :text-overflow "ellipsis"
          :white-space "nowrap")
        '(.summary
          :max-width "80ch"
          :margin "17px 0 0"
          :font-size "17px"
          :line-height "24px")
        (describe-value-css theme:primary-color
                            theme:on-background-color
                            theme:action-color
                            theme:background-color-))
      (if value
          (progn
            (:h1 (value-title value))
            (:p :class "facts"
                (:span
                 (let ((type (type-of value)))
                   (if (and (symbolp type) (find-class type nil))
                       (:a :href (nyxt-url 'describe-class :class type)
                           (prini-to-string type))
                       (prini-to-string type)))))
            (:h2 "Value")
            (:div :class "value"
                  (:raw (value->html value))))
          (progn
            (:h1 "Value")
            (:p :class "summary" "This value is no longer available."))))))

(define-internal-page-command-global describe-package
    (&key (package
           (prompt1 :prompt "Describe package"
                    :sources 'package-source)))
    (buffer (str:concat "*Help-" (package-name (find-package package)) "*") 'nyxt/mode/help:help-mode)
  "Inspect a package and show it in a help buffer."
  (let* ((package (find-package package))
         (total-symbols (sym:package-symbols (list package)))
         (external-symbols (sym:package-symbols (list package) :visibility :external))
         (nicknames (package-nicknames package)))
    (labels ((package-list (packages)
               (spinneret:with-html
                 (:ul :class "list"
                      (dolist (other (safe-sort packages :key #'package-name))
                        (let* ((doc (documentation other t))
                               (detail (or (and doc (first-line doc)) "")))
                          (:li
                           (:a :href (nyxt-url 'describe-package
                                               :package (package-name other))
                               :title (unless (uiop:emptyp detail) detail)
                               (:span (string-downcase (package-name other)))
                               (:span detail)))))))))
      (spinneret:with-html-string
        (:nstyle
          '(h1
            :margin "0")
          `(.nicknames
            :margin "7px 0 0"
            :font-size "11px"
            :line-height "17px"
            :color ,theme:primary-color)
          '(.summary
            :max-width "80ch"
            :margin "17px 0 0"
            :font-size "17px"
            :line-height "24px")
          `(.counts
            :display "flex"
            :gap "17px"
            :margin "17px 0 0"
            :font-size "11px"
            :line-height "17px"
            :color ,theme:primary-color)
          `(h2
            :margin "55px 0 7px"
            :font-size "24px"
            :font-weight "600"
            :line-height "37px"
            :color ,theme:on-background-color)
          '("h2:first-of-type"
            :margin-top "37px"))
        (:h1 (package-display-name (package-name package)))
        (when nicknames
          (:p :class "nicknames"
              (str:join ", " (mapcar #'package-display-name (safe-sort nicknames)))))
        (dolist (paragraph (documentation-paragraphs (documentation package t)))
          (:p :class "summary"
              (:raw (resolve-backtick-quote-links paragraph package))))
        (:p :class "counts"
            (:span (format nil "~d external" (length external-symbols)))
            (:span (format nil "~d internal"
                           (- (length total-symbols) (length external-symbols))))
            (:span (format nil "~d total" (length total-symbols))))
        (when (package-use-list package)
          (:h2 "Uses")
          (package-list (package-use-list package)))
        (when (package-used-by-list package)
          (:h2 "Used by")
          (package-list (package-used-by-list package)))))))

(define-internal-page-command-global describe-variable
    (&key
     (variable (prompt1 :prompt "Describe variable"
                        :sources '(variable-source
                                   variable-non-nyxt-source
                                   variable-internal-source))))
    (buffer (str:concat "*Help-" (symbol-name variable) "*") 'nyxt/mode/help:help-mode)
  "Inspect a variable and show it in a help buffer."
  (let* ((bound (boundp variable))
         (value (when bound (symbol-value variable)))
         (type (when bound (type-of value)))
         (package (symbol-package variable)))
    (spinneret:with-html-string
      (:nstyle
        '(h1
          :margin "0")
        `(.package
          :margin "7px 0 0"
          :font-size "11px"
          :line-height "17px"
          :color ,theme:primary-color)
        '(.summary
          :max-width "80ch"
          :margin "17px 0 0"
          :font-size "17px"
          :line-height "24px")
        (describe-value-css theme:primary-color
                            theme:on-background-color
                            theme:action-color
                            theme:background-color-))
      (:h1 (variable-display-name variable))
      (when package
        (:p :class "package"
            (package-display-name (package-name package))))
      (dolist (paragraph (documentation-paragraphs
                          (documentation variable 'variable)))
        (:p :class "summary"
            (:raw (resolve-backtick-quote-links paragraph package))))
      (if bound
          (progn
            (:p :class "facts"
                (:span (variable-kind variable))
                (:span
                 (if (and (symbolp type) (find-class type nil))
                     (:a :href (nyxt-url 'describe-class :class type)
                         (prini-to-string type))
                     (prini-to-string type))))
            (:h2 "Value")
            (:div :class "value"
                  (:raw (value->html value))))
          (:p :class "facts"
              (:span "unbound"))))))

(-> function-kind (symbol) (values string &optional))
(defun function-kind (symbol)
  "Return the kind of function SYMBOL names."
  (cond
    ((not (fboundp symbol))
     "unbound")
    ((macro-function symbol)
     "macro")
    ((sym:command-symbol-p symbol)
     "command")
    ((typep (symbol-function symbol) 'generic-function)
     "generic function")
    (t
     "function")))

(-> function-lambda-list (t) (values list boolean &optional))
(defun function-lambda-list (symbol)
  "Return SYMBOL's lambda list.
The second value is NIL when the lambda list is unknown."
  (let ((lambda-list (trivial-arguments:arglist symbol)))
    (if (eq lambda-list :unknown)
        (values nil nil)
        (values lambda-list t))))

(-> lambda-list-string (list (maybe package)) (values string &optional))
(defun lambda-list-string (lambda-list package)
  "Return LAMBDA-LIST printed on one line in PACKAGE."
  (if lambda-list
      (prini-to-string lambda-list :pretty nil :package (or package *package*))
      "()"))

(-> function-type-parts (t) (values (maybe list) &optional))
(defun function-type-parts (symbol)
  "Return (ARGUMENT-TYPES RETURN-TYPE) for an ordinary function SYMBOL.
Generic functions, macros, and unknown types return NIL."
  #-sbcl
  (declare (ignore symbol))
  #+sbcl
  (when (and (fboundp symbol)
             (not (macro-function symbol))
             (not (typep (symbol-function symbol) 'generic-function)))
    (match (sb-introspect:function-type symbol)
      ((list 'function argument-types return-type)
       (list argument-types return-type)))))

(-> source-file-name (pathname) (values (maybe string) &optional))
(defun source-file-name (pathname)
  "Return PATHNAME's name and type, without a version component."
  (let ((name (pathname-name pathname))
        (type (pathname-type pathname)))
    (cond
      ((or (null name) (eq name :unspecific))
       nil)
      ((or (null type) (eq type :unspecific))
       (string-downcase name))
      (t
       (string-downcase (format nil "~a.~a" name type))))))

(-> function-source-name (t) (values (maybe string) &optional))
(defun function-source-name (symbol)
  "Return the file name where SYMBOL's function is defined."
  #-sbcl
  (declare (ignore symbol))
  #+sbcl
  (when (fboundp symbol)
    (let ((source (sb-introspect:find-definition-source
                   (or (macro-function symbol)
                       (symbol-function symbol)))))
      (when source
        (let ((pathname (sb-introspect:definition-source-pathname source)))
          (when pathname
            (source-file-name pathname)))))))

(-> specializer-label (t) (values string &optional))
(defun specializer-label (specializer)
  "Return a short name for method SPECIALIZER."
  (let ((*print-length* 4)
        (*print-lines* 1))
    (if (ignore-errors (typep specializer 'closer-mop:eql-specializer))
        (str:trim (prini-to-string
                   (closer-mop:eql-specializer-object specializer)
                   :pretty nil))
        (let ((name (ignore-errors (class-name specializer))))
          (if (and (symbolp name) name)
              (variable-display-name name)
              (str:trim (prini-to-string (or name specializer) :pretty nil)))))))

(-> write-specializer (t) (values null &optional))
(defun write-specializer (specializer)
  "Write SPECIALIZER as text, or a link when it names a class."
  (let ((name (ignore-errors (class-name specializer))))
    (spinneret:with-html
      (if (and (symbolp name)
               name
               (not (eq name t))
               (not (ignore-errors (typep specializer 'closer-mop:eql-specializer)))
               (find-class name nil))
          (:a :href (nyxt-url 'describe-class :class name)
              (specializer-label specializer))
          (:span (specializer-label specializer)))))
  nil)

(-> method-qualifier-list (t) (values list &optional))
(defun method-qualifier-list (method)
  "Return METHOD's qualifiers."
  #+sbcl
  (sb-mop:method-qualifiers method)
  #-sbcl
  (declare (ignore method))
  #-sbcl
  nil)

(-> method-sort-key (t) (values string &optional))
(defun method-sort-key (method)
  "Return a sort key for METHOD from its specializers, then its qualifiers."
  (format nil "~{~a~^ ~} ~{~a~^ ~}"
          (mapcar #'specializer-label (mopu:method-specializers method))
          (mapcar (lambda (qualifier)
                    (prini-to-string qualifier :pretty nil))
                  (method-qualifier-list method))))

(-> function-bindings (symbol buffer) (values list &optional))
(defun function-bindings (symbol buffer)
  "Return (SHORTCUT TITLE) pairs for SYMBOL in every keymap."
  (let ((print-style (keymaps:name (keyscheme buffer))))
    (safe-sort
     (mapcar (lambda (pair)
               (list (pretty-keyspec (first pair) print-style)
                     (keymap-section-title (or (keymaps:name (second pair)) "")
                                           print-style)))
             (nth-value 1
                        (keymaps:binding-keys
                         symbol
                         (if-let ((window (window buffer)))
                           (all-keymaps window)
                           (current-keymaps buffer)))))
     :key (lambda (row)
            (format nil "~a ~a" (second row) (first row)))
     :predicate #'string-lessp)))

(-> write-method (t symbol buffer) (values null &optional))
(defun write-method (method symbol buffer)
  "Write METHOD as its specializers, its documentation, and a remove control."
  (let ((package (or (symbol-package symbol) *package*))
        (qualifiers (method-qualifier-list method))
        (specializers (mopu:method-specializers method)))
    (spinneret:with-html
      (:div :class "method"
            (:div :class "method-head"
                  (let ((*print-pretty* nil))
                    (spinneret:with-html
                      (:p :class "signature"
                          (when qualifiers
                            (:span :class "qualifiers"
                                   (str:join " " (mapcar (lambda (qualifier)
                                                           (prini-to-string qualifier :pretty nil))
                                                         qualifiers))))
                          "("
                          (loop for (specializer . rest) on specializers
                                do (write-specializer specializer)
                                when rest
                                  do (spinneret:with-html " "))
                          ")")))
                  (:button :class "remove"
                           :type "button"
                           :title "Remove method"
                           :onclick (ps:ps (nyxt/ps:lisp-eval
                                            (:buffer buffer :title "describe-function")
                                            (remove-method
                                             (closer-mop:method-generic-function method)
                                             method)
                                            (reload-current-buffer buffer)))
                           "Remove"))
            (dolist (paragraph (documentation-paragraphs (documentation method t)))
              (:p :class "summary"
                  (:raw (resolve-backtick-quote-links paragraph package))))))
    nil))

(-> describe-function-css (string string string string string string string)
    (values string &optional))
(defun describe-function-css (primary on-background action background background- font mono)
  "Return the stylesheet for the function page.
PRIMARY, ON-BACKGROUND, ACTION, BACKGROUND, and BACKGROUND- are the theme colors.
FONT and MONO are the theme's text and monospace families."
  (reduce #'uiop:strcat
          (mapcar #'lass:compile-and-write
                  (list
                   '(h1
                     :margin "0")
                   `(.package
                     :margin "7px 0 0"
                     :font-size "11px"
                     :line-height "17px"
                     :color ,primary)
                   '(.summary
                     :max-width "80ch"
                     :margin "17px 0 0"
                     :font-size "17px"
                     :line-height "24px")
                   `(.facts
                     :display "flex"
                     :flex-wrap "wrap"
                     :gap "7px 17px"
                     :margin "17px 0 0"
                     :font-size "11px"
                     :line-height "17px"
                     :color ,primary)
                   `(h2
                     :margin "55px 0 7px"
                     :font-size "24px"
                     :font-weight "600"
                     :line-height "37px"
                     :color ,on-background)
                   '("h2:first-of-type"
                     :margin-top "37px")
                   `(.signature
                     :margin "0"
                     :font-family ,mono
                     :font-size "17px"
                     :font-weight "400"
                     :line-height "24px"
                     :color ,on-background
                     :white-space "normal"
                     :overflow-wrap "anywhere")
                   `(".signature a"
                     :color ,on-background
                     :font-family ,mono
                     :text-decoration "none"
                     :opacity "1")
                   `(".signature a:hover"
                     :color ,action
                     :opacity "1")
                   `(".signature a:focus-visible"
                     :outline "2px solid"
                     :outline-color ,action
                     :outline-offset "2px"
                     :opacity "1")
                   `(.qualifiers
                     :margin-right "7px"
                     :font-family ,font
                     :font-weight "600"
                     :color ,primary)
                   `(.types
                     :margin "7px 0 0"
                     :font-size "11px"
                     :line-height "17px"
                     :color ,primary)
                   '(".types div"
                     :display "flex"
                     :align-items "baseline"
                     :gap "17px")
                   '(".types .label"
                     :flex "none"
                     :font-weight "600")
                   `(".types div span:last-child"
                     :min-width "0"
                     :font-family ,mono
                     :overflow-wrap "anywhere")
                   '("table.bindings"
                     :width "100%"
                     :margin "0"
                     :border "none"
                     :border-collapse "separate"
                     :border-spacing "0")
                   `("table.bindings th, table.bindings td"
                     :border "none"
                     :border-radius "0"
                     :background-color "transparent"
                     :color ,on-background
                     :font-size "17px"
                     :font-weight "400"
                     :line-height "24px"
                     :text-align "left"
                     :vertical-align "middle"
                     :padding "0"
                     :overflow "hidden"
                     :text-overflow "ellipsis"
                     :white-space "nowrap")
                   `("table.bindings thead th"
                     :position "sticky"
                     :top "0"
                     :z-index "1"
                     :height "auto"
                     :padding "0 17px 7px 0"
                     :background-color ,background
                     :box-shadow "none"
                     :font-size "11px"
                     :font-weight "600"
                     :line-height "17px"
                     :color ,primary)
                   '("table.bindings th:last-child, table.bindings td:last-child"
                     :padding-right "0")
                   `("table.bindings tbody td"
                     :height "44px"
                     :padding-right "17px"
                     :box-shadow ,(format nil "inset 0 -1px 0 ~a" background-))
                   '("table.bindings tbody tr:last-child td"
                     :box-shadow "none")
                   '("table.bindings td.shortcut"
                     :width "1%"
                     :font-weight "600")
                   `("table.bindings td.keymap"
                     :color ,primary)
                   `("table.bindings tbody tr:hover td"
                     :background-color ,background-
                     :box-shadow "none")
                   '("table.bindings tbody tr:has(+ tr:hover) td"
                     :box-shadow "none")
                   '("table.bindings tbody tr:hover td:first-child"
                     :border-top-left-radius "7px"
                     :border-bottom-left-radius "7px")
                   '("table.bindings tbody tr:hover td:last-child"
                     :border-top-right-radius "7px"
                     :border-bottom-right-radius "7px")
                   '(.method
                     :margin-top "17px")
                   '(".method:first-of-type"
                     :margin-top "0")
                   '(.method-head
                     :display "flex"
                     :align-items "baseline"
                     :gap "17px")
                   '(".method-head .signature"
                     :flex "1 1 auto"
                     :min-width "0"
                     :margin "0")
                   `(".method button.remove"
                     :flex "none"
                     :margin-left "auto"
                     :padding "0"
                     :border "none"
                     :background-color "transparent"
                     :font-family ,font
                     :font-size "11px"
                     :font-weight "400"
                     :line-height "17px"
                     :color ,primary
                     :white-space "nowrap"
                     :cursor "pointer")
                   `(".method button.remove:hover"
                     :color ,action)
                   `(".method button.remove:focus-visible"
                     :outline "2px solid"
                     :outline-color ,action
                     :outline-offset "2px")
                   '(".method .summary"
                     :margin-top "7px")
                   '(".method .summary + .summary"
                     :margin-top "17px")))))

(define-internal-page-command-global describe-function
    (&key
     (fn (prompt1 :prompt "Describe function"
                  :sources '(function-source
                             function-non-nyxt-source
                             function-internal-source)))
     ;; This is to have a full-word alternative to :fn for those that prefer it.
     (function fn))
    (buffer (str:concat "*Help-" (symbol-name function) "*") 'nyxt/mode/help:help-mode)
  "Inspect a function and show it in a help buffer.
For generic functions, describe all the methods."
  (let* ((input function)
         (base-symbol (if (consp input) (second input) input))
         (package (symbol-package base-symbol))
         (bound (fboundp input))
         (kind (function-kind input))
         (source (function-source-name input))
         (type-parts (when bound (function-type-parts input))))
    (multiple-value-bind (lambda-list lambda-list-p)
        (if bound
            (function-lambda-list input)
            (values nil nil))
      (let ((bindings (when (and bound (sym:command-symbol-p input))
                        (function-bindings input buffer)))
            (methods (when (and bound
                                (not (sym:command-symbol-p input))
                                (typep (fdefinition input) 'generic-function))
                       (safe-sort (mopu:generic-function-methods
                                   (fdefinition input))
                                  :key #'method-sort-key
                                  :predicate #'string-lessp))))
        (spinneret:with-html-string
          (:nstyle
            (describe-function-css theme:primary-color
                                   theme:on-background-color
                                   theme:action-color
                                   theme:background-color
                                   theme:background-color-
                                   theme:font-family
                                   theme:monospace-font-family))
          (:h1 (if (consp input)
                   (format nil "(setf ~a)" (variable-display-name base-symbol))
                   (variable-display-name input)))
          (when package
            (:p :class "package"
                (package-display-name (package-name package))))
          (dolist (paragraph (documentation-paragraphs
                              (documentation input 'function)))
            (:p :class "summary"
                (:raw (resolve-backtick-quote-links paragraph package))))
          (:p :class "facts"
              (:span kind)
              (when source
                (:span source)))
          (when (or lambda-list-p type-parts)
            (:h2 "Arguments")
            (when lambda-list-p
              (:p :class "signature"
                  (lambda-list-string lambda-list package)))
            (when type-parts
              (destructuring-bind (argument-types return-type) type-parts
                (when (or argument-types (not (eq return-type '*)))
                  (:div :class "types"
                        (when argument-types
                          (:div
                           (:span :class "label" "Argument types")
                           (:span (lambda-list-string argument-types package))))
                        (unless (eq return-type '*)
                          (:div
                           (:span :class "label" "Return types")
                           (:span (if (listp return-type)
                                      (lambda-list-string return-type package)
                                      (prini-to-string return-type
                                                       :pretty nil
                                                       :package (or package *package*)))))))))))
          (when bindings
            (:h2 "Bindings")
            (:table :class "bindings"
                    (:thead
                     (:tr
                      (:th "Shortcut")
                      (:th "Keymap")))
                    (:tbody
                     (dolist (binding bindings)
                       (:tr
                        (:td :class "shortcut" (first binding))
                        (:td :class "keymap" (second binding)))))))
          (when methods
            (:h2 "Methods")
            (dolist (method methods)
              (write-method method base-symbol buffer))))))))

(define-command-global describe-command
    (&key (command (when-let ((choice (prompt1 :prompt "Describe command"
                                               :sources 'command-source)))
                     (name choice))))
  "Inspect a command and show it in a help buffer.
A command is a special kind of function that can be called with
`execute-command' and can be bound to a key."
  (when command
    (describe-function :fn command)))

(-> class-slot (t t)
    (values (maybe closer-mop:effective-slot-definition) &optional))
(defun class-slot (class name)
  "Return the effective slot definition NAME of CLASS.
Return NIL when CLASS and NAME do not name a slot."
  (when (and (symbolp class) (symbolp name))
    (let ((class-object (find-class class nil)))
      (when class-object
        (mopu:finalize-class-if-necessary class-object)
        (find name (closer-mop:class-slots class-object)
              :key #'closer-mop:slot-definition-name)))))

(define-internal-page-command-global describe-slot
    (&key class name)
    (buffer (str:concat "*Help-" (if name (symbol-name name) "slot") "*")
            'nyxt/mode/help:help-mode)
  "Inspect a slot and show it in a help buffer."
  (let* ((definition (class-slot class name))
         (package (when (symbolp name) (symbol-package name)))
         (home (or package *package*))
         (type (when definition (closer-mop:slot-definition-type definition)))
         (type-text (unless (member type '(t nil))
                      (prini-to-string type :pretty nil :package home))))
    (spinneret:with-html-string
      (:nstyle
        '(h1
          :margin "0")
        `(.package
          :margin "7px 0 0"
          :font-size "11px"
          :line-height "17px"
          :color ,theme:primary-color)
        '(.summary
          :max-width "80ch"
          :margin "17px 0 0"
          :font-size "17px"
          :line-height "24px")
        (describe-value-css theme:primary-color
                            theme:on-background-color
                            theme:action-color
                            theme:background-color-)
        `(.signature
          :margin "0"
          :font-family ,theme:monospace-font-family
          :font-size "17px"
          :font-weight "400"
          :line-height "24px"
          :color ,theme:on-background-color
          :white-space "pre-wrap"
          :overflow-wrap "anywhere"))
      (if definition
          (progn
            (:h1 (variable-display-name name))
            (when package
              (:p :class "package"
                  (package-display-name (package-name package))))
            (dolist (paragraph (documentation-paragraphs
                                (documentation definition t)))
              (:p :class "summary"
                  (:raw (resolve-backtick-quote-links paragraph home))))
            (:p :class "facts"
                (:span
                 (:a :href (nyxt-url 'describe-class :class class)
                     (variable-display-name class)))
                (when type-text
                  (:span
                   (if (and (symbolp type) (find-class type nil))
                       (:a :href (nyxt-url 'describe-class :class type)
                           type-text)
                       type-text))))
            (when (closer-mop:slot-definition-initfunction definition)
              (:h2 "Default")
              (:p :class "signature"
                  (let ((*print-right-margin* 80))
                    (prini-to-string
                     (closer-mop:slot-definition-initform definition)
                     :pretty t
                     :package home)))))
          (progn
            (:h1 (variable-display-name name))
            (:p :class "summary" "This slot is not available."))))))

(defmethod describe-slot :around (&key (class nil class-supplied-p)
                                       (name nil name-supplied-p)
                                       %buffer%)
  (declare (ignorable class name %buffer%))
  (if (or class-supplied-p name-supplied-p)
      (call-next-method)
      (let ((slot (prompt1
                   :prompt "Describe slot"
                   :sources '(slot-source
                              slot-non-nyxt-source
                              slot-internal-source))))
        (describe-slot :class (class-sym slot) :name (name slot)))))

(-> documentation-first-line (t symbol) (values (maybe string) &optional))
(defun documentation-first-line (object doc-type)
  "Return the first non-empty line of OBJECT's DOC-TYPE documentation."
  (let ((doc (documentation object doc-type)))
    (when doc
      (let ((line (first-line doc)))
        (and line
             (not (uiop:emptyp (str:trim line)))
             (str:trim line))))))

(-> slot-row-detail (symbol symbol package) (values string &optional))
(defun slot-row-detail (class slot package)
  "Return the one-line detail for SLOT of CLASS."
  (let ((definition (class-slot class slot)))
    (or (and definition (documentation-first-line definition t))
        (let ((type (and definition
                         (closer-mop:slot-definition-type definition))))
          (unless (member type '(t nil))
            (prini-to-string type :pretty nil :package package)))
        (and definition
             (closer-mop:slot-definition-initfunction definition)
             (prini-to-string (closer-mop:slot-definition-initform definition)
                              :pretty nil
                              :package package))
        "")))

(-> write-class-section (string list function function) (values null &optional))
(defun write-class-section (title items url detail)
  "Write TITLE and a name-over-detail list of ITEMS.
URL and DETAIL receive an item. DETAIL returns the second line, or NIL."
  (when items
    (spinneret:with-html
      (:h2 title)
      (:ul :class "list"
           (dolist (item items)
             (let ((text (or (funcall detail item) "")))
               (:li
                (:a :href (funcall url item)
                    :title (unless (uiop:emptyp text) text)
                    (:span (variable-display-name item))
                    (:span text))))))))
  nil)

(define-internal-page-command-global describe-class
    (&key
     (class (prompt1
             :prompt "Describe class"
             :sources '(class-source
                        class-non-nyxt-source
                        class-internal-source))))
    (buffer (str:concat "*Help-" (if class (symbol-name class) "class") "*")
            'nyxt/mode/help:help-mode)
  "Inspect a class and show it in a help buffer."
  (let ((class-object (and (symbolp class) class (find-class class nil))))
    (spinneret:with-html-string
      (:nstyle
        '(h1
          :margin "0")
        `(.package
          :margin "7px 0 0"
          :font-size "11px"
          :line-height "17px"
          :color ,theme:primary-color)
        '(.summary
          :max-width "80ch"
          :margin "17px 0 0"
          :font-size "17px"
          :line-height "24px")
        (describe-value-css theme:primary-color
                            theme:on-background-color
                            theme:action-color
                            theme:background-color-))
      (if class-object
          (let* ((package (symbol-package class))
                 (home (or package *package*))
                 (metaclass (sera:class-name-of class-object))
                 (mode-p (subtypep class 'mode))
                 (slots (safe-sort (class-slots class :visibility :external)))
                 (commands (when (and mode-p package)
                             (safe-sort (sym:package-commands package))))
                 (methods (safe-sort
                           (remove-if #'listp
                                      (mapcar #'mopu:generic-function-name
                                              (mopu:generic-functions class)))))
                 (supers (remove nil
                                 (mapcar #'class-name
                                         (mopu:direct-superclasses class))))
                 (subs (safe-sort
                        (remove nil
                                (mapcar #'class-name
                                        (mopu:direct-subclasses class))))))
            (progn
              (:h1 (variable-display-name class))
              (when package
                (:p :class "package"
                    (package-display-name (package-name package))))
              (dolist (paragraph (documentation-paragraphs
                                  (documentation class 'type)))
                (:p :class "summary"
                    (:raw (resolve-backtick-quote-links paragraph home))))
              (when (or mode-p metaclass)
                (:p :class "facts"
                    (when mode-p
                      (:span "mode"))
                    (when metaclass
                      (:span
                       (if (and (symbolp metaclass) (find-class metaclass nil))
                           (:a :href (nyxt-url 'describe-class :class metaclass)
                               (variable-display-name metaclass))
                           (prini-to-string metaclass :pretty nil :package home))))))
              ;; TODO: Show mode keybindings for a better mode help (would be a
              ;; killer one)? We'd need to do some hack to inspect the keybindings
              ;; from the class somehow. Maybe :allocation :class so that keymap is
              ;; allocated/modified in place?
              ;; REVIEW: Maybe (make-instance MODE-NAME)?
              (write-class-section
               "Slots" slots
               (lambda (slot)
                 (nyxt-url 'describe-slot :class class :name slot))
               (lambda (slot)
                 (slot-row-detail class slot home)))
              (write-class-section
               "Commands" commands
               (lambda (command)
                 (nyxt-url 'describe-function :fn command))
               (lambda (command)
                 (documentation-first-line command 'function)))
              (write-class-section
               "Methods" methods
               (lambda (method)
                 (nyxt-url 'describe-function :fn method))
               (lambda (method)
                 (documentation-first-line method 'function)))
              (write-class-section
               "Direct superclasses" supers
               (lambda (super)
                 (nyxt-url 'describe-class :class super))
               (lambda (super)
                 (documentation-first-line super 'type)))
              (write-class-section
               "Direct subclasses" subs
               (lambda (sub)
                 (nyxt-url 'describe-class :class sub))
               (lambda (sub)
                 (documentation-first-line sub 'type)))))
          (progn
            (:h1 (if (symbolp class) (variable-display-name class) "Class"))
            (:p :class "summary" "This class is not available."))))))

(define-command-global describe-mode (&key (mode (prompt1 :prompt "Describe mode"
                                                          :sources 'mode-source)))
  "Inspect a mode and show it in a help buffer."
  (when mode
    (describe-class :class mode)))

(-> pretty-keyspec (string string) (values string &optional))
(defun pretty-keyspec (keyspec print-style)
  "Return KEYSPEC written in PRINT-STYLE.
\"cua\" spells modifiers the same way `nkeymaps:pretty-binding-keys' does.
Any other style keeps the keyspec."
  (if (string= print-style "cua")
      (str:replace-all
       "M-" #-(or darwin win32) "Alt+" #+darwin "Option+" #+win32 "Alt+"
       (str:replace-all
        "S-" #-(or darwin win32) "Super+" #+darwin "Command+" #+win32 "Win+"
        (str:replace-all
         "s-" #-(or darwin win32) "Shift+" #+darwin "Shift+" #+win32 "Shift+"
         (str:replace-all
          "C-" #-(or darwin win32) "Ctrl+" #+darwin "Ctrl+" #+win32 "Ctrl+"
          keyspec))))
      keyspec))

(-> keymap-section-title (string string) (values string &optional))
(defun keymap-section-title (name scheme-name)
  "Return a short heading for keymap NAME.
\"prompt-buffer-mode-emacs-map\" with scheme \"emacs\" becomes \"Prompt buffer\"."
  (let* ((schemes (sort (remove-if #'uiop:emptyp
                                   (remove-duplicates
                                    (remove nil (list scheme-name
                                                      "vi-normal" "vi-insert"
                                                      "emacs" "default" "cua"))
                                    :test #'string=))
                        #'> :key #'length))
         (stem (if (str:ends-with-p "-map" name)
                   (subseq name 0 (- (length name) 4))
                   name))
         (stem (or (loop for scheme in schemes
                         for suffix = (format nil "-~a" scheme)
                         when (str:ends-with-p suffix stem)
                           return (subseq stem 0 (- (length stem) (length suffix))))
                   stem))
         (stem (if (str:ends-with-p "-mode" stem)
                   (subseq stem 0 (- (length stem) 5))
                   stem))
         (words (str:split "-" stem :omit-nulls t)))
    (if words
        (format nil "~@(~a~)~{ ~a~}" (first words) (rest words))
        name)))

(-> binding-symbol (t) (values (or symbol null) &optional))
(defun binding-symbol (bound-value)
  "Return the symbol BOUND-VALUE names."
  (typecase bound-value
    (command (name bound-value))
    (symbol bound-value)))

(-> binding-label (t) (values string &optional))
(defun binding-label (bound-value)
  "Return the name to show for BOUND-VALUE."
  (let ((symbol (binding-symbol bound-value)))
    (if symbol
        (string-downcase (symbol-name symbol))
        (prini-to-string bound-value))))

(-> binding-summary (t) (values string &optional))
(defun binding-summary (bound-value)
  "Return the first documentation line of BOUND-VALUE."
  (or (when-let ((symbol (binding-symbol bound-value)))
        (documentation-line symbol 'function nil))
      ""))

(-> binding-target (t) (values (or string null) &optional))
(defun binding-target (bound-value)
  "Return the help page URL for BOUND-VALUE."
  (when-let ((symbol (binding-symbol bound-value)))
    (nyxt-url 'describe-function :fn symbol)))

(-> buffer-binding-groups (buffer string list) list)
(defun buffer-binding-groups (buffer print-style exclude)
  "Return (TITLE PAIRS) for every keymap of BUFFER that has bindings.
Each pair is (KEYSPEC . VALUE), sorted by command.
EXCLUDE is a list of command symbols to leave out."
  (loop for keymap in (current-keymaps buffer)
        for pairs = (alex:hash-table-alist (keymaps:keymap-with-parents->map keymap))
        for included = (delete-if (lambda (pair)
                                    (member (binding-symbol (cdr pair)) exclude))
                                  pairs)
        when included
          collect (list (keymap-section-title (or (keymaps:name keymap) "") print-style)
                        (sort included #'string<
                              :key (lambda (pair)
                                     (format nil "~a ~a"
                                             (binding-label (cdr pair))
                                             (car pair)))))))

(defun bindings-style ()
  "Return the stylesheet for a bindings table."
  (spinneret:with-html-string
    (:nstyle
      '("table.bindings"
        :width "100%"
        :margin "0"
        :border "none"
        :border-collapse "separate"
        :border-spacing "0"
        :table-layout "fixed")
      '("table.bindings col.command"
        :width "26%")
      '("table.bindings col.shortcut"
        :width "22%")
      `("table.bindings th, table.bindings td"
        :border "none"
        :border-radius "0"
        :background-color "transparent"
        :color ,theme:on-background-color
        :font-size "17px"
        :font-weight "400"
        :line-height "24px"
        :text-align "left"
        :vertical-align "middle"
        :padding "0"
        :overflow "hidden"
        :text-overflow "ellipsis"
        :white-space "nowrap")
      `("table.bindings tbody td"
        :height "44px"
        :padding-right "17px"
        :box-shadow ,(format nil "inset 0 -1px 0 ~a" theme:background-color-))
      '("table.bindings tbody td:last-child"
        :padding-right "0")
      '("table.bindings tbody tr:last-child td"
        :box-shadow "none")
      '("table.bindings tbody tr:has(+ tr.group) td"
        :box-shadow "none")
      `("table.bindings tbody tr:not(.group):hover td"
        :background-color ,theme:background-color-
        :box-shadow "none")
      '("table.bindings tbody tr:not(.group):has(+ tr:not(.group):hover) td"
        :box-shadow "none")
      '("table.bindings tbody tr:not(.group):hover td:first-child"
        :border-top-left-radius "7px"
        :border-bottom-left-radius "7px")
      '("table.bindings tbody tr:not(.group):hover td:last-child"
        :border-top-right-radius "7px"
        :border-bottom-right-radius "7px")
      `("table.bindings td.command a"
        :display "block"
        :overflow "hidden"
        :text-overflow "ellipsis"
        :white-space "nowrap"
        :color ,theme:on-background-color
        :text-decoration "none"
        :opacity "1")
      '("table.bindings td.command a:hover"
        :opacity "1")
      `("table.bindings td.command a:focus-visible"
        :outline "2px solid"
        :outline-color ,theme:action-color
        :outline-offset "2px")
      '("table.bindings td.shortcut"
        :font-weight "600")
      `("table.bindings td.detail"
        :color ,theme:primary-color)
      `("table.bindings tr.group th"
        :height "auto"
        :padding "55px 0 7px"
        :border-radius "0"
        :font-size "24px"
        :font-weight "600"
        :line-height "37px"
        :color ,theme:on-background-color
        :background-color "transparent"
        :box-shadow "none"
        :overflow "visible"
        :white-space "normal")
      '("table.bindings tbody tr.group:first-of-type th"
        :padding-top "17px")
      '("table.bindings tr:last-of-type td"
        :border-radius "0")
      '("table.bindings th:first-of-type, table.bindings th:last-of-type"
        :border-radius "0"))))

(defun binding-row (keyspec bound-value print-style &key panel)
  "Present one binding as a command, its shortcut, and its summary.
When PANEL is a panel buffer, the command link opens its help page in the
page beside PANEL."
  (let* ((label (binding-label bound-value))
         (summary (binding-summary bound-value))
         (key (pretty-keyspec keyspec print-style))
         (target (binding-target bound-value)))
    (spinneret:with-html
      (:tr
       (:td :class "command"
            (:a :href (if panel "#" target)
                :title (if (str:emptyp summary) label summary)
                :onclick (when (and panel target)
                           (ps:ps
                             (ps:chain event (prevent-default))
                             (nyxt/ps:lisp-eval
                              (:title "open-hotkey" :buffer panel)
                              (open-url-from-panel panel target))
                             nil))
                label))
       (:td :class "shortcut" key)
       (:td :class "detail" summary)))))

(defun bindings-table (groups print-style panel)
  "Write GROUPS of bindings as an HTML table."
  (spinneret:with-html
    (:table :class "bindings"
      (:colgroup
       (:col :class "command")
       (:col :class "shortcut")
       (:col))
      (:tbody
       (dolist (group groups)
         (:tr :class "group"
              (:th :colspan 3 :scope "rowgroup" (first group)))
         (dolist (pair (second group))
           (binding-row (car pair) (cdr pair) print-style :panel panel)))))))

(defparameter *tutorial-quickstart-commands*
  '(set-url reload-current-buffer
    set-url-new-buffer
    switch-buffer-previous
    nyxt/mode/history:history-backwards
    nyxt/mode/history:history-forwards
    nyxt/mode/hint:follow-hint
    nyxt/mode/hint:follow-hint-new-buffer
    quit execute-command describe-bindings)
  "Commands shown under Quickstart in the tutorial and Hotkeys.")

(export-always 'buffer-bindings-html)
(defun buffer-bindings-html (buffer &key quickstart-p panel)
  "Return the styled bindings table for BUFFER.
QUICKSTART-P lists the tutorial commands first in a table of their own.
PANEL, when supplied, opens each command link in the page beside that panel."
  (let* ((print-style (when (input-buffer-p buffer) (keymaps:name (keyscheme buffer))))
         (quickstart (when (and print-style quickstart-p) *tutorial-quickstart-commands*))
         (groups (when print-style (buffer-binding-groups buffer print-style quickstart))))
    (spinneret:with-html-string
      (:raw (bindings-style))
      (when quickstart
        (bindings-table (list (list "Quickstart"
                                    (loop for command in quickstart
                                          collect (cons (binding-keys command :buffer buffer)
                                                        command))))
                        print-style panel))
      (if groups
          (bindings-table groups print-style panel)
          (:p "This buffer has no keybindings.")))))

;; Buffers can't be passed as argument since Nyxt URLs don't handle unreadable
;; objects.
(define-internal-page describe-bindings (&key buffer-id)
    (:title "*Help-bindings*" :page-mode 'nyxt/mode/help:help-mode)
  "Show a list of all available keybindings for buffer corresponding to BUFFER-ID."
  (if-let ((buffer (if buffer-id
                       (buffer-get (or (and (integerp buffer-id) buffer-id)
                                       (parse-buffer-id buffer-id)))
                       %buffer%)))
    (spinneret:with-html-string
      (:h1 "Bindings")
      (:raw (buffer-bindings-html buffer)))
    (spinneret:with-html-string
      (:h1 "Bindings")
      (:p (format nil "Buffer with ID ~a does not exist." buffer-id)))))

(define-command-global describe-bindings (buffer)
  "Show a list of all available keybindings in BUFFER."
  (buffer-load-internal-page-focus 'describe-bindings :buffer-id (id buffer)))

(defun describe-key-dispatch (command &optional buffer)
  (declare (ignore buffer))
  ;; TODO: Show when something is NOT bound!
  (unwind-protect (describe-command :command (typecase command
                                               (symbol command)
                                               (command (name command))))
    (setf (command-dispatcher *browser*) #'dispatch-command)
    (echo-dismiss)))

(define-command describe-key ()
  "Display binding of user-inputted keys."
  (setf (command-dispatcher *browser*) #'describe-key-dispatch)
  (echo "Press a key sequence to describe:"))

(export-always 'system-information)
(defun system-information ()
  (str:concat
   "Nyxt version: " +version+ +newline+
   "Web Renderer: " (name *renderer*) +newline+
   "OS: " (software-type) " " (software-version) +newline+
   "Lisp implementation: " (lisp-implementation-type) " " (lisp-implementation-version)
   #+sbcl
   (format nil " (Dynamic space: ~aMB)~%" (/ (sb-ext:dynamic-space-size) 1024 1024))
   "ASDF version: " (asdf:asdf-version) +newline+
   "Features: " (prin1-to-string *features*)))
