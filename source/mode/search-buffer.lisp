;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(nyxt:define-package :nyxt/mode/search-buffer
  (:documentation "Package for `search-buffer-mode', for incremental buffer search."))
(in-package :nyxt/mode/search-buffer)

(define-mode search-buffer-mode ()
  "Incremental search on a single or multiple buffers."
  ((visible-in-status-p nil)
   (style
    (theme:themed-css (theme *browser*)
      `("span[nyxt-search-mark]"
        :background-color ,theme:secondary-color !important
        :color ,theme:on-secondary-color !important
        :border-radius 2px
        :z-index #.(1- (expt 2 31)))
      `("span[nyxt-search-mark].nyxt-current-search-mark"
        :background-color ,theme:highlight-color !important)
      '(:keyframes "mark"
                   (0% :background-position 0 0%)
                   (100% :background-position 0 100%)))
    :documentation "The style of the search overlays.")
   (keyscheme-map
    (define-keyscheme-map "search-buffer-mode" ()
      keyscheme:cua
      (list
       "C-f" 'search-buffer
       "f3" 'search-buffer
       "M-f" 'remove-search-marks)
      #+darwin keyscheme:cua
      #+darwin
      (list
       "S-f" 'search-buffer)
      keyscheme:emacs
      (list
       "C-s s" 'search-buffer
       "C-s k" 'remove-search-marks)
      keyscheme:vi-normal
      (list
       "/" 'search-buffer
       "?" 'remove-search-marks))))
  (:toggler-command-p nil))

(define-configuration document-buffer
  ((default-modes (cons 'search-buffer-mode %slot-value%))))

(define-class search-match ()
  ((pattern
    ""
    :type string
    :documentation "The requested search pattern.")
   (body
    ""
    :type string
    :documentation "The full context of the match.
It is the concatenation of text nodes that constitute the match.")
   (buffer
    nil
    :type (maybe buffer)
    :documentation "The buffer where the match is found.")
   (marked-p
    nil
    :type boolean
    :writer nil
    :reader marked-p
    :documentation "Whether the match is shown in its corresponding `buffer'.
Requires running JavaScript code.")
   (nodes
    '()
    :type (list-of plump:node)
    :documentation "The list of text nodes where the match is found.")
   (id
    0
    :type alex:non-negative-fixnum
    :documentation "The unique identifier.
Useful to reference the match via CSS selectors.")
   (identifier-beg
    ""
    :type (maybe string)
    :documentation "DOM coordinate that marks the beginning of the match.")
   (node-index-beg
    0
    :type alex:non-negative-fixnum
    :documentation "DOM coordinate that marks the beginning of the match.")
   (text-index-beg
    0
    :type alex:non-negative-fixnum
    :documentation "DOM coordinate that marks the beginning of the match.")
   (identifier-end
    ""
    :type (maybe string)
    :documentation "DOM coordinate that marks the end of the match.")
   (node-index-end
    0
    :type alex:non-negative-fixnum
    :documentation "DOM coordinate that marks the end of the match.")
   (text-index-end
    0
    :type alex:non-negative-fixnum
    :documentation "DOM coordinate that marks the end of the match."))
  (:documentation "A `search-match' captures the means to manipulate matches via
two complementary ways: (1) the Lisp-side DOM (powered by `plump' and
`nyxt/dom'), and (2) Javascript."))

(defmethod (setf marked-p) (value (match search-match))
  (when value (mark match))
  (setf (slot-value match 'marked-p) value))

(defmethod css-selector ((match search-match))
  "Return a CSS selector that uniquely identifies MATCH."
  (format nil "span[nyxt-search-mark=\"~a\"]" (id match)))

(defun search-match-mark-spec (match)
  "Return the page coordinates MARK-MATCHES needs to wrap MATCH."
  (list (id match)
        (identifier-beg match)
        (identifier-end match)
        (node-index-beg match)
        (node-index-end match)
        (text-index-beg match)
        (text-index-end match)))

(defun mark-matches (matches)
  "Mark MATCHES on their buffer in one page script.
The live page is stamped once so each match can be found by `nyxt-identifier'.
MATCHES are wrapped from last to first, so an earlier match keeps its child
index after a later sibling is wrapped.

The DOM is mutated by wrapping each match in a span element. When a match
spans multiple text nodes, several span elements wrap that match.

Style the spans with the CSS selector \"[nyxt-search-mark]\"."
  (when matches
    (let ((buffer (buffer (first matches)))
          (specs (mapcar #'search-match-mark-spec (reverse matches))))
      (nyxt:ensure-live-nyxt-identifiers buffer)
      (ps-eval :buffer buffer
        ;; StaticRange may improve performance at the cost of correctness.
        (defun create-range () (ps:chain document (create-range)))

        (defun create-match-element (value)
          (let ((elem (ps:chain document (create-element "span"))))
            (ps:chain elem (set-attribute "nyxt-search-mark" value))
            elem))

        (defun wrap (range new-parent) (ps:chain range (surround-contents new-parent)))

        (defun test-node (node) (ps:chain (eq node this)))

        (defun text-nodes-within-bounds (root node-beg node-end)
          "Return text nodes under ROOT, bounded by NODE-BEG and NODE-END."
          ;; No need to raise an error when node-beg/end don't descend from root
          ;; since, in the particular context of `mark', it always holds true.
          (let ((nodes '())
                ;; Tersely written due to PS limitations.
                ;; 4 means that only text nodes are collected by the generator.
                ;; https://developer.mozilla.org/en-US/docs/Web/API/TreeWalker/whatToShow
                (walker (ps:chain document (create-tree-walker root 4 null false))))
            (loop for text-node = (ps:chain walker (next-node))
                  while text-node
                  do (ps:chain nodes (push text-node)))
            (let ((beg (ps:chain nodes (find-index test-node node-beg)))
                  (end (1+ (ps:chain nodes (find-last-index test-node node-end)))))
              (setf nodes (ps:chain nodes (slice beg end))))))

        (dolist (spec (ps:lisp (list 'quote specs)))
          (let* ((id (ps:getprop spec 0))
                 (elem-beg (nyxt/ps:qs-nyxt-id (ps:@ document body)
                                               (ps:getprop spec 1)))
                 (elem-end (nyxt/ps:qs-nyxt-id (ps:@ document body)
                                               (ps:getprop spec 2)))
                 (node-beg (ps:@ elem-beg child-nodes (ps:getprop spec 3)))
                 (node-end (ps:@ elem-end child-nodes (ps:getprop spec 4)))
                 (text-beg (ps:getprop spec 5))
                 (text-end (ps:getprop spec 6))
                 (range (create-range)))
            (ps:chain range (set-start node-beg text-beg))
            (ps:chain range (set-end node-end text-end))
            (ps:try
             ;; Errors when a node is partially selected by the Range.
             ;; https://www.w3.org/TR/DOM-Level-2-Traversal-Range/ranges.html#td-partially-selected.
             (wrap range (create-match-element id))
             (:catch (error)
               ;; If there are partially selected nodes, wrap each of the text nodes.
               (let* ((root-elem (if (ps:chain elem-beg (contains node-end))
                                     elem-beg
                                     (ps:@ elem-end parent-element)))
                      (nodes (text-nodes-within-bounds root-elem node-beg node-end)))
                 (loop with last-index = (1- (ps:chain nodes length))
                       for i from 0 to last-index
                       do (cond ((= i 0)
                                 (let ((range (create-range)))
                                   (ps:chain range (select-node-contents node-beg))
                                   (ps:chain range (set-start node-beg text-beg))
                                   (wrap range (create-match-element id))))
                                ((= i last-index)
                                 (let ((range (create-range)))
                                   (ps:chain range (select-node-contents node-end))
                                   (ps:chain range (set-end node-end text-end))
                                   (wrap range (create-match-element id))))
                                (t
                                 (let ((range (create-range)))
                                   (ps:chain range (select-node-contents (ps:getprop nodes i)))
                                   (wrap range (create-match-element id)))))))))))))))

(defmethod mark ((match search-match))
  "Mark MATCH in its corresponding buffer.
The live page is stamped first so the match can be found by `nyxt-identifier'.

The DOM is mutated via Javascript by wrapping MATCH around a span element.  In
some cases, when MATCH spans multiple text nodes, multiple span elements wrap
MATCH.

Style it via CSS selector \"[nyxt-search-mark]\"."
  (mark-matches (list match)))

(defmethod mark-alternate ((match search-match) &key (scroll t))
  "Mark MATCH and optionally SCROLL it into view.

Differs from `mark' in the sense that is allows for a more refined styling.
This is particularly useful when MATCH needs to stand out from others matches.

Style it via CSS selector \".nyxt-current-search-mark\"."
  (ps-eval :buffer (buffer match)
    ;; Note that multiple span elements may feature class
    ;; .nyxt-current-search-mark.  I.e., to a single match may correspond
    ;; several span elements.
    (ps:dolist (elem (nyxt/ps:qsa (ps:@ document body)
                                  "span[nyxt-search-mark].nyxt-current-search-mark"))
      (ps:chain elem class-list (remove "nyxt-current-search-mark")))
    (let ((match-selector (ps:lisp (css-selector match))))
      (ps:dolist (elem (nyxt/ps:qsa (ps:@ document body) match-selector))
        (ps:chain elem class-list (add "nyxt-current-search-mark")))
      (when (ps:lisp scroll)
        (let ((match (nyxt/ps:qs (ps:@ document body) match-selector)))
          (when match
            (ps:chain match (scroll-into-view (ps:create block "center")))
            (ps:chain match parent-element (focus))))))))

(defmethod invisible-p ((match search-match))
  "Whether MATCH is invisible in its corresponding buffer."
  (ps-eval :buffer (buffer match)
    (let ((elem (nyxt/ps:qs (ps:@ document body) (ps:lisp (css-selector match)))))
          (and elem (nyxt/ps:element-invisible-p elem)))))

;; More powerful than sera:ellipsize or str:shorten.
;; TODO Add tests.
(defun centered-ellipsize (str beg end &key (len-max 80) (ellipsis "[...]"))
  "Return a substring of STR of length LEN-MAX, at most.

The substring of STR bounded by BEG and END is centered in the returned
truncated string, and ELLIPSIS is added at the boundary when needed."
  (let ((len-str (length str))
        (len-ellipsis (length ellipsis))
        (len-match (1+ (- end beg))))
    (cond ((or (< beg 0) (> end len-str))
           (error "Match out of bounds."))
          ((>= len-max len-str) str)
          ((> len-match len-max)
           (str:concat (subseq str 0 (- len-max len-ellipsis))
                       ellipsis))
          ((> len-str len-max)
           (let* ((delta (floor (/ (- len-max len-match) 2)))
                  (new-beg (max 0 (- beg delta)))
                  (new-end (min len-str (+ end delta)))
                  (beg-omitted-p (not (zerop new-beg)))
                  (end-omitted-p (not (= new-end len-str))))
             (str:concat (when beg-omitted-p ellipsis)
                         (subseq str
                                 (if beg-omitted-p (+ new-beg len-ellipsis) new-beg)
                                 (if end-omitted-p (- new-end len-ellipsis) new-end))
                         (when end-omitted-p ellipsis)))))))

(defmethod prompter:object-attributes ((match search-match) (source prompter:source))
  `(("Match ID" ,(id match) (:width 1))
    ("Text" ,(centered-ellipsize
              (body match)
              (text-index-beg match)
              (if (sera:single (nodes match))
                  (text-index-end match)
                  (+ (reduce #'+
                             (butlast (nodes match))
                             :key (lambda (i) (length (plump:text i))))
                     (text-index-end match))))
            (:width 12))))

(defun search-contiguous (pattern str &key (found-pattern nil)
                                        (full-match-p nil)
                                        (test #'string=))
  "Search for PATTERN in STR given that FOUND-PATTERN has been observed.

When a match is found, return the substring of PATTERN and a list of position
indices relative to STR.

TEST is a function of 2 arguments that returns a boolean.  It determines what
qualifies as a match.

Note that only contiguous matches are considered.  For example:
(search-contiguous \"match\" \"a m\" :found-pattern \"m\") -> NIL
(search-contiguous \"match\" \"m a\" :found-pattern \"m\") -> NIL
(search-contiguous \"match\" \"a\"   :found-pattern \"m\") -> (values \"ma\" (0 1))"
  (declare (type string pattern) (type string str))
  (cond
    ((or (str:empty? pattern) (str:empty? str)) nil)
    ((string= "" (str:prefix (list found-pattern pattern)))
     (error (format nil "~a isn't a prefix of ~a" found-pattern pattern)))
    ((str:empty? found-pattern)
     (loop with delta = (if full-match-p
                            pattern
                            (subseq pattern 0 (1- (length pattern))))
           with len-str = (length str)
           for i downfrom (min (length delta) (length str)) to 1
           for beg = (search delta str :end1 i :start2 (- len-str i) :test test)
           when beg
             do (return (values (subseq delta 0 i) (list beg (+ beg i))))))
    (t
     (when-let* ((delta (sera:string-replace found-pattern pattern ""))
                 (len-delta (min (length delta) (length str)))
                 (beg (search delta str :end1 len-delta :end2 len-delta :test test)))
       (values (str:concat found-pattern (subseq delta 0 len-delta))
               (list beg (+ beg len-delta)))))))

(defun search-all (pattern str &key (test #'string=))
  "Return all pairs of indices where PATTERN is found in STR.

TEST is a function of 2 arguments that returns a boolean.  It determines what
qualifies as a match."
  (declare (type string pattern) (type string str))
  (unless (string-equal "" pattern)
    (loop with match-indices with len = (length pattern) with beg = 0
          while beg
          when (setf beg (search pattern str :start2 beg :test test))
            do (push (list beg (incf beg len)) match-indices)
          finally (return (nreverse match-indices)))))

(defvar *document-body-cache* (tg:make-weak-hash-table :test #'eq :weakness :key)
  "Document model to its body element.
Finding the body walks the model, so the element is reused until the model
object changes.")

(defvar *document-text-cache* (tg:make-weak-hash-table :test #'eq :weakness :key)
  "Body element to its text nodes in document order.
Each entry is (PARENT INDEX TEXT-NODE). The list is reused until the body
object changes.")

(defun document-text-entries (body)
  "Return BODY's text nodes as (PARENT INDEX TEXT-NODE), in document order.
Script, style, and other full-text elements are skipped, matching `search-document'."
  (or (gethash body *document-text-cache*)
      (setf (gethash body *document-text-cache*)
            (let ((entries '()))
              (labels ((walk (node)
                         (loop for child across (plump:children node)
                               for index from 0
                               do (typecase child
                                    (plump:fulltext-element)
                                    (plump:nesting-node (walk child))
                                    (plump:text-node
                                     (push (list node index child) entries))))))
                (walk body))
              (nreverse entries)))))

(defun document-body-node (buffer)
  "Return BUFFER's document body from the cached model, or NIL."
  (when-let ((dom (and buffer (document-model buffer))))
    (or (gethash dom *document-body-cache*)
        (let ((body (clss:select "body" dom)))
          (when (plusp (length body))
            (setf (gethash dom *document-body-cache*) (elt body 0)))))))

(export-always 'search-document)
(defun search-document (pattern &key buffer
                                     (node (document-body-node buffer))
                                     (mark-p nil)
                                     (test #'string-equal))
  "Search for PATTERN in BUFFER's DOM NODE.

NODE is a `plump' or `nyxt/dom' object.

TEST is a function of 2 arguments that returns a boolean.  It determines what
qualifies as a match.

MARK-P accepts the following values:
- NIL, to disable marking matches;
- T, to mark all matches;
- INTEGER, to mark those many matches."
  (let ((matches) (partial-match) (seen) (idx 0))
    (labels
        ((traverse-dfs (node)
           "Traverse NODE depth-first-search and collect search matches."
           (loop for child across (plump:children node) and index from 0
                 do (typecase child
                      ;; Filter style, script and noscript elements.
                      (plump:fulltext-element)
                      (plump:nesting-node (traverse-dfs child))
                      (plump:text-node
                       (visit-text node index child)))))
         (visit-text (node index child)
           (let ((text (plump:text child)))
             ;; Matches circumscribed to a single node
             (loop for match in (search-all pattern text :test test)
                   for id = (nyxt/dom:get-nyxt-id node)
                   do (push (make-instance
                             'search-match
                             :pattern pattern
                             :body text
                             :buffer buffer
                             :nodes (list child)
                             :id (incf idx)
                             :identifier-beg id
                             :node-index-beg index
                             :text-index-beg (first match)
                             :identifier-end id
                             :node-index-end index
                             :text-index-end (second match))
                            matches))
             ;; Matches spanning multiple nodes
             (multiple-value-bind (patt bounds)
                 ;; Either match with what has been found thus
                 ;; far, or from scratch.
                 (if (plusp (length seen))
                     (search-contiguous pattern text :found-pattern seen :test test)
                     (search-contiguous pattern text :test test))
               (setf seen patt)
               (cond ((str:empty? seen)
                      (setf partial-match nil))
                     ((null partial-match)
                      (setf partial-match
                            (make-instance
                             'search-match
                             :pattern pattern
                             :buffer buffer
                             :nodes (list child)
                             :identifier-beg (nyxt/dom:get-nyxt-id node)
                             :node-index-beg index
                             :text-index-beg (first bounds))))
                     ((not (funcall test seen pattern))
                      (setf (nodes partial-match)
                            (append (nodes partial-match) (list child))))
                     (t
                      (setf (nodes partial-match)
                            (append (nodes partial-match) (list child))
                            (body partial-match)
                            (apply #'concatenate
                                   'string
                                   (mapcar #'plump:text (nodes partial-match)))
                            (id partial-match)
                            (incf idx)
                            (identifier-end partial-match)
                            (nyxt/dom:get-nyxt-id node)
                            (node-index-end partial-match)
                            index
                            (text-index-end partial-match)
                            (second bounds))
                      (push partial-match matches)
                      (setf partial-match nil
                            seen nil)))))))
      (when node
        (if (eq node (document-body-node buffer))
            (dolist (entry (document-text-entries node))
              (visit-text (first entry) (second entry) (third entry)))
            (traverse-dfs node))))
    ;; Search marks logic.
    (cond ((null mark-p)
           (setf matches (nreverse matches)))
          ((integerp mark-p)
           (setf matches (nreverse matches))
           (let ((batch (sera:firstn mark-p matches)))
             (mark-matches batch)
             (dolist (match batch)
               (setf (slot-value match 'marked-p) t)))
           matches)
          (t
           (setf matches (nreverse matches))
           (mark-matches matches)
           (dolist (match matches)
             (setf (slot-value match 'marked-p) t))
           matches))))

(define-command remove-search-marks (buffer)
  "Remove all search marks."
  (ps-eval :buffer buffer
    (dolist (match (nyxt/ps:qsa (ps:@ document body) "span[nyxt-search-mark]"))
      (let ((parent (ps:chain match parent-element)))
        (ps:chain match (insert-adjacent-h-t-m-l "beforebegin"
                                                 (ps:@ match inner-h-t-m-l)))
        (ps:chain match (remove))
        ;; Ensure text nodes aren't empty and adjacent ones are concatenated.
        (ps:chain parent (normalize))))))

(defun maybe-remove-search-marks (buffer)
  (unless (keep-search-marks-p buffer) (remove-search-marks buffer)))

(define-class search-buffer-source (prompter:source)
  ((prompter:name "Matches")
   (buffer nil :type (maybe buffer))
   (test-function
    nil
    :type (or null function)
    :documentation "The function that determines whether a search match is found.

When nil, the logic behind `smart-case-test' is applied, i.e. the search becomes
case sensitive if upper case characters are used in the query.

Set it to perform case-insensitive queries only:
\(define-configuration nyxt/mode/search-buffer:search-buffer-source
  ((nyxt/mode/search-buffer:test-function #'string-equal)))")
   (maximum-marked-matches
    1000
    :type integer
    :documentation "Maximum number of marked search matches.
The possible values are:
- NIL, to disable marking matches;
- T, to mark all matches;
- INTEGER, to mark those many matches.

Note that it doesn't set an upper bound on the number of matches returned by
`search-document'.  It only limits the number of marks added by the web
renderer, as it is an expensive computation.")
   (initial-delay
    0.25
    :documentation "Seconds to wait before searching.
Takes effect when the search pattern's length is less than `no-delay-length'.")
   (no-delay-length
    3
    :documentation "Search starts immediately for patterns at least this long.
For shorter search patterns, `initial-delay' applies.")
   (prompter:actions-on-current-suggestion-enabled-p t)
   (prompter:filter nil)
   (prompter:filter-preprocessor
    (lambda (preprocessed-suggestions source input)
      (declare (ignore preprocessed-suggestions))
      (let ((buffer (buffer source)))
        (remove-search-marks buffer)
        (unless (str:empty? input)
          (when (< (length input) (no-delay-length source))
            ;; Allow time for next keystroke to avoid long computations (see
            ;; `prompter::update-thread').
            (sleep (initial-delay source)))
          (search-document input
                           :buffer buffer
                           :test (or (test-function source) (smart-case-test input))
                           :mark-p (maximum-marked-matches source))))))
   (prompter:actions-on-return
    (lambda-command maybe-remove-search-marks (marks)
      (let ((match (first marks)))
        (maybe-remove-search-marks (buffer match))
        match)))
   (prompter:constructor
    (lambda (source)
      (when-let ((mode (find-mode (buffer source) 'search-buffer-mode)))
        (add-stylesheet "nyxt-search-stylesheet"
                        (style mode)
                        (buffer source)))))
   (prompter:destructor
    (lambda (prompter source)
      (declare (ignore source))
      (let ((search-buffers (mapcar #'buffer (prompter:sources prompter))))
        (mapcar #'maybe-remove-search-marks search-buffers)))))
  (:export-accessor-names-p t)
  (:export-class-name-p t)
  (:metaclass user-class)
  (:documentation "The source for search suggestions.
Fetches all the suggestions in `buffer' that match the input as per `test-function'."))

(defmethod initialize-instance :after
    ((source search-buffer-source)
     &key (actions-on-current-suggestion nil actions-supplied-p)
     &allow-other-keys)
  (declare (ignore actions-on-current-suggestion))
  (unless actions-supplied-p
    (setf (slot-value source 'prompter:actions-on-current-suggestion)
          (list (lambda-command mark-match (suggestion)
                  "Scroll to search match."
                  (set-current-buffer (buffer suggestion) :focus nil)
                  (maybe-update-marks suggestion source)
                  (when (invisible-p suggestion)
                    (setf (slot-value source 'prompter:suggestions)
                          (delete suggestion
                                  (slot-value source 'prompter:suggestions)
                                  :key #'prompter:value))
                    ;; FIXME Hack that enables the above deletion to cascade.
                    ;; See https://github.com/atlas-engineer/nyxt/issues/2894.
                    (when-let ((prompt (nyxt::source-prompt-buffer source)))
                      (prompter:run-action-on-current-suggestion prompt)))
                  (mark-alternate suggestion))))))

(defmethod maybe-update-marks (current-match (source search-buffer-source))
  "Recompute search marks, if needed.

At any given time, only `maximum-marked-matches' matches are marked."
  (unless (marked-p current-match)
    (let* ((matches (mapcar #'prompter:value (prompter:suggestions source)))
           (match-batch (find current-match
                              (sera:batches matches (maximum-marked-matches source))
                              :test #'member)))
      (remove-search-marks (buffer source))
      (mapcar (lambda (match) (setf (marked-p match) nil)) matches)
      (mark-matches match-batch)
      (dolist (match match-batch)
        (setf (slot-value match 'marked-p) t)))))

(define-command search-buffer (buffer)
  "Search incrementally on BUFFER.
To remove the search marks when closing the search prompt, set DOCUMENT-BUFFER's
`keep-search-marks-p' slot to nil by adding the following to the config file:

  (define-configuration document-buffer
    ((keep-search-marks-p nil)))"
  (prompt :prompt "Search text"
          :sources (make-instance 'search-buffer-source :buffer buffer)))

(define-command search-buffers (buffer)
  "Search incrementally in multiple buffers."
  (let ((buffers (prompt :prompt "Search in buffer(s)"
                         :sources (make-instance 'buffer-source
                                                 :buffer buffer
                                                 :actions-on-return #'identity))))
    (prompt :prompt "Search text"
            :sources (mapcar (lambda (buffer)
                               (make-instance
                                'search-buffer-source
                                :name (format nil "Matches from ~a" (url buffer))
                                :buffer buffer))
                             buffers))))
