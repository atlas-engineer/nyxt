;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests)

(define-test named-html-parse-parents-and-body ()
  (let* ((root (nyxt/dom:named-html-parse
                "<html><body><p>  hello   world </p></body></html>"))
         (paragraph (elt (clss:select "p" root) 0)))
    (assert-true (typep paragraph 'nyxt/dom:p-element))
    (assert-string= "hello world" (nyxt/dom:body paragraph))
    (assert-true (typep (first (nyxt/dom:parents paragraph)) 'nyxt/dom:body-element))))

(define-test named-json-parse-shares-tag-name-strings ()
  "Repeated tag names reuse one downcased string."
  (let* ((json
           (concatenate
            'string
            "{\"name\":\"HTML\",\"children\":[{\"name\":\"BODY\",\"children\":["
            "{\"name\":\"DIV\",\"attributes\":{\"class\":\"x\"}},"
            "{\"name\":\"DIV\"}]}]}"))
         (root (nyxt/dom:named-json-parse json))
         (divs (clss:select "div" root)))
    (assert-equal 2 (length divs))
    (assert-true (eq (plump:tag-name (elt divs 0))
                     (plump:tag-name (elt divs 1))))
    (assert-string= "div" (plump:tag-name (elt divs 0)))))

(define-test label-of-uses-for-attribute ()
  (let* ((root (nyxt/dom:named-html-parse
                "<label for=\"q\">Query</label><input name=\"q\">"))
         (input (elt (clss:select "input" root) 0)))
    (assert-true (typep input 'nyxt/dom:input-element))
    (assert-string= "Query" (nyxt/dom::label-of input))
    (assert-string= "Query" (nyxt/dom:body input))))
