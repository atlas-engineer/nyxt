;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests/renderer)

(defvar *query* "match"
  "Default query pattern for search tests.")

(define-internal-page test-search-buffer (&key)
    (:title "*Search buffer test*")
  (let ((spinneret:*suppress-inserted-spaces* t))
    ;; Based on nyxt/tests/renderer-offline/search-buffer.lisp
    (spinneret:with-html-string (:body
                                 ;; non matches
                                 (:p "m") (:b "foo") (:i "atch")
                                 (:p "m" (:b "foo" (:i "atch")))
                                 ;; excluded nodes
                                 (:comment *query*) (:style *query*)
                                 (:script *query*) (:noscript  *query*)
                                 ;; matches
                                 (:p "foo match bar match baz")
                                 (:p (:b "foo") "match" (:b "bar") (:b "match"))
                                 (:p "m") (:b "a") (:i "t") (:b "c") (:i "h")
                                 (:p "foo") (:b "mat") (:i "ch") (:b "bar")
                                 (:p "m") (:b "") (:b "") (:b "atch")
                                 (:p "ma" (:b "tc" (:i "h")) "bar")
                                 (:p "foo" (:b "bar" (:i "ma") "tc") "h")
                                 (:p "m" (:b "" (:i "" (:b "atch"))))))))

(define-test search-buffer ()
  (nyxt:start :no-config t
              :no-auto-config t
              :socket "/tmp/nyxt-test.socket")
  (labels ((body (buffer)
             ;; The following would be easier, but it's not the same since the
             ;; renderer inserts a CSS zoom rule in the DOM.
             ;; (plump:serialize (elt (clss:select "body" (document-model buffer)) 0)
             ;;                  nil)
             (let ((dom (plump:parse (ffi-buffer-get-document buffer))))
               (plump:serialize (alex:first-elt (clss:select "body" dom)) nil)))
           (count-matches (buffer)
             ;; Multiple spans may correspond to a single match.
             (let ((matches (clss:select "span[nyxt-search-mark]"
                              (document-model buffer))))
               (parse-integer (plump:attribute (alex:last-elt matches)
                                               "nyxt-search-mark"))))
           (wait-for-test-page (buffer)
             ;; A fixed sleep is too short on slow (software-rendered)
             ;; renderers: the body was still empty when captured.
             (loop repeat 240
                   for dom = (ignore-errors (document-model buffer))
                   until (and dom
                              (<= 10 (length (clss:select "p" dom))))
                   do (sleep 0.5)))
           (assert-match-count (buffer pattern expected-count)
             ;; Wait for the reload to actually finish: polling the old
             ;; DOM is not enough since it is already populated.
             (let ((channel (nyxt::make-channel 1)))
               (hooks:once-on (nyxt:buffer-loaded-hook buffer) buffer
                 (lparallel.queue:push-queue t channel))
               (ffi-buffer-reload buffer)
               (assert-true (lparallel.queue:try-pop-queue
                             channel :timeout 60)))
             (nyxt/mode/search-buffer:search-document
              pattern
              :buffer buffer
              :node (elt (clss:select "body" (document-model buffer)) 0)
              :mark-p t)
             (sleep 0.5)
             (assert= expected-count (count-matches buffer)))
           (normalize-identifiers (string)
             ;; `nyxt-identifier's are renumbered on each document load,
             ;; so they are not stable across reloads and must not be
             ;; part of the DOM immutability comparison.
             (ppcre:regex-replace-all " nyxt-identifier=\"[0-9]+\"" string ""))
           (assert-dom-immutability (buffer expected-dom-body)
             (nyxt/mode/search-buffer:remove-search-marks buffer)
             (sleep 0.5)
             (assert-string= (normalize-identifiers expected-dom-body)
                             (normalize-identifiers (body buffer)))))
    (let ((buffer (buffer-load-internal-page-focus 'test-search-buffer)))
      (wait-for-test-page buffer)
      (let ((initial-dom-body (body buffer)))
        (assert-match-count buffer "h" 12)
        (assert-dom-immutability buffer initial-dom-body)
        (assert-match-count buffer "ch" 12)
        (assert-dom-immutability buffer initial-dom-body)
        (assert-match-count buffer "tch" 12)
        (assert-dom-immutability buffer initial-dom-body)
        (assert-match-count buffer "atch" 12)
        (assert-dom-immutability buffer initial-dom-body)
        (assert-match-count buffer "match" 10)
        (assert-dom-immutability buffer initial-dom-body))))
  (nyxt:quit))
