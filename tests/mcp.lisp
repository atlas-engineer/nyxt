;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests)

(defun mcp-call (method &optional params id)
  "Send one JSON-RPC request to the in-process MCP handler."
  (let ((message (make-hash-table :test 'equal)))
    (setf (gethash "jsonrpc" message) "2.0"
          (gethash "method" message) method)
    (when id
      (setf (gethash "id" message) id))
    (when params
      (setf (gethash "params" message) params))
    (nyxt::mcp-handle-json (nyxt::json-encode message))))

(define-test mcp-initialize-names-nyxt ()
  (let ((response (mcp-call "initialize"
                            (let ((params (make-hash-table :test 'equal)))
                              (setf (gethash "protocolVersion" params) "2024-11-05")
                              params)
                            1)))
    (assert-true (search "\"name\":\"nyxt\"" response))
    (assert-true (search "2024-11-05" response))))

(define-test mcp-eval-adds ()
  (let* ((arguments (make-hash-table :test 'equal))
         (params (make-hash-table :test 'equal)))
    (setf (gethash "form" arguments) "(+ 1 2)"
          (gethash "name" params) "eval"
          (gethash "arguments" params) arguments)
    (let ((response (mcp-call "tools/call" params 2)))
      (assert-true (search "3" response))
      (assert-true (search "\"isError\":false" response)))))

(define-test mcp-describe-symbol-finds-documentation ()
  (let* ((arguments (make-hash-table :test 'equal))
         (params (make-hash-table :test 'equal)))
    (setf (gethash "symbol" arguments) "cl:length"
          (gethash "name" params) "describe-symbol"
          (gethash "arguments" params) arguments)
    (assert-true (search "arglist" (mcp-call "tools/call" params 3)))))

(define-test mcp-notification-has-no-reply ()
  (assert-false (mcp-call "notifications/initialized")))

(define-test mcp-unknown-method-is-an-error ()
  (assert-true (search "-32601" (mcp-call "no-such-method" nil 4))))

(defun mcp-stdio-exchange (request)
  "Run REQUEST, a UTF-8 MCP message, through the stdio server. Return the reply."
  (let ((input (flexi-streams:make-in-memory-input-stream
                (flexi-streams:string-to-octets request :external-format :utf-8)))
        (output (flexi-streams:make-in-memory-output-stream)))
    (nyxt:serve-mcp-stdio :input input :output output)
    (flexi-streams:octets-to-string
     (flexi-streams:get-output-stream-sequence output)
     :external-format :utf-8)))

(define-test mcp-stdio-eval ()
  (let ((response (mcp-stdio-exchange
                   "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",\"params\":{\"name\":\"eval\",\"arguments\":{\"form\":\"(+ 1 2)\"}}}\n")))
    (assert-true (search "3" response))
    (assert-true (search "\"isError\":false" response))))

(define-test mcp-stdio-framed-initialize ()
  (let* ((body "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"initialize\",\"params\":{\"protocolVersion\":\"2025-06-18\"}}")
         (request (format nil "Content-Length: ~d~c~c~c~c~a"
                          (length (flexi-streams:string-to-octets
                                   body :external-format :utf-8))
                          #\Return #\Newline #\Return #\Newline body)))
    (assert-true (search "\"name\":\"nyxt\"" (mcp-stdio-exchange request)))))

(define-test mcp-stdio-notification-has-no-reply ()
  (assert-false (plusp (length (mcp-stdio-exchange
                                "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}\n")))))

(define-test mcp-http-eval ()
  (let ((url (nyxt:start-mcp-server)))
    (unwind-protect
         (let ((body (dexador:post url
                                   :headers '(("Content-Type" . "application/json"))
                                   :content "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",\"params\":{\"name\":\"eval\",\"arguments\":{\"form\":\"(+ 1 2)\"}}}")))
           (assert-true (search "3" body)))
      (nyxt:stop-mcp-server))))
