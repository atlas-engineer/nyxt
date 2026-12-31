;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(nyxt:define-package :nyxt/mode/process
  (:documentation "Package for `process-mode', mode to conditionally act on
file/directory.

APIs that `process-mode' has:
- Slots:
  - `path-url' to set the path tracked by the mode.
- Methods:
  - `process-runs-p' reports whether enabling the mode should start its thread.
  - `firing-condition', continuously checked for whether to run the...
  - `action'---the actual thing to run.
  - `cleanup' runs after `firing-condition' returns :RETURN to clean up the mode.
- Slots continued:
  - `thread' as the thread that all the `action's happen on. Usually needs not
    be altered, because the default is intuitive enough.
- Internal helpers:
  - `thread-alive-p' to check on the `thread'.
  - `call-cleanup' to relay things to `cleanup' code.

It also uses threading utilities like `destroy-thread*', `sera:synchronized',
and `bt:thread-alive-p'."))
(in-package :nyxt/mode/process)

(define-mode process-mode ()
  "Conditionally execute a file/directory-related `action' in a separate thread.

Possible applications:
- Web server.
- Repeating an action at regular intervals (`nyxt/mode/repeat').
- Live tracking of filesystem/data in a file/directory.

The mode itself should not be used directly. Rather, it should be subclassed and
extended with custom logic.

See `nyxt/mode/process' package documentation for implementation details and
internal programming APIs."
  ((visible-in-status-p nil)
   (path-url
    nil
    :type (or quri:uri null)
    :documentation "URL where `action' runs.
It's not necessarily the same as the current buffer's URL.")
   (thread
    nil
    :type (or bt:thread null)
    :export nil
    :documentation "Thread where `action' runs."))
  (:toggler-command-p nil))

(export-always 'process-runs-p)
(defgeneric process-runs-p (mode)
  (:method ((mode process-mode))
    nil)
  (:documentation "Return non-nil when enabling MODE should start its thread."))

(export-always 'firing-condition)
(defgeneric firing-condition (mode url)
  (:method ((mode process-mode) url)
    (declare (ignore mode url))
    t)
  (:documentation "Return whether ACTION should run for MODE at URL.
When the method returns :RETURN, the process is stopped."))

(export-always 'action)
(defgeneric action (mode url)
  (:method ((mode process-mode) url)
    (declare (ignore mode url))
    nil)
  (:documentation "Run the process action for MODE at URL."))

(export-always 'cleanup)
(defgeneric cleanup (mode url)
  (:method ((mode process-mode) url)
    (declare (ignore mode url))
    nil)
  (:documentation "Clean up MODE after the process at URL ends."))

(defmethod thread-alive-p ((mode process-mode))
  (and (thread mode) (bt:thread-alive-p (thread mode))))

(defmethod enable ((mode process-mode) &key)
  (when (and (process-runs-p mode)
             (not (thread-alive-p mode)))
    (setf (path-url mode)
          (or (path-url mode) (url (buffer mode))))
    (setf (thread mode)
          (run-thread "process"
            (loop for condition-value = (firing-condition mode (path-url mode))
                  when (eq condition-value :return)
                    do (progn
                         (disable-modes* (sera:class-name-of mode) (buffer mode))
                         (return))
                  else
                    when condition-value
                      do (sera:synchronized (mode)
                           (action mode (path-url mode))))))))

(defmethod call-cleanup ((mode process-mode) &key)
  (cleanup mode (path-url mode)))

(defmethod disable ((mode process-mode) &key)
  (call-cleanup mode)
  (destroy-thread* (thread mode)))
