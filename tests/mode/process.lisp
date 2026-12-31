;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests)
(use-nyxt-package-nicknames)

(define-class counting-process-mode (nyxt/mode/process:process-mode)
  ((run-count 0)
   (stop-after nil)))

(defmethod nyxt/mode/process:process-runs-p ((mode counting-process-mode))
  t)

(defmethod nyxt/mode/process:action ((mode counting-process-mode) url)
  (declare (ignore url))
  (incf (run-count mode)))

(defmethod nyxt/mode/process:firing-condition ((mode counting-process-mode) url)
  (declare (ignore url))
  (if (and (stop-after mode)
           (= (run-count mode) (stop-after mode)))
      :return
      t))

(define-class signaling-process-mode (nyxt/mode/process:process-mode)
  ((ran (lpara:promise))))

(defmethod nyxt/mode/process:process-runs-p ((mode signaling-process-mode))
  t)

(defmethod nyxt/mode/process:action ((mode signaling-process-mode) url)
  (declare (ignore url))
  (lpara:fulfill (ran mode) t))

(define-class idle-process-mode (nyxt/mode/process:process-mode)
  ())

(defmethod nyxt/mode/process:process-runs-p ((mode idle-process-mode))
  t)

(define-class cleanup-process-mode (nyxt/mode/process:process-mode)
  ((cleaned nil)))

(defmethod nyxt/mode/process:cleanup ((mode cleanup-process-mode) url)
  (declare (ignore url))
  (setf (cleaned mode) t))

(define-test toggle-process-mode ()
  (let ((buffer (make-instance 'modable-buffer)))
    (assert-true (enable-modes* 'nyxt/mode/process:process-mode buffer))
    (assert-true (disable-modes* 'nyxt/mode/process:process-mode buffer))))

(define-test run-action-ad-eternum ()
  ;; Runs twice to ensure that mode instances which have not been garbage
  ;; collected still behave as intended.
  (dotimes (_ 2)
    (let ((mode (make-instance 'signaling-process-mode
                               :buffer (make-instance 'modable-buffer)
                               :path-url (quri:uri "test"))))
      (enable mode)
      ;; Wait for the action to run for a maximum of 2 seconds.
      (loop repeat 20
            until (lpara:fulfilledp (ran mode))
            do (sleep 0.1))
      (disable mode)
      (assert-true (lpara:force (ran mode))))))

(define-test null-action ()
  (let ((mode (make-instance 'nyxt/mode/process:process-mode
                             :buffer (make-instance 'modable-buffer)
                             :path-url (quri:uri "test"))))
    (enable mode)
    (assert-true (null (nyxt/mode/process::thread mode)))
    (disable mode)))

(define-test firing-condition ()
  (let* ((repeat-action-count (random 10))
         (mode (make-instance 'counting-process-mode
                              :buffer (make-instance 'modable-buffer)
                              :path-url (quri:uri "test")
                              :stop-after repeat-action-count)))
    (enable mode)
    (bt:join-thread (nyxt/mode/process::thread mode))
    (disable mode)
    (assert-eq repeat-action-count
               (run-count mode))))

(define-test cleanup ()
  (let ((mode (make-instance 'cleanup-process-mode
                             :buffer (make-instance 'modable-buffer)
                             :path-url (quri:uri "test"))))
    (nyxt/mode/process::call-cleanup mode)
    (assert-true (cleaned mode))))

(define-test thread-handling ()
  (let ((mode (make-instance 'idle-process-mode
                             :buffer (make-instance 'modable-buffer)
                             :path-url (quri:uri "test"))))
    ;; Ensure that re-enabling the mode doesn't overwrite an alive thread.
    (assert-eq (nyxt/mode/process::thread (enable mode))
               (nyxt/mode/process::thread (enable mode)))
    (disable mode)))
