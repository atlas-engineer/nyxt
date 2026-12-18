;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package nyxt/benchmarks)

(export-always 'measure-score-suggestion-docstring)
(defun measure-score-suggestion-docstring (&key (samples 100))
  "Measure the time needed to match against all Nyxt command docstrings.
Inputs are random character sequences taken from the docstrings.
SAMPLES is the number of repetitions timed by `with-timing'."
  (let* ((suggestions (loop for command in nyxt::*command-list*
                            unless (uiop:emptyp (documentation command 'function))
                              collect (documentation command 'function)))
         (inverse-probability 3)
         (inputs (mapcar (lambda (suggestion)
                           (remove-if (lambda (c)
                                        (declare (ignore c))
                                        (> (random inverse-probability) 0))
                                      suggestion))
                         suggestions))
         (sum 0.0))
    (with-timing (samples)
      (dolist (input inputs)
        (dolist (suggestion suggestions)
          (incf sum (prompter::score-suggestion-string input suggestion)))))
    sum))
