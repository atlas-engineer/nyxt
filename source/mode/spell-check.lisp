;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(nyxt:define-package :nyxt/mode/spell-check
  (:documentation "Package for `spell-check-mode' to spell-check text in buffers.

It leverages `enchant' under the hood."))
(in-package :nyxt/mode/spell-check)

(define-mode spell-check-mode ()
  "Enable spell checking of various text sources.
The mode's commands check words with Enchant; enabling the mode also
turns on the renderer's own spell-checking (the red squiggles) where
the engine exposes that setting (GTK; on CEF it is a no-op)."
  ((visible-in-status-p nil)
   (spell-check-language
    "en_US"
    :documentation "Spell check language used by Nyxt.
For a list of more languages available, see `spell-check-list-languages'.")
   (keyscheme-map
    (define-keyscheme-map "spell-check-mode" ()
      keyscheme:cua
      (list
       "f7" 'spell-check-word)
      keyscheme:emacs
      (list
       "M-$" 'spell-check-word)
      keyscheme:vi-normal
      (list
       "z =" 'spell-check-word)))))

;; NOTE: `spell-check-mode' is deliberately not in anyone's default
;; modes. It used to be forced onto all document buffers at load time,
;; which made it impossible to switch off for good (issue #3662).
;; Enable it explicitly in your configuration if you want it.

(defmethod enable ((mode spell-check-mode) &key)
  ;; The red squiggles come from the renderer, not from this mode's own
  ;; commands; tie them to the mode where the engine allows it (GTK).
  (setf (ffi-buffer-spell-checking-enabled-p (buffer mode)) t))

(defmethod disable ((mode spell-check-mode) &key)
  (setf (ffi-buffer-spell-checking-enabled-p (buffer mode)) nil))

(defmacro with-spell-check ((variable buffer) &body body)
  (alex:with-gensyms (mode)
    `(let ((,mode (find-mode ,buffer 'spell-check-mode)))
       (enchant:with-dict (,variable (if ,mode
                                         (spell-check-language ,mode)
                                         "en_US"))
         ,@body))))

(defun spell-dict-check-p (buffer word)
  "Spell check `word' and return if correct or not."
  (with-spell-check (lang buffer)
    (enchant:dict-check lang word)))

(define-command spell-check-word (buffer &key (word nil word-supplied-p))
  "Spell check a word."
  (let ((word (or (and word-supplied-p word)
                  (prompt1
                   :prompt "Spell check word"
                   :sources 'prompter:raw-source))))
    (if (spell-dict-check-p buffer word)
        (echo "~s is spelled correctly." word)
        (echo "~s is NOT correctly spelled." word))))

(define-command spell-check-highlighted-word (buffer)
  "Spell check a highlighted word. If a word is incorrectly spelled,
pull up a prompt of suggestions."
  (let ((word (ffi-buffer-copy buffer)))
    (if (str:blankp word)
        (echo "No word highlighted to spell check!")
        (spell-check-prompt buffer word))))

(defun spell-check-prompt (buffer word)
  "Spell check `word', if incorrectly spelled, prompt the user with
suggestions."
  (if (spell-dict-check-p buffer word)
      (echo "Word ~s spelled correctly." word)
      (progn
        (echo "Word ~s spelled incorrectly." word)
        (spell-check-suggest-word buffer :word word))))

(define-command spell-check-word-at-cursor (buffer)
  "Spell check the word at the cursor."
  (nyxt/mode/input-edit:with-input-area (buffer contents cursor-pos)
    (nyxt/mode/input-edit:with-text-buffer (text-buffer cursor contents cursor-pos)
      (spell-check-prompt buffer (text-buffer::word-at-cursor cursor)))))

(define-command spell-check-suggest-word (buffer &key word)
  "Suggest a spelling for a given word."
  (let ((selected-word (prompt1
                        :prompt "Suggest spelling (3+ characters)"
                        :input word
                        :sources (make-instance 'enchant-source :buffer buffer))))
    (copy-to-clipboard selected-word)
    (echo "Word saved to clipboard.")))

(define-class enchant-source (prompter:source)
  ((case-sensitive-p nil)
   (buffer nil :type (maybe buffer))
   (prompter:name "Enchant")
   (prompter:filter nil)
   (prompter:filter-preprocessor
    (lambda (preprocessed-suggestions source input)
      (declare (ignore preprocessed-suggestions))
      (when (> (length input) 2)
        (with-spell-check (lang (buffer source))
          (enchant:dict-suggest lang input)))))))

(define-command spell-check-list-languages ()
  "List all languages supported on your machine."
  (echo "Supported languages: ~s"
        (mapcar #'first (enchant:with-broker bkr
                          (enchant:broker-list-dicts bkr)))))

(defun spell-check-and-suggest (buffer word)
  "Only suggest if `word' is incorrect."
  (with-spell-check (lang buffer)
    (let ((result (enchant:dict-check lang word)))
      (or result
          (enchant:dict-suggest lang word)))))
