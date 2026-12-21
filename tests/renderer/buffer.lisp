;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt/tests/renderer)

(define-test load-nyxt-new ()
  (let ((ready-channel (nyxt::make-channel 1)))
    (nyxt:start :no-config t
                :no-auto-config t
                :socket "/tmp/nyxt-test.socket")
    (let ((buffer (nyxt:make-buffer-focus :url "nyxt:new")))
      (hooks:once-on (nyxt:buffer-loaded-hook buffer) (loaded)
        (lparallel.queue:push-queue t ready-channel))
      (lparallel.queue:pop-queue ready-channel)
      (assert-true (nyxt:internal-url-p (nyxt:url buffer))))
    (nyxt:quit)))

(define-test pdfjs-download-filename-is-recovered ()
  "PDF.js always suggests \"document.pdf\"; recover the name from the URL."
  (flet ((fix (name url)
           (nyxt/renderer/gtk::maybe-fix-pdfjs-filename name (quri:uri url))))
    (assert-string=
     "paper.pdf" (fix "document.pdf" "https://example.com/paper.pdf"))
    (assert-string= "my paper.pdf"
                    (fix "document.pdf" "https://example.com/my%20paper.pdf"))
    ;; No PDF suffix in the URL: fall back to the page title.
    (assert-string= "Annual Report.pdf"
                    (nyxt/renderer/gtk::maybe-fix-pdfjs-filename
                     "document.pdf"
                     (quri:uri "https://example.com/download?id=1")
                     "Annual Report"))
    ;; Unsafe characters in the fallback are neutralized.
    (assert-string= "A B C.pdf"
                    (nyxt/renderer/gtk::maybe-fix-pdfjs-filename
                     "document.pdf"
                     (quri:uri "https://example.com/download?id=1")
                     "A/B:C"))
    ;; No usable fallback: keep the suggested name.
    (assert-string= "document.pdf"
                    (fix "document.pdf" "https://example.com/download?id=1"))
    (assert-string= "document.pdf"
                    (nyxt/renderer/gtk::maybe-fix-pdfjs-filename
                     "document.pdf"
                     (quri:uri "https://example.com/download?id=1")
                     "   "))
    ;; Windows reserved device names are prefixed.
    (assert-string= "_CON.pdf"
                    (nyxt/renderer/gtk::maybe-fix-pdfjs-filename
                     "document.pdf"
                     (quri:uri "https://example.com/download?id=1")
                     "CON"))
    ;; Trailing dots and spaces are removed.
    (assert-string= "Report.pdf"
                    (nyxt/renderer/gtk::maybe-fix-pdfjs-filename
                     "document.pdf"
                     (quri:uri "https://example.com/download?id=1")
                     "Report. "))
    ;; Non-suspicious names are left alone.
    (assert-string=
     "other.txt" (fix "other.txt" "https://example.com/paper.pdf"))))

(define-test reload-fires-buffer-loaded-hook ()
  (let ((ready-channel (nyxt::make-channel 1)))
    (nyxt:start :no-config t
                :no-auto-config t
                :socket "/tmp/nyxt-test.socket")
    (let ((buffer (nyxt:make-buffer-focus :url "nyxt:new")))
      (hooks:once-on (nyxt:buffer-loaded-hook buffer) (loaded)
        (lparallel.queue:push-queue t ready-channel))
      (lparallel.queue:pop-queue ready-channel)
      (let ((reloaded-channel (nyxt::make-channel 1)))
        (hooks:once-on (nyxt:buffer-loaded-hook buffer) (loaded)
          (lparallel.queue:push-queue t reloaded-channel))
        (nyxt:reload-current-buffer buffer)
        (assert-true (lparallel.queue:try-pop-queue reloaded-channel :timeout 5))))
    (nyxt:quit)))
