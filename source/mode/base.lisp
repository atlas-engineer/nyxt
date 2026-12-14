;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(in-package :nyxt)

(define-mode base-mode ()
  "Bind general-purpose commands defined by `define-command'.
This mode is a good candidate to be passed to `make-buffer'."
  ((visible-in-status-p nil)
   (keyscheme-map
    (define-keyscheme-map "base-mode" ()
      keyscheme:default
      (list
       "C-l" 'set-url
       "M-l" 'set-url-new-buffer
       "C-r" 'reload-current-buffer
       "M-r" 'reload-buffers
       "C-shift-tab" 'switch-buffer-previous
       "C-tab" 'switch-buffer-next
       "C-T" 'reopen-buffer
       "C-t" 'make-buffer-focus
       "M-o" 'toggle-prompt-buffer-focus
       "shift-left" 'focus-buffer-left
       "shift-right" 'focus-buffer-right
       "shift-up" 'focus-buffer-up
       "shift-down" 'focus-buffer-down
       "C-M-space" 'flash-focused-buffer
       "f1 r" 'manual
       "f1 t" 'tutorial
       "f1 a" 'describe-any
       "f1 b" 'describe-bindings
       "f1 C" 'describe-class
       "f1 c" 'describe-command
       "f1 f" 'describe-function
       "f1 k" 'describe-key
       "f1 p" 'describe-package
       "f1 s" 'describe-slot
       "f1 v" 'describe-variable
       "f11" 'toggle-fullscreen
       "f10" 'toggle-toolbars
       "C-Y" 'nyxt/mode/download:list-downloads
       "C-space" 'execute-command
       "C-P b" 'nyxt/mode/buffer-listing:add-buffer-listing-panel
       "C-P h" 'nyxt/mode/history:add-history-panel
       "C-P H" 'nyxt/mode/history:add-buffer-history-panel
       "C-P m" (read-from-string "nyxt/mode/bookmark:add-bookmark-panel")
       "C-P p" (read-from-string "nyxt/mode/minimap:add-minimap-panel")
       "C-P o" 'nyxt/mode/document:add-outline-panel
       "C-P a" (read-from-string "nyxt/mode/annotate:add-annotation-panel"))
      keyscheme:cua
      (list
       "f5" 'reload-current-buffer
       "C-/" 'reopen-buffer
       "C-[" 'switch-buffer-previous
       "C-]" 'switch-buffer-next
       "C-pagedown" 'switch-buffer-next
       "M-down" 'switch-buffer
       "C-`" 'switch-buffer-last
       "C-pageup" 'switch-buffer-previous
       "C-w" 'delete-current-buffer
       "M-t" 'nyxt/mode/terminal:terminal
       "C-n" 'make-window
       "C-W" 'delete-current-window
       "M-w" 'delete-window
       "M-c l" 'copy-url
       "M-c t" 'copy-title
       "C-O" 'load-file
       "C-o" 'nyxt/mode/file-manager:open-file
       "C-q" 'quit)
      #+darwin keyscheme:cua
      #+darwin
      (list
       "S-," 'common-settings
       "S-l" 'set-url
       "S-n" 'make-window
       "S-o" 'nyxt/mode/file-manager:open-file
       "S-O" 'load-file
       "S-q" 'quit
       "S-r" 'reload-current-buffer
       "S-t" 'make-buffer-focus
       "S-T" 'reopen-buffer
       "S-w" 'delete-current-buffer
       "S-W" 'delete-current-window
       "S-Y" 'nyxt/mode/download:list-downloads
       "S-{" 'switch-buffer-previous
       "S-}" 'switch-buffer-next
       "S-M-left" 'switch-buffer-previous
       "S-M-right" 'switch-buffer-next
       "S-P b" 'nyxt/mode/buffer-listing:add-buffer-listing-panel
       "S-P h" 'nyxt/mode/history:add-history-panel
       "S-P H" 'nyxt/mode/history:add-buffer-history-panel
       "S-P m" (read-from-string "nyxt/mode/bookmark:add-bookmark-panel")
       "S-P p" (read-from-string "nyxt/mode/minimap:add-minimap-panel")
       "S-P o" 'nyxt/mode/document:add-outline-panel
       "S-P a" (read-from-string "nyxt/mode/annotate:add-annotation-panel"))
      keyscheme:emacs
      (list
       "C-x left" 'switch-buffer-previous
       "C-x C-left" 'switch-buffer-previous
       "C-x right" 'switch-buffer-next
       "C-x C-right" 'switch-buffer-next
       "M-p" 'switch-buffer-previous
       "M-n" 'switch-buffer-next
       "C-x o" 'toggle-prompt-buffer-focus
       "C-x b" 'switch-buffer
       "C-x k" 'delete-buffer
       "C-x C-k" 'delete-current-buffer
       "C-x C-b" 'nyxt/mode/buffer-listing::list-buffers
       "C-x t" 'nyxt/mode/terminal:terminal
       "C-M-l" 'copy-url
       "C-M-t" 'copy-title
       "C-h t" 'tutorial
       "C-h r" 'manual
       "C-h a" 'describe-any
       "C-h b" 'describe-bindings
       "C-h C" 'describe-class
       "C-h c" 'describe-command
       "C-h f" 'describe-function
       "C-h k" 'describe-key
       "C-h p" 'describe-package
       "C-h s" 'describe-slot
       "C-h v" 'describe-variable
       "C-d" 'nyxt/mode/download:list-downloads
       "C-x 5 2" 'make-window
       "C-x 5 0" 'delete-current-window
       "C-x 5 1" 'delete-window
       "C-x C-f" 'nyxt/mode/file-manager:open-file
       "M-x" 'execute-command
       "C-x 4 b" 'nyxt/mode/buffer-listing:add-buffer-listing-panel
       "C-x 4 h" 'nyxt/mode/history:add-history-panel
       "C-x 4 H" 'nyxt/mode/history:add-buffer-history-panel
       "C-x 4 m" (read-from-string "nyxt/mode/bookmark:add-bookmark-panel")
       "C-x 4 p" (read-from-string "nyxt/mode/minimap:add-minimap-panel")
       "C-x 4 o" 'nyxt/mode/document:add-outline-panel
       "C-x 4 a" (read-from-string "nyxt/mode/annotate:add-annotation-panel")
       "M-1" (read-from-string "nyxt/mode/repeat:repeat-key")
       "M-2" (read-from-string "nyxt/mode/repeat:repeat-key")
       "M-3" (read-from-string "nyxt/mode/repeat:repeat-key")
       "M-4" (read-from-string "nyxt/mode/repeat:repeat-key")
       "M-5" (read-from-string "nyxt/mode/repeat:repeat-key")
       "M-6" (read-from-string "nyxt/mode/repeat:repeat-key")
       "M-7" (read-from-string "nyxt/mode/repeat:repeat-key")
       "M-8" (read-from-string "nyxt/mode/repeat:repeat-key")
       "M-9" (read-from-string "nyxt/mode/repeat:repeat-key")
       "C-x C-c" 'quit)
      keyscheme:vi-normal
      (list
       "o" 'set-url
       "O" 'set-url-new-buffer
       "R" 'reload-current-buffer
       "r" 'reload-buffers
       "u" 'reopen-buffer
       "g b" 'switch-buffer
       "[" 'switch-buffer-previous
       "]" 'switch-buffer-next
       "d" 'delete-buffer
       "D" 'delete-current-buffer
       "B" 'make-buffer-focus
       "T" 'nyxt/mode/terminal:terminal
       "W" 'make-window
       "C-w C-w" 'make-window
       "C-w q" 'delete-current-window
       "C-w C-q" 'delete-window
       "y u" 'copy-url
       "y t" 'copy-title
       ":" 'execute-command
       "g p b" 'nyxt/mode/buffer-listing:add-buffer-listing-panel
       "g p h" 'nyxt/mode/history:add-history-panel
       "g p H" 'nyxt/mode/history:add-buffer-history-panel
       "g p m" (read-from-string "nyxt/mode/bookmark:add-bookmark-panel")
       "g p p" (read-from-string "nyxt/mode/minimap:add-minimap-panel")
       "g p o" 'nyxt/mode/document:add-outline-panel
       "g p a" (read-from-string "nyxt/mode/annotate:add-annotation-panel")
       "1" (read-from-string "nyxt/mode/repeat:repeat-key")
       "2" (read-from-string "nyxt/mode/repeat:repeat-key")
       "3" (read-from-string "nyxt/mode/repeat:repeat-key")
       "4" (read-from-string "nyxt/mode/repeat:repeat-key")
       "5" (read-from-string "nyxt/mode/repeat:repeat-key")
       "6" (read-from-string "nyxt/mode/repeat:repeat-key")
       "7" (read-from-string "nyxt/mode/repeat:repeat-key")
       "8" (read-from-string "nyxt/mode/repeat:repeat-key")
       "9" (read-from-string "nyxt/mode/repeat:repeat-key")
       "Z Z" 'quit)
      keyscheme:vi-insert
      (list
       "C-P b" 'nyxt/mode/buffer-listing:add-buffer-listing-panel
       "C-P h" 'nyxt/mode/history:add-history-panel
       "C-P H" 'nyxt/mode/history:add-buffer-history-panel
       "C-P m" (read-from-string "nyxt/mode/bookmark:add-bookmark-panel")
       "C-P p" (read-from-string "nyxt/mode/minimap:add-minimap-panel")
       "C-P o" 'nyxt/mode/document:add-outline-panel
       "C-P a" (read-from-string "nyxt/mode/annotate:add-annotation-panel")))))
  (:toggler-command-p nil))
