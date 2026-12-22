;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(nyxt:define-package :nyxt/mode/terminal
  (:documentation "Package for `terminal-mode' and `terminal-copy-mode'.
The mode runs a shell on a pseudoterminal and emulates it with libghostty-vt.
A WebGL page draws the viewport. The buffer title is the title the program
sets, or the foreground program's name. Keys go to the terminal. C-M-z runs
`toggle-terminal-keys'."))
(in-package :nyxt/mode/terminal)

;;; Terminal and copy modes

(defparameter *default-font-size* 14
  "Terminal face size in CSS pixels.")

(defun terminal-bindings ()
  "Return the bindings for `terminal-mode'."
  (list
   "C-M-z" 'toggle-terminal-keys
   "C-shift-x" 'terminal-copy-mode
   "C-shift-c" 'copy
   "C-v" 'paste
   "C-shift-v" 'paste
   "C-+" 'increase-font-size
   "C-=" 'increase-font-size
   "C-hyphen" 'decrease-font-size
   "C-0" 'reset-font-size))

(define-mode terminal-mode ()
  "A terminal in the buffer.
The shell runs on a pseudoterminal in this process. Output is emulated with
libghostty-vt and drawn on a WebGL grid.
The buffer title is the title the program sets. While another program is in the
foreground, the title is that program's name.
Drag to copy text to the system clipboard. Hold Shift while dragging when
an application handles the mouse. C-Shift-c copies the selection again.
C-Shift-x toggles `terminal-copy-mode' for keyboard selection in scrollback.
Outside copy mode, keys go to the terminal. C-v and C-Shift-v paste the clipboard.
C-+ and C-= increase the font size, C-- decreases it, and C-0 restores it.
C-M-z runs `toggle-terminal-keys', which gives the keys to Nyxt instead. The
same binding sends them back."
  ((keyscheme-map
    (define-keyscheme-map "terminal-mode" ()
      keyscheme:default (terminal-bindings)
      keyscheme:vi-insert (terminal-bindings)))
   (font-size
    *default-font-size*
    :documentation "Face size in CSS pixels.
C-+ and C-= increase it, C-- decreases it, and C-0 restores the size from when
the mode was enabled.")
   (font-size-default
    nil
    :type (or null integer)
    :export nil
    :documentation "Size `reset-font-size' restores.")
   (program
    nil
    :type (or null string)
    :documentation "Program run in the terminal.
When NIL, the SHELL environment variable is used, or /bin/sh. The program is
started with -i.")
   (keys-to-terminal-p
    t
    :documentation "When non-nil, keys are delivered to the terminal.
When NIL, Nyxt keybindings handle them. `toggle-terminal-keys' switches this.")
   (pty nil :export nil :documentation "The pseudoterminal for this buffer.")
   (screen nil :export nil :documentation "The libghostty terminal.")
   (render-state nil :export nil :documentation "The viewport snapshot.")
   (row-iterator nil :export nil :documentation "Row cursor for the snapshot.")
   (row-cells nil :export nil :documentation "Cell cursor for one row.")
   (key-encoder nil :export nil :documentation "Keyboard encoder for this terminal.")
   (key-event nil :export nil :documentation "Reused key event.")
   (mouse-encoder nil :export nil :documentation "Mouse encoder for this terminal.")
   (mouse-event nil :export nil :documentation "Reused mouse event.")
   (mouse-tracking 0 :export nil :documentation "Mouse mode sent in the last frame.")
   (active-copy-mode
    nil
    :export nil
    :documentation "The `terminal-copy-mode' holding the viewport, or NIL for live output.")
   (lock (bt:make-lock "terminal-vt") :export nil :documentation "Serializes emulator access.")
   (frame-thread nil :export nil :documentation "Thread that publishes viewports.")
   (frame-cond
    (bt:make-condition-variable :name "terminal-frame")
    :export nil
    :documentation "Wakes the frame thread when the emulator changes.")
   (frame-request
    nil
    :type (member nil :update :full)
    :export nil
    :documentation "Pending redraw. A full frame supersedes incremental updates.")
   (running-p nil :type boolean :export nil :documentation "Whether the frame thread should run.")
   (page-ready-p nil :type boolean :export nil :documentation "Whether WebGL is ready.")
   (columns 80 :export nil :documentation "Viewport width in cells.")
   (rows 24 :export nil :documentation "Viewport height in cells.")
   (frame-octets nil :export nil :documentation "Reusable frame storage.")
   (last-cursor nil :export nil :documentation "Last live cursor column, row and visibility.")
   (foreground-name nil :export nil :documentation "Last foreground program.")
   (title-from-program-p nil :type boolean :export nil :documentation "Program supplied a title.")
   (last-program-title "" :export nil :documentation "Last title read from the emulator.")
   (delete-handler nil :export nil :documentation "Close the shell on buffer deletion.")
   (exit-handler nil :export nil :documentation "Close the shell when Nyxt quits."))
  (:toggler-command-p nil))

(defun terminal-copy-bindings (&rest extra-bindings)
  "Give every keyscheme the same direct bindings plus its own EXTRA-BINDINGS."
  (append
   (loop for (command . keys) in
         '((copy-cursor-left "left" "h" "C-b")
           (copy-cursor-right "right" "l" "C-f")
           (copy-cursor-up "up" "k" "C-p")
           (copy-cursor-down "down" "j" "C-n")
           (copy-cursor-home "home" "0" "C-a")
           (copy-cursor-end "end" "$" "C-e")
           (copy-backward-word "M-b")
           (copy-forward-word "M-f")
           (copy-page-up "pageup" "M-v")
           (copy-page-down "pagedown" "C-v")
           (copy-first-row "C-home" "g" "M-<")
           (copy-last-row "C-end" "G")
           (copy-scrollback-end "M->")
           (select-left "shift-left")
           (select-right "shift-right")
           (select-up "shift-up")
           (select-down "shift-down")
           (select-to-line-beginning "shift-home")
           (select-to-line-end "shift-end")
           (select-to-first-row "C-shift-home")
           (select-to-last-row "C-shift-end")
           (select-page-up "shift-pageup")
           (select-page-down "shift-pagedown")
           (toggle-copy-mark "space" "v" "C-space" "C-@")
           (copy-marked-text "return" "C-c" "C-shift-c" "y" "M-w")
           (cancel-copy "escape" "q" "C-g"))
         append (loop for key in keys collect key collect command))
   extra-bindings))

(define-mode terminal-copy-mode ()
  "Select and copy terminal text with the keyboard.
C-Shift-x toggles this mode in a `terminal-mode' buffer. The program keeps
running while you browse its output. Move with arrows or h/j/k/l, Home,
End, Page Up and Page Down. g and G jump to the first and last rows.
Space or v toggles the mark. Shift with an arrow key starts a selection.
Enter or y copies the selection, or the current row without a mark.
Escape or q cancels. Copying and cancelling both return to the live terminal.

Emacs bindings: C-b/C-f move by character, M-b/M-f by word, C-p/C-n by row,
C-a/C-e to line ends, M-v/C-v by page, and M-</M-> to the start and end of
scrollback. C-Space toggles the mark, M-w copies, C-g cancels."
  ((keyscheme-map
    ;; nkeymaps checks every mode's direct bindings before any inherited ones.
    (define-keyscheme-map "terminal-copy-mode" ()
      keyscheme:default (terminal-copy-bindings)
      keyscheme:cua (terminal-copy-bindings "C-left" 'copy-backward-word
                                            "C-right" 'copy-forward-word)
      keyscheme:emacs (terminal-copy-bindings)
      keyscheme:vi-normal (terminal-copy-bindings "b" 'copy-backward-word
                                                  "e" 'copy-forward-word)
      keyscheme:vi-insert (terminal-copy-bindings)))
   (source-terminal nil :type (or null terminal-mode) :export nil
                    :documentation "The terminal whose viewport this mode holds while enabled.")
   (copy-cursor 0 :export nil :documentation "Cell counted from the top of scrollback.")
   (copy-anchor nil :type (or null integer) :export nil
                :documentation "Marked cell in the same coordinates as `copy-cursor'.")
   (copy-top 0 :export nil :documentation "First visible scrollback row.")))

;;; Emulator

(defun ensure-library ()
  "Load only Nyxt's bundled libghostty-vt, built by .github/libghostty.sh."
  (let* ((appdir (uiop:getenvp "APPDIR"))
         (directory
           (cond
             (appdir (merge-pathnames "usr/lib/" (uiop:ensure-directory-pathname appdir)))
             ((uiop:getenvp "FLATPAK_ID") #p"/app/lib/")
             #+(and darwin sbcl)
             ((search "/Contents/MacOS/" (namestring sb-ext:*runtime-pathname*))
              (uiop:pathname-directory-pathname sb-ext:*runtime-pathname*))
             (t (asdf:system-relative-pathname :nyxt "build/libghostty/lib/"))))
         (library (merge-pathnames #+darwin "libghostty-vt.1.dylib"
                                   #-darwin "libghostty-vt.so.1" directory)))
    (cl-libghostty:load-library (uiop:native-namestring (truename library)))))

(defun css-color-rgb (color)
  "Return the RGB components of black, white, #rgb or #rrggbb."
  (let ((text (string-trim '(#\Space #\Tab) (or color ""))))
    (cond
      ((string-equal text "black") '(0 0 0))
      ((string-equal text "white") '(255 255 255))
      ((and (member (length text) '(4 7)) (char= (char text 0) #\#)
            (loop for i from 1 below (length text) always (digit-char-p (char text i) 16)))
       (loop with step = (if (= (length text) 4) 1 2)
             for i from 1 below (length text) by step
             collect (* (if (= step 1) 17 1)
                        (parse-integer text :start i :end (+ i step) :radix 16)))))))

(defun theme-color-rgb (reader &optional fallback)
  "Return the red, green, and blue of the theme color READER, or FALLBACK."
  (let ((theme (and *browser* (theme *browser*))))
    (or (and theme (css-color-rgb (funcall reader theme)))
        fallback)))

(defmethod shell-program ((mode terminal-mode))
  (or (unless (str:emptyp (program mode)) (program mode))
      (uiop:getenvp "SHELL") "/bin/sh"))

(defun terminal-title (text)
  "Return TEXT as a buffer title.
A blank TEXT names the terminal itself."
  (let ((title (string-trim '(#\space #\tab #\newline #\return)
                            (or text ""))))
    (if (plusp (length title))
        title
        "*Terminal*")))

(defmethod note-screen-title ((mode terminal-mode))
  "Prefer a new program title over the name of the foreground process."
  (let* ((buffer (buffer mode))
         (text (cl-libghostty:terminal-title (screen mode)))
         (name (when (pty mode)
                 (handler-case (terminal:foreground-name (pty mode))
                   (error (condition)
                     (log:debug "Terminal foreground name unavailable: ~a" condition))))))
    (when (and name (not (equal name (foreground-name mode))))
      (setf (foreground-name mode) name
            (title-from-program-p mode) nil))
    (cond
      ((and (plusp (length text)) (not (equal text (last-program-title mode))))
       (setf (last-program-title mode) text
             (title-from-program-p mode) t
             (title buffer) (terminal-title text)))
      ((and name (not (title-from-program-p mode))
            (not (string= name (file-namestring (shell-program mode))))
            (not (string= name (title buffer))))
       (setf (title buffer) name)))))

(defun cell-flags (cells)
  "Return the style flags of CELLS, or 0 when the cell is unstyled."
  (if (cl-libghostty:cell-styled-p cells)
      (cl-libghostty:cell-style-flags cells)
      0))

;;; Viewport frames

;; Both modes use a 16-byte header followed by 12-byte cells. Partial frames
;; prefix each changed row with its viewport index and two padding bytes.
(defconstant +header-size+ 16)
(defconstant +cell-size+ 12)

(declaim (inline put-u16 put-u32 write-rgb))

(defun put-u16 (octets index value)
  (setf (aref octets index) (logand value #xff)
        (aref octets (1+ index)) (logand (ash value -8) #xff)))

(defun put-u32 (octets index value)
  (put-u16 octets index value)
  (put-u16 octets (+ index 2) (ash value -16)))

(defun write-rgb (octets offset color)
  (setf (aref octets offset) (first color)
        (aref octets (+ offset 1)) (second color)
        (aref octets (+ offset 2)) (third color)))

(defmethod pack-row ((mode terminal-mode) octets offset cursor-x foreground background cursor-color)
  "Pack the current row as codepoint, foreground RGB, flags, background RGB and padding."
  (let ((cells (cl-libghostty:row-cells-load (row-iterator mode) (row-cells mode)))
        (previous 32))
    (dotimes (x (columns mode))
      (cl-libghostty:cell-select cells x)
      (let* ((width (cl-libghostty:cell-width cells))
             (flags (cell-flags cells))
             (fore (or (cl-libghostty:cell-foreground cells) foreground))
             (back (or (cl-libghostty:cell-background cells) background))
             (code (cond
                     ((logtest flags cl-libghostty:+style-invisible+) 32)
                     ((eq width :spacer-tail) previous)
                     ((eq width :spacer-head) 32)
                     (t (let ((text (cl-libghostty:cell-text cells)))
                          (if (plusp (length text)) (char-code (char text 0)) 32))))))
        (when (logtest flags cl-libghostty:+style-inverse+)
          (rotatef fore back))
        (when (eql x cursor-x)
          (setf fore background back cursor-color))
        (put-u32 octets offset code)
        (write-rgb octets (+ offset 4) fore)
        (write-rgb octets (+ offset 8) back)
        (setf (aref octets (+ offset 7))
              (logior (if (logtest flags cl-libghostty:+style-underline-mask+) 1 0)
                      (if (logtest flags cl-libghostty:+style-bold+) 2 0)
                      (case width (:wide 4) (:spacer-tail 8) (otherwise 0)))
              previous code)
        (incf offset +cell-size+)))))

(defmethod write-frame-header ((mode terminal-mode) octets cursor tracking)
  "The live cursor and mouse fields hold viewport-relative cell indices in copy mode."
  (put-u16 octets 0 (columns mode))
  (put-u16 octets 2 (rows mode))
  (if-let ((copy (active-copy-mode mode)))
    (let ((base (* (columns mode) (copy-top copy)))
          (last-cell (1- (* (columns mode) (rows mode)))))
      (put-u32 octets 4 (- (copy-cursor copy) base))
      (setf (aref octets 8) 2)
      (put-u32 octets 12 (if (copy-anchor copy)
                             (alex:clamp (- (copy-anchor copy) base) 0 last-cell)
                             -1)))
    (destructuring-bind (x y visible-p) cursor
      (put-u16 octets 4 (or x #xffff))
      (put-u16 octets 6 (or y #xffff))
      (setf (aref octets 8) (if visible-p 1 0))
      (put-u16 octets 12 tracking))))

(defmethod pack-frame ((mode terminal-mode) changed-rows &optional cursor tracking)
  "Pack :FULL, a list of rows, or NIL for a cursor-only frame. Return the byte count."
  (let* ((full-p (eq changed-rows :full))
         (stride (* (columns mode) +cell-size+))
         (needed (+ +header-size+
                    (if full-p (* (rows mode) stride) (* (length changed-rows) (+ stride 4)))))
         (octets (frame-octets mode))
         (written 0)
         (offset +header-size+))
    (when (< (length octets) needed)
      (setf octets (make-array needed :element-type '(unsigned-byte 8) :initial-element 0)
            (frame-octets mode) octets))
    (fill octets 0 :end +header-size+)
    (write-frame-header mode octets cursor tracking)
    (when changed-rows
      (let* ((state (render-state mode))
             (iterator (cl-libghostty:row-iterator-load state (row-iterator mode)))
             (foreground (or (cl-libghostty:render-foreground state) '(255 255 255)))
             (background (or (cl-libghostty:render-background state) '(0 0 0)))
             (cursor-color (theme-color-rgb #'theme:action-color '(55 168 228))))
        (loop while (cl-libghostty:row-next iterator)
              for y = (cl-libghostty:row-viewport-y iterator)
              when (and (<= 0 y (1- (rows mode))) (or full-p (member y changed-rows)))
                do (unless full-p
                     (put-u16 octets offset y)
                     (incf offset 4)
                     (incf written))
                   (pack-row mode octets (if full-p (+ +header-size+ (* y stride)) offset)
                             (and (third cursor) (eql y (second cursor)) (first cursor))
                             foreground background cursor-color)
                   (incf offset stride))))
    (unless full-p
      (setf (aref octets 9) 1)
      (put-u16 octets 10 written))
    (if full-p needed offset)))

(defmethod changed-rows ((mode terminal-mode) cursor)
  "Include both cursor rows: moving the block cursor need not dirty any cells."
  (let* ((iterator (cl-libghostty:row-iterator-load (render-state mode) (row-iterator mode)))
         (rows (loop for y = (cl-libghostty:row-next-dirty iterator) while y collect y)))
    (unless (equal cursor (last-cursor mode))
      (dolist (position (list (last-cursor mode) cursor))
        (when (and (third position) (second position))
          (pushnew (second position) rows))))
    (if (> (length rows) (max 1 (floor (rows mode) 2))) :full rows)))

(defmethod prepare-frame ((mode terminal-mode) request)
  "Snapshot live output, or keep the snapshot fixed while browsing scrollback."
  (if (active-copy-mode mode)
      (pack-frame mode (when (eq request :full) :full))
      (let* ((state (render-state mode))
             (dirty (cl-libghostty:render-state-update state (screen mode)))
             (cursor (multiple-value-list (cl-libghostty:render-cursor state)))
             (tracking (cl-libghostty:mouse-tracking-mode (screen mode)))
             (full-p (or (eq request :full) (eq dirty :full))))
        (when (or full-p (eq dirty :partial)
                  (/= tracking (mouse-tracking mode))
                  (not (equal cursor (last-cursor mode))))
          (prog1 (pack-frame mode (if full-p :full (changed-rows mode cursor)) cursor tracking)
            (cl-libghostty:render-state-clean state)
            (setf (last-cursor mode) cursor
                  (mouse-tracking mode) tracking)
            (note-screen-title mode))))))

(defmethod send-viewport ((mode terminal-mode) used)
  "Deliver the packed frame outside the terminal lock. Older renderers need base64."
  (let ((buffer (buffer mode))
        (octets (frame-octets mode)))
    (unless (or (dead-buffer-p buffer)
                (ffi-buffer-post-bytes buffer "nyxt-terminal-frame" octets :end used))
      (let ((bytes (make-array used :element-type '(unsigned-byte 8) :displaced-to octets)))
        (ps-eval :async t :buffer buffer
          (when (ps:@ window nyxt-vt)
            (ps:chain window nyxt-vt
                      (frame (ps:lisp (cl-base64:usb8-array-to-base64-string bytes))))))))))

(defmethod request-frame ((mode terminal-mode) &optional (request :update))
  "Wake the frame thread. The caller holds MODE's lock."
  (unless (eq (frame-request mode) :full)
    (setf (frame-request mode) request))
  (when (page-ready-p mode)
    (bt:condition-notify (frame-cond mode))))

(defmethod frame-loop ((mode terminal-mode))
  "Draw the first change immediately and coalesce further changes at 60 Hz."
  (loop with next = 0
        with retry-p = nil
        do (bt:with-lock-held ((lock mode))
             (loop while (and (running-p mode)
                              (not (and (page-ready-p mode) (frame-request mode))))
                   do (bt:condition-wait (frame-cond mode) (lock mode)))
             (unless (running-p mode)
               (return)))
           (let ((delay (- next (get-internal-real-time))))
             (when (plusp delay)
               (sleep (/ delay internal-time-units-per-second))))
           (handler-case
               (let ((used (bt:with-lock-held ((lock mode))
                             (unless (running-p mode)
                               (return))
                             (let ((request (shiftf (frame-request mode) nil)))
                               (prepare-frame mode (if retry-p :full request))))))
                 (when used
                   (send-viewport mode used))
                 (setf retry-p nil))
             (error (condition)
               ;; The page cannot apply another patch until it has the missing cells.
               (setf retry-p t)
               (log:debug "Terminal frame failed: ~a" condition)))
           (setf next (+ (get-internal-real-time) (floor internal-time-units-per-second 60)))))

(defmethod feed-octets ((mode terminal-mode) octets)
  (bt:with-lock-held ((lock mode))
    (when (and (screen mode) (plusp (length octets)))
      (cl-libghostty:terminal-write (screen mode) octets)
      (unless (active-copy-mode mode)
        (request-frame mode)))))

;;; Terminal lifetime

(defmethod open-screen ((mode terminal-mode))
  "Create MODE's emulator, encoder, and frame thread."
  (setf (screen mode) (cl-libghostty:terminal-new (columns mode) (rows mode))
        (render-state mode) (cl-libghostty:render-state-new)
        (row-iterator mode) (cl-libghostty:row-iterator-new)
        (row-cells mode) (cl-libghostty:row-cells-new)
        (key-encoder mode) (cl-libghostty:key-encoder-new)
        (key-event mode) (cl-libghostty:key-event-new)
        (mouse-encoder mode) (cl-libghostty:mouse-encoder-new)
        (mouse-event mode) (cl-libghostty:mouse-event-new))
  (cl-libghostty:mouse-encoder-set-track-last-cell (mouse-encoder mode) t)
  (cl-libghostty:set-scrollback (screen mode) :lines 5000 :bytes (* 32 1024 1024))
  (when-let ((foreground (theme-color-rgb #'theme:on-background-color)))
    (cl-libghostty:terminal-set-color (screen mode) :foreground foreground))
  (when-let ((background (theme-color-rgb #'theme:background-color)))
    (cl-libghostty:terminal-set-color (screen mode) :background background))
  (setf (running-p mode) t
        (frame-thread mode)
        (bt:make-thread (lambda () (frame-loop mode)) :name "terminal")))

(defmethod free-screen ((mode terminal-mode))
  "Release even a partially initialized emulator."
  (macrolet ((release (slot free)
               `(when (,slot mode)
                  (,free (,slot mode))
                  (setf (,slot mode) nil))))
    (release mouse-event cl-libghostty:mouse-event-free)
    (release mouse-encoder cl-libghostty:mouse-encoder-free)
    (release key-event cl-libghostty:key-event-free)
    (release key-encoder cl-libghostty:key-encoder-free)
    (release row-cells cl-libghostty:row-cells-free)
    (release row-iterator cl-libghostty:row-iterator-free)
    (release render-state cl-libghostty:render-state-free)
    (release screen cl-libghostty:terminal-free)))

(defmethod stop-vt ((mode terminal-mode))
  "Stop MODE's frame thread, shell, and emulator."
  (when (active-copy-mode mode)
    (disable-modes* 'terminal-copy-mode (buffer mode)))
  (bt:with-lock-held ((lock mode))
    (setf (running-p mode) nil
          (page-ready-p mode) nil)
    (bt:condition-notify (frame-cond mode)))
  (when-let ((thread (shiftf (frame-thread mode) nil)))
    (unless (eq thread (bt:current-thread))
      (bt:join-thread thread)))
  (terminal:stop (shiftf (pty mode) nil))
  (bt:with-lock-held ((lock mode))
    (free-screen mode)
    (setf (frame-request mode) nil
          (frame-octets mode) nil
          (last-cursor mode) nil))
  (when (buffer mode)
    (setf (forward-input-events-p (buffer mode)) nil)))

(defmethod detach-handlers ((mode terminal-mode))
  (when-let ((handler (shiftf (delete-handler mode) nil)))
    (hooks:remove-hook (buffer-delete-hook (buffer mode)) handler))
  (when-let ((handler (shiftf (exit-handler mode) nil)))
    (hooks:remove-hook (before-exit-hook *browser*) handler)))

(defmethod attach-handlers ((mode terminal-mode))
  (setf (delete-handler mode)
        (make-instance 'hooks:handler :name (gensym "TERMINAL-DELETE")
                                      :fn (lambda (buffer)
                                            (declare (ignore buffer))
                                            (detach-handlers mode)
                                            (stop-vt mode)))
        (exit-handler mode)
        (make-instance 'hooks:handler :name (gensym "TERMINAL-EXIT")
                                      :fn (lambda () (stop-vt mode))))
  (hooks:add-hook (buffer-delete-hook (buffer mode)) (delete-handler mode))
  (hooks:add-hook (before-exit-hook *browser*) (exit-handler mode)))

(defmethod enable ((mode terminal-mode) &key)
  (unless (font-size-default mode)
    (setf (font-size-default mode) (font-size mode)))
  (setf (forward-input-events-p (buffer mode)) (keys-to-terminal-p mode))
  (handler-case
      (progn
        (ensure-library)
        (unless (screen mode)
          (open-screen mode))
        (unless (pty mode)
          (setf (pty mode)
                (terminal:start (list (shell-program mode) "-i")
                                :on-output (lambda (octets) (feed-octets mode octets))
                                :on-exit (lambda () (echo "Terminal exited."))))
          (feed-octets mode (terminal:take-transcript (pty mode)))
          (attach-handlers mode)))
    (error (condition)
      (echo-warning "Terminal failed to start: ~a" condition)
      (detach-handlers mode)
      (stop-vt mode))))

(defmethod disable ((mode terminal-mode) &key)
  (detach-handlers mode)
  (stop-vt mode))

;;; Selection and scrollback

(defun selected-row-text (cells left right)
  "Read whole graphemes between LEFT and RIGHT, counting wide characters once."
  (cl-libghostty:cell-select cells left)
  (when (and (plusp left) (eq :spacer-tail (cl-libghostty:cell-width cells)))
    (decf left))
  (with-output-to-string (out)
    (loop for x from left to right
          do (cl-libghostty:cell-select cells x)
          when (member (cl-libghostty:cell-width cells) '(:narrow :wide))
            do (let ((text (cl-libghostty:cell-text cells)))
                 (if (or (zerop (length text))
                         (logtest cl-libghostty:+style-invisible+ (cell-flags cells)))
                     (write-char #\Space out)
                     (write-string text out))))))

(defmethod selection-text ((mode terminal-mode) from to &key continues-p)
  "Read inclusive cell indices FROM through TO from the last rendered viewport.
CONTINUES-P includes the line break before the next viewport, unless wrapped.
The caller holds MODE's lock."
  (let* ((state (render-state mode))
         (columns (cl-libghostty:render-columns state))
         (iterator (row-iterator mode))
         (cells (row-cells mode)))
    (when (and from to (<= 0 from to) (< to (* columns (cl-libghostty:render-rows state))))
      (cl-libghostty:row-iterator-load state iterator)
      (with-output-to-string (out)
        (loop with first-row = (floor from columns)
              with last-row = (floor to columns)
              while (cl-libghostty:row-next iterator)
              for y = (cl-libghostty:row-viewport-y iterator)
              while (<= y last-row)
              when (>= y first-row)
                do (cl-libghostty:row-cells-load iterator cells)
                   (let* ((left (if (= y first-row) (mod from columns) 0))
                          (right (if (= y last-row) (mod to columns) (1- columns)))
                          (line (selected-row-text cells left right))
                          (more (or (< y last-row) continues-p))
                          (wrapped (and more (cl-libghostty:row-wrapped-p iterator))))
                     (write-string (if wrapped line (string-right-trim " " line)) out)
                     (when (and more (not wrapped))
                       (terpri out))))))))

(defmethod show-copy-row ((mode terminal-mode) (copy terminal-copy-mode) row)
  "Show ROW at the top of the copy viewport, subject to scrollback limits."
  (cl-libghostty:scroll-to-row (screen mode) row)
  (setf (copy-top copy) (cl-libghostty:terminal-scrollbar (screen mode)))
  (cl-libghostty:render-state-update (render-state mode) (screen mode))
  (request-frame mode :full))

(defmethod marked-text ((mode terminal-mode) (copy terminal-copy-mode))
  "Read the marked cells in scrollback order, one viewport at a time.
With no mark, copy the current row. The caller holds MODE's lock and exits
copy mode after reading."
  (let* ((columns (columns mode))
         (count (* columns (rows mode)))
         (cursor (copy-cursor copy))
         (mark (copy-anchor copy))
         (from (if mark (min mark cursor) (* columns (floor cursor columns))))
         (to (if mark (max mark cursor) (+ from columns -1))))
    (with-output-to-string (out)
      (loop while (<= from to)
            do (unless (<= 0 (- from (* columns (copy-top copy))) (1- count))
                 (show-copy-row mode copy (floor from columns)))
               (let* ((base (* columns (copy-top copy)))
                      (end (min to (+ base count -1))))
                 (unless (<= base from end)
                   (return-from marked-text nil))
                 (write-string (selection-text mode (- from base) (- end base)
                                               :continues-p (< end to))
                               out)
                 (setf from (1+ end)))))))

(defmethod reset-copy-cursor ((mode terminal-mode) (copy terminal-copy-mode))
  "Start at the program cursor or the first visible cell in scrollback."
  (cl-libghostty:render-state-update (render-state mode) (screen mode))
  (multiple-value-bind (x y) (cl-libghostty:render-cursor (render-state mode))
    (setf (copy-top copy) (cl-libghostty:terminal-scrollbar (screen mode))
          (copy-cursor copy) (+ (or x 0) (* (columns mode) (+ (copy-top copy) (or y 0))))
          (copy-anchor copy) nil))
  (request-frame mode :full))

(defmethod copy-row-cells ((mode terminal-mode) (copy terminal-copy-mode) row)
  "Point the cell iterator at the visible scrollback row ROW."
  (let ((iterator (cl-libghostty:row-iterator-load (render-state mode) (row-iterator mode))))
    (loop while (cl-libghostty:row-next iterator)
          when (= (- row (copy-top copy)) (cl-libghostty:row-viewport-y iterator))
            return (cl-libghostty:row-cells-load iterator (row-cells mode)))))

(defmethod copy-line-end ((mode terminal-mode) (copy terminal-copy-mode) row)
  "Return the last nonblank column of ROW, counting cells rather than characters."
  (loop with cells = (copy-row-cells mode copy row)
        for x downfrom (1- (columns mode)) to 0
        do (cl-libghostty:cell-select cells x)
        unless (member (cl-libghostty:cell-text cells) '("" " ") :test #'equal)
          return x
        finally (return 0)))

(defmethod move-copy-cursor ((mode terminal-mode) (copy terminal-copy-mode) row column
                             &key page-p (top (copy-top copy)))
  "Move to ROW and COLUMN without moving the program cursor."
  (let* ((rows (rows mode))
         (columns (columns mode))
         (last-row (1- (nth-value 1 (cl-libghostty:terminal-scrollbar (screen mode)))))
         (target (if (eq row :last) last-row (alex:clamp row 0 last-row)))
         (new-top (cond
                    (page-p (let ((delta (- row (floor (copy-cursor copy) columns))))
                              (max 0 (min (- (1+ last-row) rows) (+ top delta)))))
                    ((< target top) target)
                    ((>= target (+ top rows)) (- (1+ target) rows))
                    (t top))))
    (unless (= (copy-top copy) new-top)
      (show-copy-row mode copy new-top))
    (when (eq column :end)
      (setf column (copy-line-end mode copy target)))
    (setf (copy-cursor copy) (+ (* columns target) (alex:clamp column 0 (1- columns))))
    (request-frame mode)))

(defmethod move-copy-word ((mode terminal-mode) (copy terminal-copy-mode) step)
  "Move to the first or last cell of a word. A soft wrap does not end a word."
  (let* ((columns (columns mode))
         (rows (rows mode))
         (top (copy-top copy))
         (total (nth-value 1 (cl-libghostty:terminal-scrollbar (screen mode))))
         (cursor (copy-cursor copy))
         (forward-p (plusp step))
         (target nil))
    (block scan
      (loop for row = (floor cursor columns) then (+ row step)
            for first-column = (+ (mod cursor columns) step) then (if forward-p 0 (1- columns))
            while (<= 0 row (1- total))
            do (unless (<= (copy-top copy) row (+ (copy-top copy) rows -1))
                 (show-copy-row mode copy (if forward-p row (max 0 (- (1+ row) rows)))))
               (let ((cells (copy-row-cells mode copy row))
                     (wrapped (cl-libghostty:row-wrapped-p (row-iterator mode))))
                 (when (and target (not forward-p) (not wrapped))
                   (return))
                 (loop for x = first-column then (+ x step)
                       while (<= 0 x (1- columns))
                       do (cl-libghostty:cell-select cells x)
                       when (member (cl-libghostty:cell-width cells) '(:narrow :wide))
                         do (let ((text (cl-libghostty:cell-text cells)))
                              (cond
                                ((and (plusp (length text)) (alphanumericp (char text 0)))
                                 (setf target (+ (* row columns) x)))
                                (target (return-from scan)))))
                 (when (and target forward-p (not wrapped))
                   (return)))))
    ;; Scanning can load a whole page even when the cursor moves just one row.
    (multiple-value-bind (row column) (floor (or target cursor) columns)
      (move-copy-cursor mode copy row column :top top))))

;;; Copy mode commands

(defmethod enable :around ((copy terminal-copy-mode) &key)
  (let ((mode (find-mode (buffer copy) 'terminal-mode)))
    (when (and mode (screen mode))
      (setf (source-terminal copy) mode)
      (call-next-method))))

(defmethod enable ((copy terminal-copy-mode) &key)
  (let ((mode (source-terminal copy)))
    (bt:with-lock-held ((lock mode))
      (reset-copy-cursor mode copy)
      (setf (active-copy-mode mode) copy))
    (setf (forward-input-events-p (buffer mode)) nil)))

(defmacro with-copy-screen ((mode copy) &body body)
  "Lock COPY's terminal as MODE if the command still belongs to the active selection."
  `(when-let ((,mode (source-terminal ,copy)))
     (bt:with-lock-held ((lock ,mode))
       (when (eq ,copy (active-copy-mode ,mode))
         ,@body))))

(defmethod disable ((copy terminal-copy-mode) &key)
  (with-copy-screen (mode copy)
    (setf (active-copy-mode mode) nil
          (source-terminal copy) nil
          (copy-anchor copy) nil
          (forward-input-events-p (buffer copy)) (keys-to-terminal-p mode))
    (cl-libghostty:scroll-to-bottom (screen mode))
    (request-frame mode :full)))

(define-command cancel-copy ((copy terminal-copy-mode))
  "Return to the live terminal without copying."
  (disable-modes* 'terminal-copy-mode (buffer copy)))

(define-command copy-marked-text ((copy terminal-copy-mode))
  "Copy the selection or current row to the system clipboard and resume the terminal."
  (let ((text (unwind-protect
                  (with-copy-screen (mode copy)
                    (marked-text mode copy))
                (disable-modes* 'terminal-copy-mode (buffer copy)))))
    (when (plusp (length text))
      (copy-to-clipboard text))))

(define-command toggle-copy-mark ((copy terminal-copy-mode))
  "Set or clear the mark at the terminal copy cursor."
  (with-copy-screen (mode copy)
    (setf (copy-anchor copy) (unless (copy-anchor copy) (copy-cursor copy)))
    (request-frame mode)))

(defmacro define-copy-motion (name selection-name direction &rest position)
  "Define a copy motion and optionally its selection command.
POSITION gives the arguments to `move-copy-cursor' in terms of MODE, ROW and COLUMN."
  `(progn
     (define-command ,name ((copy terminal-copy-mode) &key select-p)
       ,(format nil "Move the terminal copy cursor ~a." direction)
       (with-copy-screen (mode copy)
         (when (and select-p (not (copy-anchor copy)))
           (setf (copy-anchor copy) (copy-cursor copy)))
         (multiple-value-bind (row column) (floor (copy-cursor copy) (columns mode))
           (declare (ignorable row column))
           (move-copy-cursor mode copy ,@position))))
     ,@(when selection-name
         `((define-command ,selection-name ((copy terminal-copy-mode))
             ,(format nil "Extend the terminal selection ~a." direction)
             (,name copy :select-p t))))))

(define-copy-motion copy-cursor-left select-left "one cell left" row (1- column))
(define-copy-motion copy-cursor-right select-right "one cell right" row (1+ column))
(define-copy-motion copy-cursor-up select-up "one row up" (1- row) column)
(define-copy-motion copy-cursor-down select-down "one row down" (1+ row) column)
(define-copy-motion copy-cursor-home select-to-line-beginning "to the first column" row 0)
(define-copy-motion copy-cursor-end select-to-line-end "to the last nonblank cell" row :end)
(define-copy-motion copy-page-up select-page-up "one page up"
  (- row (rows mode)) column :page-p t)
(define-copy-motion copy-page-down select-page-down "one page down"
  (+ row (rows mode)) column :page-p t)
(define-copy-motion copy-first-row select-to-first-row "to the first row" 0 0)
(define-copy-motion copy-last-row select-to-last-row "to the last row" :last 0)
(define-copy-motion copy-scrollback-end nil "to the end of scrollback" :last :end)

(define-command copy-backward-word ((copy terminal-copy-mode))
  "Move the terminal copy cursor backward to the beginning of a word."
  (with-copy-screen (mode copy)
    (move-copy-word mode copy -1)))

(define-command copy-forward-word ((copy terminal-copy-mode))
  "Move the terminal copy cursor forward to the end of a word."
  (with-copy-screen (mode copy)
    (move-copy-word mode copy 1)))

;;; Input from the terminal page

(defvar *browser-keys*
  (sera:dict "Enter" :enter
             "Backspace" :backspace
             "Tab" :tab
             "Escape" :escape
             " " :space
             "Delete" :delete
             "Insert" :insert
             "Home" :home
             "End" :end
             "PageUp" :page-up
             "PageDown" :page-down
             "ArrowUp" :arrow-up
             "ArrowDown" :arrow-down
             "ArrowLeft" :arrow-left
             "ArrowRight" :arrow-right
             "F1" :f1 "F2" :f2 "F3" :f3 "F4" :f4
             "F5" :f5 "F6" :f6 "F7" :f7 "F8" :f8
             "F9" :f9 "F10" :f10 "F11" :f11 "F12" :f12
             "`" :backquote
             "\\" :backslash
             "[" :bracket-left
             "]" :bracket-right
             "," :comma
             "=" :equal
             "-" :minus
             "." :period
             "'" :quote
             ";" :semicolon
             "/" :slash)
  "Browser KeyboardEvent.key strings mapped to libghostty key names.")

(defun browser-key (name)
  "Translate KeyboardEvent.key to a physical libghostty key when known."
  (or (gethash name *browser-keys*)
      (when (= (length name) 1)
        (let ((ch (char-upcase (char name 0))))
          (cond
            ((char<= #\A ch #\Z) (find-symbol (string ch) :keyword))
            ((char<= #\0 ch #\9) (find-symbol (format nil "DIGIT-~C" ch) :keyword)))))
      :unidentified))

(defmethod encode-browser-key ((mode terminal-mode) name mods)
  "Encode NAME using the keyboard modes requested by the program."
  (let ((event (key-event mode))
        (encoder (key-encoder mode))
        (character-p (= (length name) 1))
        (shortcut-mods (logior cl-libghostty:+mod-ctrl+ cl-libghostty:+mod-alt+
                               cl-libghostty:+mod-super+)))
    (cl-libghostty:key-encoder-set-from-terminal encoder (screen mode))
    (cl-libghostty:key-event-set-action event :press)
    (cl-libghostty:key-event-set-key event (browser-key name))
    (cl-libghostty:key-event-set-mods event mods)
    (cl-libghostty:key-event-set-codepoint event (if character-p (char-code (char name 0)) 0))
    (cl-libghostty:key-event-set-text
     event (when (and character-p (not (logtest mods shortcut-mods))) name))
    (cl-libghostty:encode-key encoder event)))

(defmethod encode-mouse ((mode terminal-mode) action button x y mods)
  "Encode a press, release or motion in the format requested by the program.
BUTTON is zero for motion with no button held. The caller holds MODE's lock."
  (let ((encoder (mouse-encoder mode))
        (event (mouse-event mode)))
    (cl-libghostty:mouse-encoder-set-from-terminal encoder (screen mode))
    (cl-libghostty:mouse-encoder-set-any-button-pressed encoder (and (/= action 1) (<= 1 button 3)))
    (cl-libghostty:mouse-event-set-action event action)
    (cl-libghostty:mouse-event-set-button event (unless (zerop button) button))
    (cl-libghostty:mouse-event-set-mods event mods)
    (cl-libghostty:mouse-event-set-position event x y)
    (let ((bytes (cl-libghostty:encode-mouse encoder event)))
      (when (plusp (length bytes))
        bytes))))

(defmethod resize-screen ((mode terminal-mode) columns rows width height)
  "Resize MODE to COLUMNS by ROWS cells, each WIDTH by HEIGHT pixels."
  (bt:with-lock-held ((lock mode))
    (when (and (screen mode) (every #'plusp (list columns rows width height)))
      (let ((reflow-p (or (/= columns (columns mode)) (/= rows (rows mode)))))
        (cl-libghostty:terminal-resize (screen mode) columns rows
                                       :cell-width width :cell-height height)
        (setf (columns mode) columns (rows mode) rows)
        (cl-libghostty:mouse-encoder-set-size (mouse-encoder mode) columns rows width height)
        (when (pty mode)
          (terminal:resize (pty mode) rows columns))
        ;; Reflow invalidates cell indices, but keys must still stay out of the pty.
        (if (and reflow-p (active-copy-mode mode))
            (reset-copy-cursor mode (active-copy-mode mode))
            (request-frame mode :full))))))

(defmethod scroll-screen ((mode terminal-mode) delta)
  (if-let ((copy (active-copy-mode mode)))
    (multiple-value-bind (row column) (floor (copy-cursor copy) (columns mode))
      (move-copy-cursor mode copy (+ row delta) column :page-p t))
    (progn
      (cl-libghostty:scroll-viewport (screen mode) delta)
      (request-frame mode))))

(defun encode-paste (text)
  (cl-libghostty:paste-encode (babel:string-to-octets text :encoding :utf-8)))

(defmethod send-input ((mode terminal-mode) octets)
  "Return to the live viewport on input, even when the program does not echo it."
  (when (plusp (length octets))
    (multiple-value-bind (top total rows) (cl-libghostty:terminal-scrollbar (screen mode))
      (when (< (+ top rows) total)
        (cl-libghostty:scroll-to-bottom (screen mode))
        (request-frame mode)))
    (terminal:enqueue-input (pty mode) octets)))

(defmethod handle-terminal-request ((mode terminal-mode) action params)
  "Handle a page event for MODE. A canvas frame can lag behind a mode change."
  (let ((selection nil))
    (labels ((param (key) (assoc-value params key :test #'equal))
             (number-param (key) (parse-integer (param key))))
      (when (string= action "resize")
        (return-from handle-terminal-request
          (resize-screen mode (number-param "columns") (number-param "rows")
                         (number-param "width") (number-param "height"))))
      (bt:with-lock-held ((lock mode))
        (when (and (screen mode) (pty mode))
          (cond
            ((string= action "ready")
             (setf (page-ready-p mode) t)
             (request-frame mode :full))
            ((string= action "scroll")
             (scroll-screen mode (number-param "delta")))
            ((active-copy-mode mode) nil)
            ((string= action "copy")
             (setf selection (selection-text mode (number-param "from") (number-param "to"))))
            ((string= action "mouse")
             (when-let ((bytes (encode-mouse mode (number-param "action") (number-param "button")
                                             (number-param "x") (number-param "y")
                                             (number-param "mods"))))
               (terminal:enqueue-input (pty mode) bytes)))
            ((string= action "key")
             (send-input mode (encode-browser-key mode (param "key") (number-param "mods"))))
            ((string= action "paste")
             (send-input mode (encode-paste (param "text"))))))))
    (when (plusp (length selection))
      (copy-to-clipboard selection))))

(define-internal-scheme "nyxt-terminal"
    (lambda (url)
      (handler-case
          (let* ((uri (quri:uri url))
                 (params (quri:uri-query-params uri))
                 (id (parse-integer (assoc-value params "buffer" :test #'equal)))
                 (path (string-trim "/" (or (quri:uri-path uri) ""))))
            (when-let* ((buffer (gethash id (buffers *browser*)))
                        (mode (find-mode buffer 'terminal-mode)))
              (handle-terminal-request mode (if (str:emptyp path) (quri:uri-host uri) path)
                                       params)))
        (error (condition)
          (log:debug "Terminal request failed: ~a" condition)))
      (values "ok" "text/plain" 200
              '(("Access-Control-Allow-Origin" . "*")
                ("Access-Control-Allow-Methods" . "GET, OPTIONS"))
              "OK"))
  (lambda (condition)
    (log:debug "Terminal scheme failed: ~a" condition)))

;;; Terminal commands

(defmethod change-font-size ((mode terminal-mode) delta)
  "Adjust the terminal font by DELTA pixels, or reset it when DELTA is NIL."
  (let ((size (alex:clamp (if delta
                              (+ (font-size mode) delta)
                              (or (font-size-default mode) *default-font-size*))
                          6 72)))
    (setf (font-size mode) size)
    (ps-eval :async t :buffer (buffer mode)
      (when (ps:@ window nyxt-vt)
        (setf (ps:@ window nyxt-vt font-size) (ps:lisp size))
        (ps:chain window nyxt-vt (refit))))
    (echo "Terminal font size: ~a." size)))

(define-command increase-font-size ((mode terminal-mode))
  "Increase the font size in MODE."
  (change-font-size mode 1))

(define-command decrease-font-size ((mode terminal-mode))
  "Decrease the font size in MODE."
  (change-font-size mode -1))

(define-command reset-font-size ((mode terminal-mode))
  "Restore the original font size in MODE."
  (change-font-size mode nil))

(define-command copy ((mode terminal-mode))
  "Copy the selection in MODE to the system clipboard."
  (if-let ((copy (active-copy-mode mode)))
    (copy-marked-text copy)
    (ps-eval :async t :buffer (buffer mode)
      (when (ps:@ window nyxt-vt)
        (ps:chain window nyxt-vt (copy))))))

(define-command paste ((mode terminal-mode))
  "Paste the clipboard into MODE's terminal."
  (when-let ((text (clipboard-text)))
    (bt:with-lock-held ((lock mode))
      (when (and (pty mode) (not (active-copy-mode mode)) (plusp (length text)))
        (send-input mode (encode-paste text))))))

(define-command toggle-terminal-keys ((mode terminal-mode))
  "Toggle whether keys go to the terminal or to Nyxt."
  (let ((buffer (buffer mode))
        (to-terminal (not (keys-to-terminal-p mode))))
    (disable-modes* 'terminal-copy-mode buffer)
    (setf (keys-to-terminal-p mode) to-terminal
          (forward-input-events-p buffer) to-terminal)
    (when to-terminal
      (ps-eval :async t :buffer buffer
        (when (ps:@ window nyxt-vt)
          (ps:chain document (get-element-by-id "screen") (focus)))))
    (echo (if to-terminal "Keys go to the terminal." "Keys go to Nyxt."))))

;;; Terminal page

(defparameter *terminal-padding* 3
  "CSS pixels of space around the terminal grid.")

(defun vt-markup ()
  "Return the terminal page body."
  (spinneret:with-html-string
    (:nstyle
      ;; The internal page style also names this file, in lowercase. Canvas
      ;; resolves the family this page requests, so declare that name too.
      (concatenate 'string
                   "@font-face{font-family:\"DejaVu Sans Mono\";"
                   "src:url(\"nyxt-resource:DejaVuSansMono.ttf\") format(\"truetype\");}")
      `("html, body"
        :height "100%"
        :margin 0
        :padding 0
        :overflow "hidden"
        :background ,theme:background-color
        :color ,theme:on-background-color)
      `("#terminal"
        :position "relative"
        :box-sizing "border-box"
        :height "100%"
        :width "100%"
        :padding ,(format nil "~Apx" *terminal-padding*)
        :overflow "hidden")
      `("canvas"
        :position "absolute"
        :left ,(format nil "~Apx" *terminal-padding*)
        :top ,(format nil "~Apx" *terminal-padding*)
        :display "block"
        :outline "none"))
    (:div :id "terminal"
          (:canvas :id "screen" :tabindex "0" :width "1" :height "1"))))

(define-internal-page terminal-page ()
    (:title "*Terminal*"
     :page-mode 'terminal-mode)
  "A libghostty terminal."
  (vt-markup))

(define-command-global terminal ()
  "Open a terminal."
  (let ((buffer (make-instance 'web-buffer)))
    (set-current-buffer buffer)
    (ffi-buffer-load buffer (quri:uri (nyxt-url 'terminal-page)))
    buffer))

;;; WebGL renderer

(defparameter *vertex-shader*
  "#version 300 es
layout(location = 0) in vec2 corner;
layout(location = 1) in float glyph;
layout(location = 2) in vec3 fg;
layout(location = 3) in vec3 bg;
layout(location = 4) in float style;
uniform vec2 grid;
uniform ivec2 selection;
uniform int copyCursor;
uniform vec2 atlasGrid;
uniform vec2 atlasInset;
out vec2 vUv;
out vec2 vCorner;
out vec3 vFg;
out vec3 vBg;
out float vStyle;
void main() {
  // Integer division. float mod() misses the row boundary at some column
  // counts, so every line after the first loses its left character.
  int columns = int(grid.x);
  int id = gl_InstanceID;
  int col = id - (id / columns) * columns;
  int row = id / columns;
  vec2 pos = (vec2(col, row) + corner) / vec2(columns, int(grid.y));
  pos.y = 1.0 - pos.y;
  gl_Position = vec4(pos * 2.0 - 1.0, 0.0, 1.0);
  float atlasCols = atlasGrid.x;
  vec2 origin = vec2(mod(glyph, atlasCols), floor(glyph / atlasCols));
  vec2 local = mix(atlasInset, vec2(1.0) - atlasInset, corner);
  vUv = (origin + local) / atlasGrid;
  vCorner = corner;
  vFg = fg;
  vBg = id >= selection.x && id <= selection.y ? vec3(0.2, 0.6, 1.0) : bg;
  if (id == copyCursor) {
    vFg = vec3(0.08);
    vBg = vec3(1.0, 0.74, 0.18);
  }
  vStyle = style;
}
")

(defparameter *fragment-shader*
  "#version 300 es
precision highp float;
uniform sampler2D atlas;
uniform vec2 atlasGrid;
uniform vec2 atlasInset;
in vec2 vUv;
in vec2 vCorner;
in vec3 vFg;
in vec3 vBg;
in float vStyle;
out vec4 outColor;
void main() {
  vec3 coverage = clamp(vec3(1.0) - texture(atlas, vUv).rgb, 0.0, 1.0);
  if (mod(floor(vStyle / 2.0), 2.0) >= 1.0) {
    vec2 step = vec2(atlasInset.x / atlasGrid.x, 0.0);
    coverage = max(coverage, clamp(vec3(1.0) - texture(atlas, vUv + step).rgb, 0.0, 1.0));
  }
  if (mod(vStyle, 2.0) >= 1.0 && vCorner.y > 0.86) coverage = vec3(1.0);
  outColor = vec4(mix(vBg, vFg, coverage), 1.0);
}
")

(defmethod install-vt-ui ((mode terminal-mode))
  "Load the WebGL renderer into MODE's buffer."
  (let* ((buffer (buffer mode))
         (size (font-size mode))
         (family (or (theme:monospace-font-family (theme *browser*)) "DejaVu Sans Mono"))
         (face (string-trim '(#\Space #\Tab #\") (first (str:split "," family))))
         (background (theme-color-rgb #'theme:background-color '(248 248 248))))
    (ps-eval :async t :buffer buffer
      ((lambda ()
         (let* ((node (ps:chain document (get-element-by-id "terminal")))
                (canvas (ps:chain document (get-element-by-id "screen")))
                (gl (ps:chain canvas (get-context "webgl2" (ps:create antialias ps:false
                                                                     alpha t
                                                                     preserve-drawing-buffer t))))
                (cols 0) (rows 0) (device-cell-w 8) (device-cell-h 18)
                (sent-size "") (resize-observer nil) (frames 0)
                (copy-cursor -1) (anchor -1) (extent -1)
                (dragging ps:false) (tracking 0) (pressed 0)
                (grid-location nil) (selection-location nil) (copy-cursor-location nil)
                (screen-codes nil) (cell-size (ps:lisp +cell-size+))
                (header-size (ps:lisp +header-size+))
                (sheet (ps:chain document (create-element "canvas")))
                (ctx (ps:chain sheet (get-context "2d" (ps:create alpha ps:false))))
                (atlas-cols 16) (atlas-rows 32) (atlas-pad 1)
                (atlas-w 0) (atlas-h 0) (glyph-baseline 0)
                (glyphs (ps:create)) (next-glyph 95) (atlas-dirty ps:false)
                (atlas-inset-location nil))

           ;; Font measurement and glyph atlas.
           (defun font-px ()
             (max 6 (min 72 (round (or (and (ps:@ window nyxt-vt) (ps:@ window nyxt-vt font-size))
                                      (ps:lisp size))))))
           (defun raster-px ()
             (max 1 (round (* (font-px) (ps:@ window device-pixel-ratio)))))
           (defun face-of (px)
             (ps:+ px "px \"" (ps:lisp face) "\""))
           (defun font-of (px)
             (ps:+ (face-of px) ", monospace"))

           ;; Fit the advance to a whole device pixel without spacing the letters out.
           (defun measure ()
             (let* ((px (raster-px))
                    (fitted px)
                    (metrics nil))
               (setf (ps:@ ctx font-kerning) "none"
                     (ps:@ ctx letter-spacing) "0px"
                     (ps:@ ctx font) (font-of px)
                     metrics (ps:chain ctx (measure-text "M")))
               (let* ((advance (ps:@ metrics width))
                      (slot (max 1 (round (or advance 8)))))
                 (when (and (> advance 0) (> (abs (- advance slot)) 0.05))
                   (loop repeat 2 while (> (ps:@ metrics width) 0)
                         do (setf fitted (* fitted (/ slot (ps:@ metrics width)))
                                  (ps:@ ctx font) (font-of fitted)
                                  metrics (ps:chain ctx (measure-text "M")))))
                 (setf device-cell-w (max 1 (round (or (ps:@ metrics width) slot)))
                       glyph-baseline (max 1 (round (or (ps:@ metrics font-bounding-box-ascent)
                                                        (* px 0.8))))
                       device-cell-h
                       (max px (+ glyph-baseline
                                  (ceiling (or (ps:@ metrics font-bounding-box-descent)
                                               (* px 0.2)))))
                       atlas-w (+ device-cell-w (* 2 atlas-pad))
                       atlas-h (+ device-cell-h (* 2 atlas-pad))
                       (ps:@ sheet width) (* atlas-cols atlas-w)
                       (ps:@ sheet height) (* atlas-rows atlas-h)
                       ;; Resizing the sheet resets its 2D context.
                       (ps:@ ctx font) (font-of fitted)
                       (ps:@ ctx font-kerning) "none"
                       (ps:@ ctx letter-spacing) "0px"
                       (ps:@ ctx image-smoothing-enabled) ps:false))))

           (defun box-mask (cp)
             ;; Bits 0 through 3 connect the left, right, top and bottom edges.
             (case cp
               ((#x2500 #x2501 #x2550) 3)
               ((#x2502 #x2503 #x2551) 12)
               ((#x250c #x2554 #x256d) 10)
               ((#x2510 #x2557 #x256e) 9)
               ((#x2514 #x255a #x2570) 6)
               ((#x2518 #x255d #x256f) 5)
               ((#x251c #x2560) 14)
               ((#x2524 #x2563) 13)
               ((#x252c #x2566) 11)
               ((#x2534 #x2569) 7)
               ((#x253c #x256c) 15)
               (otherwise 0)))

           (defun draw-box (cp x y w h)
             (let ((mask (box-mask cp))
                   (thickness (max 1 (round (/ (min w h) 8))))
                   (mid-x (floor (+ x (/ w 2))))
                   (mid-y (floor (+ y (/ h 2)))))
               (cond
                 ((> mask 0)
                  (let ((left (floor (+ x (/ (- w thickness) 2))))
                        (top (floor (+ y (/ (- h thickness) 2)))))
                    (when (logand mask 1)
                      (ps:chain ctx (fill-rect x top (- mid-x x) thickness)))
                    (when (logand mask 2)
                      (ps:chain ctx (fill-rect mid-x top (- (+ x w) mid-x) thickness)))
                    (when (logand mask 4)
                      (ps:chain ctx (fill-rect left y thickness (- mid-y y))))
                    (when (logand mask 8)
                      (ps:chain ctx (fill-rect left mid-y thickness (- (+ y h) mid-y))))))
                 ((= cp #x2588) (ps:chain ctx (fill-rect x y w h)))
                 ((= cp #x2580) (ps:chain ctx (fill-rect x y w (- mid-y y))))
                 ((= cp #x2584) (ps:chain ctx (fill-rect x mid-y w (- (+ y h) mid-y))))
                 ((= cp #x258c) (ps:chain ctx (fill-rect x y (- mid-x x) h)))
                 ((= cp #x2590) (ps:chain ctx (fill-rect mid-x y (- (+ x w) mid-x) h)))
                 ((and (>= cp #x2591) (<= cp #x2593))
                  (setf (ps:@ ctx fill-style)
                        (aref (array "#c0c0c0" "#808080" "#404040") (- cp #x2591)))
                  (ps:chain ctx (fill-rect x y w h)))
                 (t (ps:chain ctx (fill-text (ps:chain -string (from-code-point cp))
                                             x (+ y glyph-baseline)))))))

           (defun paint-glyph (cp index span)
             (let ((x (* (ps:rem index atlas-cols) atlas-w))
                   (y (* (floor (/ index atlas-cols)) atlas-h))
                   (width (* span atlas-w)))
               (ps:chain ctx (save))
               (ps:chain ctx (begin-path))
               (ps:chain ctx (rect x y width atlas-h))
               (ps:chain ctx (clip))
               (setf (ps:@ ctx fill-style) "#ffffff")
               (ps:chain ctx (fill-rect x y width atlas-h))
               (setf (ps:@ ctx fill-style) "#000000")
               (draw-box cp (+ x atlas-pad) (+ y atlas-pad)
                         (- width (* 2 atlas-pad)) device-cell-h)
               (ps:chain ctx (restore))
               (setf atlas-dirty t)))

           ;; Cache separate one- and two-cell renditions using Ghostty's cell width.
           (defun glyph-index (cp flags)
             (when (and (>= cp 32) (<= cp 126))
               (return-from glyph-index (- cp 32)))
             (let* ((wide (logand flags 12))
                    (span (if wide 2 1))
                    (key (if wide (- cp) cp))
                    (index (aref glyphs key)))
               (unless index
                 (when (and wide (= (ps:rem next-glyph atlas-cols) (1- atlas-cols)))
                   (incf next-glyph))
                 (when (> (+ next-glyph span) (* atlas-cols atlas-rows))
                   (return-from glyph-index 31))
                 (setf index next-glyph (aref glyphs key) index)
                 (incf next-glyph span)
                 (paint-glyph cp index span))
               (+ index (if (logand flags 8) 1 0))))

           (defun rebuild-atlas ()
             (measure)
             (loop for i from 0 below 95 do (paint-glyph (+ 32 i) i 1))
             (ps:for-in (key glyphs)
               (paint-glyph (abs key) (aref glyphs key) (if (< key 0) 2 1)))
             (ps:chain gl (uniform2f atlas-inset-location
                                     (/ atlas-pad atlas-w) (/ atlas-pad atlas-h))))

           ;; WebGL pipeline.
           (defun compile-shader (type source)
             (let ((shader (ps:chain gl (create-shader type))))
               (ps:chain gl (shader-source shader source))
               (ps:chain gl (compile-shader shader))
               shader))

           (defun instance-attribute (index size type normalized offset)
             (ps:chain gl (enable-vertex-attrib-array index))
             (ps:chain gl (vertex-attrib-pointer index size type normalized cell-size offset))
             (ps:chain gl (vertex-attrib-divisor index 1)))

           (defun init-gl ()
             (let* ((program (ps:chain gl (create-program)))
                    (quad (ps:new (-float32-array (array 0 0 1 0 0 1 0 1 1 0 1 1))))
                    (target (ps:@ gl "TEXTURE_2D"))
                    (byte-type (ps:@ gl "UNSIGNED_BYTE"))
                    (nearest (ps:@ gl "NEAREST"))
                    (clamp (ps:@ gl "CLAMP_TO_EDGE")))
               (ps:chain gl (attach-shader program (compile-shader (ps:@ gl "VERTEX_SHADER")
                                                                  (ps:lisp *vertex-shader*))))
               (ps:chain gl (attach-shader program (compile-shader (ps:@ gl "FRAGMENT_SHADER")
                                                                  (ps:lisp *fragment-shader*))))
               (ps:chain gl (link-program program))
               (ps:chain gl (use-program program))
               (setf grid-location (ps:chain gl (get-uniform-location program "grid"))
                     selection-location (ps:chain gl (get-uniform-location program "selection"))
                     copy-cursor-location (ps:chain gl (get-uniform-location program "copyCursor"))
                     atlas-inset-location (ps:chain gl (get-uniform-location program "atlasInset")))
               (ps:chain gl (uniform2f (ps:chain gl (get-uniform-location program "atlasGrid"))
                                       atlas-cols atlas-rows))
               (ps:chain gl (clear-color (ps:lisp (/ (first background) 255.0))
                                         (ps:lisp (/ (second background) 255.0))
                                         (ps:lisp (/ (third background) 255.0)) 1))
               (ps:chain gl (bind-texture target (ps:chain gl (create-texture))))
               (ps:chain gl (tex-parameteri target (ps:@ gl "TEXTURE_MIN_FILTER") nearest))
               (ps:chain gl (tex-parameteri target (ps:@ gl "TEXTURE_MAG_FILTER") nearest))
               (ps:chain gl (tex-parameteri target (ps:@ gl "TEXTURE_WRAP_S") clamp))
               (ps:chain gl (tex-parameteri target (ps:@ gl "TEXTURE_WRAP_T") clamp))
               (ps:chain gl (bind-buffer (ps:@ gl "ARRAY_BUFFER") (ps:chain gl (create-buffer))))
               (ps:chain gl (buffer-data (ps:@ gl "ARRAY_BUFFER") quad (ps:@ gl "STATIC_DRAW")))
               (ps:chain gl (enable-vertex-attrib-array 0))
               (ps:chain gl (vertex-attrib-pointer 0 2 (ps:@ gl "FLOAT") ps:false 0 0))
               ;; Leave the instance buffer bound. Only the glyph index needs conversion;
               ;; WebGL normalizes the packed RGB bytes directly.
               (ps:chain gl (bind-buffer (ps:@ gl "ARRAY_BUFFER") (ps:chain gl (create-buffer))))
               (instance-attribute 1 1 (ps:@ gl "FLOAT") ps:false 0)
               (instance-attribute 2 3 byte-type t 4)
               (instance-attribute 3 3 byte-type t 8)
               (instance-attribute 4 1 byte-type ps:false 7)))

           (defun draw ()
             (when (and (> cols 0) (> rows 0))
               (when atlas-dirty
                 (ps:chain gl (tex-image2-d (ps:@ gl "TEXTURE_2D") 0 (ps:@ gl "RGBA")
                                            (ps:@ gl "RGBA") (ps:@ gl "UNSIGNED_BYTE") sheet))
                 (setf atlas-dirty ps:false))
               (ps:chain gl (clear (ps:@ gl "COLOR_BUFFER_BIT")))
               ;; Pin the old grid to the top left during resize, without stretching it.
               (let ((width (* cols device-cell-w))
                     (height (* rows device-cell-h)))
                 (ps:chain gl (viewport 0 (- (ps:@ canvas height) height) width height)))
               (ps:chain gl (uniform2f grid-location cols rows))
               (ps:chain gl (uniform1i copy-cursor-location copy-cursor))
               (ps:chain gl (uniform2i selection-location (min anchor extent)
                                       (if (or (< anchor 0) (= anchor extent))
                                           -1 (max anchor extent))))
               (ps:chain gl (draw-arrays-instanced (ps:@ gl "TRIANGLES") 0 6 (* cols rows)))))

           ;; Full and partial frames.
           (defun decode (b64)
             (if (ps:@ -uint8-array from-base64)
                 (ps:chain -uint8-array (from-base64 b64))
                 (let* ((binary ((ps:@ window atob) b64))
                        (bytes (ps:new (-uint8-array (ps:@ binary length)))))
                   (loop for i from 0 below (ps:@ binary length)
                         do (setf (aref bytes i) (ps:chain binary (char-code-at i))))
                   bytes)))

           (defun screen-text ()
             (let ((chars (array)))
               (loop for i from 0 below (* cols rows)
                     for cp = (aref screen-codes i)
                     when cp do (ps:chain chars (push (ps:chain -string (from-code-point cp))))
                     when (= (ps:rem (1+ i) cols) 0)
                       do (ps:chain chars (push (ps:lisp (string #\Newline)))))
               (ps:chain chars (join ""))))

           (defun upload-cells (view bytes offset first-cell count)
             ;; The renderer owns the received bytes. Replace only each codepoint with
             ;; its atlas index, keeping the original for on-demand screen text.
             (loop for i from 0 below count
                   for base = (+ offset (* i cell-size))
                   for cp = (ps:chain view (get-uint32 base t))
                   for flags = (ps:chain view (get-uint8 (+ base 7)))
                   do (setf (aref screen-codes (+ first-cell i)) (if (logand flags 8) 0 cp))
                      (ps:chain view (set-float32 base (glyph-index cp flags) t)))
             (ps:chain gl (buffer-sub-data (ps:@ gl "ARRAY_BUFFER") (* first-cell cell-size)
                                           bytes offset (* count cell-size))))

           (defun apply-rows (view bytes)
             (let ((stride (+ 4 (* cols cell-size)))
                   (row-count (ps:chain view (get-uint16 10 t))))
               (loop for r from 0 below row-count
                     for offset = (+ header-size (* r stride))
                     while (<= (+ offset stride) (ps:@ bytes length))
                     for y = (ps:chain view (get-uint16 offset t))
                     when (< y rows) do (upload-cells view bytes (+ offset 4) (* y cols) cols))))

           (defun paint-frame (bytes)
             (let* ((view (ps:new (-data-view (ps:@ bytes buffer) (ps:@ bytes byte-offset)
                                              (ps:@ bytes byte-length))))
                    (n-cols (ps:chain view (get-uint16 0 t)))
                    (n-rows (ps:chain view (get-uint16 2 t)))
                    (partial (= (ps:chain view (get-uint8 9)) 1)))
               ;; A patch belongs only to the full grid it follows.
               (when (and partial (or (/= cols n-cols) (/= rows n-rows) (not screen-codes)))
                 (return-from paint-frame))
               (if (= (ps:chain view (get-uint8 8)) 2)
                   (setf copy-cursor (ps:chain view (get-uint32 4 t))
                         anchor (ps:chain view (get-int32 12 t))
                         extent copy-cursor tracking 0 pressed 0 dragging ps:false)
                   (progn
                     (setf copy-cursor -1 tracking (ps:chain view (get-uint16 12 t)))
                     (unless dragging (setf anchor -1 extent -1))))
               (setf (ps:@ canvas style cursor) (if tracking "default" "text"))
               (if partial
                   (apply-rows view bytes)
                   (let ((count (* n-cols n-rows)))
                     (setf cols n-cols rows n-rows)
                     (when (or (not screen-codes) (< (ps:@ screen-codes length) count))
                       (setf screen-codes (ps:new (-uint32-array count)))
                       (ps:chain gl (buffer-data (ps:@ gl "ARRAY_BUFFER") (* count cell-size)
                                                 (ps:@ gl "DYNAMIC_DRAW"))))
                     (upload-cells view bytes header-size 0 count)))
               (draw)
               (incf frames)))

           (defun frame (b64)
             (paint-frame (decode b64)))
           (defun frame-bytes (buffer)
             (paint-frame (ps:new (-uint8-array buffer))))

           (defun send (action query)
             (ps:chain window (fetch (ps:+ "nyxt-terminal://session/" action "?buffer="
                                            (ps:lisp (id buffer)) (or query ""))
                                     (ps:create mode "no-cors"))))

           ;; A fractional canvas origin or a scaled bitmap can clip the first column.
           (defun align-canvas (width height dpr)
             (setf (ps:@ canvas style width) (ps:+ (/ width dpr) "px")
                   (ps:@ canvas style height) (ps:+ (/ height dpr) "px"))
             (let* ((box (ps:chain canvas (get-bounding-client-rect)))
                    (dw (- width (round (* (ps:@ box width) dpr))))
                    (dh (- height (round (* (ps:@ box height) dpr)))))
               (when (/= dw 0)
                 (setf (ps:@ canvas style width) (ps:+ (/ (+ width (* 0.5 dw)) dpr) "px")))
               (when (/= dh 0)
                 (setf (ps:@ canvas style height) (ps:+ (/ (+ height (* 0.5 dh)) dpr) "px")))))

           (defun fit-axis (origin edge pixels cell minimum dpr)
             (let* ((pad (round (* (ps:lisp *terminal-padding*) dpr)))
                    (content (+ (* origin dpr) pad))
                    (aligned (ceiling content))
                    (limit (if (and (= (ps:typeof pixels) "number") (> pixels 0))
                               (+ content pixels)
                               (floor (- (* edge dpr) pad)))))
               (ps:create inset (ps:+ (- (/ aligned dpr) origin) "px")
                          count (max minimum (floor (/ (- limit aligned) cell))))))

           (defun fit (device-w device-h)
             (let* ((dpr (ps:@ window device-pixel-ratio))
                    (rect (ps:chain node (get-bounding-client-rect)))
                    (horizontal (fit-axis (ps:@ rect left) (ps:@ rect right)
                                          device-w device-cell-w 2 dpr))
                    (vertical (fit-axis (ps:@ rect top) (ps:@ rect bottom)
                                        device-h device-cell-h 1 dpr))
                    (next-cols (ps:@ horizontal count))
                    (next-rows (ps:@ vertical count))
                    (width (* next-cols device-cell-w))
                    (height (* next-rows device-cell-h)))
               (setf (ps:@ canvas style left) (ps:@ horizontal inset)
                     (ps:@ canvas style top) (ps:@ vertical inset))
               (align-canvas width height dpr)
               (let ((box (ps:chain canvas (get-bounding-client-rect))))
                 (when (and (> next-cols 2) (< (round (* (ps:@ box width) dpr)) width))
                   (decf next-cols)
                   (decf width device-cell-w))
                 (when (and (> next-rows 1) (< (round (* (ps:@ box height) dpr)) height))
                   (decf next-rows)
                   (decf height device-cell-h))
                 (when (or (/= next-cols (ps:@ horizontal count))
                           (/= next-rows (ps:@ vertical count)))
                   (align-canvas width height dpr)))
               (when (or (/= (ps:@ canvas width) width) (/= (ps:@ canvas height) height))
                 (setf (ps:@ canvas width) width (ps:@ canvas height) height)
                 (draw))
               (let ((size (ps:+ "&columns=" next-cols "&rows=" next-rows
                                 "&width=" device-cell-w "&height=" device-cell-h)))
                 (unless (string= size sent-size)
                   (setf sent-size size)
                   (send "resize" size)))))

           ;; Keyboard, mouse and clipboard events.
           (defun modifiers (event)
             (+ (if (ps:@ event shift-key) 1 0)
                (if (ps:@ event ctrl-key) 2 0)
                (if (ps:@ event alt-key) 4 0)
                (if (ps:@ event meta-key) 8 0)))

           (defun on-key (event)
             (ps:chain event (prevent-default))
             (send "key" (ps:+ "&key=" (encode-u-r-i-component (ps:@ event key))
                               "&mods=" (modifiers event))))

           (defun pointer-position (event)
             (let ((rect (ps:chain canvas (get-bounding-client-rect))))
               (ps:create x (floor (* (- (ps:@ event client-x) (ps:@ rect left))
                                      (/ (ps:@ canvas width) (ps:@ rect width))))
                          y (floor (* (- (ps:@ event client-y) (ps:@ rect top))
                                      (/ (ps:@ canvas height) (ps:@ rect height)))))))
           (defun cell-index (event)
             (let* ((point (pointer-position event))
                    (x (floor (/ (ps:@ point x) device-cell-w)))
                    (y (floor (/ (ps:@ point y) device-cell-h))))
               (+ (max 0 (min x (1- cols))) (* cols (max 0 (min y (1- rows)))))))
           (defun copy-selection ()
             (when (and (< copy-cursor 0) (/= anchor extent))
               (send "copy" (ps:+ "&from=" (min anchor extent) "&to=" (max anchor extent)))))
           (defun report-mouse (event action button)
             (let ((point (pointer-position event)))
               (send "mouse" (ps:+ "&action=" action "&button=" button
                                   "&x=" (ps:@ point x) "&y=" (ps:@ point y)
                                   "&mods=" (modifiers event)))))
           (defun on-down (event)
             (when (and (< copy-cursor 0) (> cols 0) (<= (ps:@ event button) 2))
               (ps:chain event (prevent-default))
               (ps:chain canvas (focus))
               (ps:chain canvas (set-pointer-capture (ps:@ event pointer-id)))
               (setf anchor -1 extent -1)
               (cond
                 ((and tracking (not (ps:@ event shift-key)))
                  ;; Ghostty numbers left, right, middle from 1.
                  (setf pressed (aref (array 1 3 2) (ps:@ event button)))
                  (report-mouse event 0 pressed))
                 ((= (ps:@ event button) 0)
                  (setf anchor (cell-index event) extent anchor dragging t)))
               (draw)))
           (defun on-move (event)
             (cond
               (dragging
                (let ((cell (cell-index event)))
                  (unless (= cell extent)
                    (setf extent cell)
                    (draw))))
               ((or (and pressed (>= tracking 1002))
                    (and (= tracking 1003) (not (ps:@ event shift-key))))
                (report-mouse event 2 pressed))))
           (defun on-up (event)
             (cond
               (dragging
                (setf dragging ps:false extent (cell-index event))
                (when (string= (ps:@ event type) "pointercancel")
                  (setf extent anchor))
                (draw)
                (copy-selection))
               (pressed
                (report-mouse event 1 pressed)
                (setf pressed 0))))
           (defun on-menu (event)
             (when (and tracking (not (ps:@ event shift-key)))
               (ps:chain event (prevent-default))))
           (defun on-wheel (event)
             (ps:chain event (prevent-default))
             (let ((down (> (ps:@ event delta-y) 0)))
               (if (and tracking (not (ps:@ event shift-key)))
                   (report-mouse event 0 (if down 5 4))
                   (send "scroll" (ps:+ "&delta=" (if down 3 -3))))))

           (defun on-paste (event)
             (ps:chain event (prevent-default))
             (let ((text (ps:chain event clipboard-data (get-data "text/plain"))))
               (send "paste" (ps:+ "&text=" (encode-u-r-i-component text)))))

           ;; Page lifetime.
           (defun observe-size (entries)
             (let* ((boxes (ps:@ (aref entries 0) device-pixel-content-box-size))
                    (box (and boxes (aref boxes 0))))
               (if box (fit (ps:@ box inline-size) (ps:@ box block-size)) (fit))))

           (defun listen ()
             (let* ((controller (ps:new (-abort-controller)))
                    (options (ps:create signal (ps:@ controller signal) passive ps:false)))
               (ps:chain canvas (add-event-listener "keydown" on-key options))
               (ps:chain canvas (add-event-listener "pointerdown" on-down options))
               (ps:chain canvas (add-event-listener "pointermove" on-move options))
               (ps:chain canvas (add-event-listener "pointerup" on-up options))
               (ps:chain canvas (add-event-listener "pointercancel" on-up options))
               (ps:chain canvas (add-event-listener "contextmenu" on-menu options))
               (ps:chain canvas (add-event-listener "wheel" on-wheel options))
               (ps:chain canvas (add-event-listener "paste" on-paste options))
               (ps:chain window (add-event-listener "resize" fit options))
               (when (ps:@ window -resize-observer)
                 (setf resize-observer (ps:new (-resize-observer observe-size)))
                 (ps:chain resize-observer
                           (observe node (ps:create box "device-pixel-content-box"))))
               (setf (ps:@ window nyxt-vt-cleanup)
                     (lambda ()
                       (ps:chain controller (abort))
                       (when resize-observer (ps:chain resize-observer (disconnect)))))))

           (defun refit ()
             (rebuild-atlas)
             (fit)
             (draw)
             (setf (ps:@ window nyxt-vt-log)
                   (ps:+ "font " (if (and (ps:@ document fonts)
                                          (ps:chain document fonts (check (face-of (raster-px)))))
                                     "ok" "missing")
                         " " (font-px) "px cell " device-cell-w)))

           (defun boot ()
             (when (ps:@ window nyxt-vt-cleanup)
               (ps:chain window (nyxt-vt-cleanup)))
             (init-gl)
             (setf (ps:@ window nyxt-vt)
                   (ps:create frame frame frame-bytes frame-bytes font-size (ps:lisp size)
                              refit refit text screen-text copy copy-selection
                              frames (lambda () frames) error (lambda () (ps:chain gl (get-error))))
                   (ps:@ window cl-cef-bytes)
                   (lambda (name buffer)
                     (when (string= name "nyxt-terminal-frame") (frame-bytes buffer))))
             (listen)
             (refit)
             (ps:chain canvas (focus))
             (send "ready" ""))

           ;; Wait for the named face, not the immediately available monospace fallback.
           (when gl
             (if (and (ps:@ document fonts) (ps:@ document fonts load))
                 (let* ((timer nil)
                        (loaded (lambda ()
                                  (if timer
                                      (progn (ps:chain window (clear-timeout timer)) (boot))
                                      (refit)))))
                   (setf timer (ps:chain window
                                         (set-timeout (lambda () (setf timer nil) (boot)) 400)))
                   (ps:chain document fonts (load (face-of (raster-px))) (then loaded loaded)))
                 (boot)))))))))

(defmethod on-signal-load-finished ((mode terminal-mode) url title)
  (declare (ignore title))
  (when (screen mode)
    (install-vt-ui mode))
  url)
