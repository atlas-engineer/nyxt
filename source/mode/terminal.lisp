;;;; SPDX-FileCopyrightText: Atlas Engineer LLC
;;;; SPDX-License-Identifier: BSD-3-Clause

(nyxt:define-package :nyxt/mode/terminal
  (:documentation "Package for `terminal-mode' and `terminal-copy-mode'.
The mode runs a shell on a pseudoterminal and emulates it with libghostty-vt.
A WebGL page draws the viewport. The buffer title is the title the program
sets, or the foreground program's name. Keys go to the terminal. C-M-z runs
`toggle-terminal-keys'."))
(in-package :nyxt/mode/terminal)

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
             "F1" :f1
             "F2" :f2
             "F3" :f3
             "F4" :f4
             "F5" :f5
             "F6" :f6
             "F7" :f7
             "F8" :f8
             "F9" :f9
             "F10" :f10
             "F11" :f11
             "F12" :f12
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

(defun ghostty-library-path ()
  "Return the libghostty-vt shared library, or NIL to use the system loader.
`LIBGHOSTTY_VT' names the file when set. Otherwise
`~/.local/lib/libghostty-vt.so.1' is used when it exists."
  (or (let ((path (uiop:getenv "LIBGHOSTTY_VT")))
        (when (and path (plusp (length path)))
          path))
      (let ((path (uiop:merge-pathnames* ".local/lib/libghostty-vt.so.1"
                                         (user-homedir-pathname))))
        (when (probe-file path)
          (uiop:native-namestring path)))))

(defun ensure-library ()
  "Load libghostty-vt.
`LIBGHOSTTY_VT' names the shared library when the loader cannot find it.
A copy in `~/.local/lib' is used when the variable is unset."
  (cl-libghostty:load-library (ghostty-library-path)))

(defun css-color-rgb (color)
  "Return the red, green, and blue of CSS COLOR, or NIL when it is not understood."
  (let ((text (string-downcase (string-trim '(#\space #\tab) (or color "")))))
    (cond
      ((string= text "black") '(0 0 0))
      ((string= text "white") '(255 255 255))
      ((and (= (length text) 4) (char= (char text 0) #\#))
       (let ((value (parse-integer text :start 1 :radix 16 :junk-allowed t)))
         (when value
           (list (* (ldb (byte 4 8) value) 17)
                 (* (ldb (byte 4 4) value) 17)
                 (* (ldb (byte 4 0) value) 17)))))
      ((and (= (length text) 7) (char= (char text 0) #\#))
       (let ((value (parse-integer text :start 1 :radix 16 :junk-allowed t)))
         (when value
           (list (ldb (byte 8 16) value)
                 (ldb (byte 8 8) value)
                 (ldb (byte 8 0) value))))))))

(defun apply-theme-colors (screen)
  "Use the browser theme for SCREEN's default foreground and background.
The previous terminal took these from the theme, so a light theme stays light."
  (let ((theme (theme *browser*)))
    (when theme
      (when-let ((foreground (css-color-rgb (theme:on-background-color theme))))
        (cl-libghostty:terminal-set-color screen :foreground foreground))
      (when-let ((background (css-color-rgb (theme:background-color theme))))
        (cl-libghostty:terminal-set-color screen :background background)))))

(defun configure-scrollback (screen)
  "Keep about 5000 lines, matching the previous terminal's scrollback."
  (cl-libghostty:set-scrollback screen :lines 5000 :bytes (* 32 1024 1024)))

(defun terminal-title (text)
  "Return TEXT as a buffer title.
A blank TEXT names the terminal itself."
  (let ((title (string-trim '(#\space #\tab #\newline #\return)
                            (or text ""))))
    (if (plusp (length title))
        title
        "*Terminal*")))

(defun shell-command-name (mode)
  "Return the file name of the shell MODE starts."
  (file-namestring (first (program-argv mode))))

(defun note-terminal-title (mode text)
  "Set MODE's buffer title from the title TEXT the program chose."
  (when (buffer mode)
    (setf (title-from-program-p mode) t
          (title (buffer mode)) (terminal-title text))))

(defun note-foreground-program (mode)
  "Name MODE's buffer after a foreground program other than its shell."
  (handler-case
      (when-let ((pty (pty mode)))
        (let ((name (terminal:foreground-name pty)))
          (when (and name (not (equal name (foreground-name mode))))
            (setf (foreground-name mode) name
                  (title-from-program-p mode) nil))
          (when (and name
                     (not (title-from-program-p mode))
                     (not (string= name (shell-command-name mode)))
                     (buffer mode)
                     (not (string= name (title (buffer mode)))))
            (setf (title (buffer mode)) name))))
    (error (condition)
      (log:debug "Terminal title was not updated: ~a" condition))))

(defun note-screen-title (mode)
  "Apply a new program title, or the foreground program name."
  (note-foreground-program mode)
  (let ((text (and (screen mode)
                   (cl-libghostty:terminal-title (screen mode)))))
    (when (and (stringp text)
               (plusp (length text))
               (not (equal text (last-program-title mode))))
      (setf (last-program-title mode) text)
      (note-terminal-title mode text))))

(defun browser-key (name)
  "Return the libghostty key for the browser key NAME."
  (or (gethash name *browser-keys*)
      (when (and (= (length name) 1) (alpha-char-p (char name 0)))
        (intern (string (char-upcase (char name 0))) :keyword))
      (when (and (= (length name) 1) (digit-char-p (char name 0)))
        (intern (format nil "DIGIT-~C" (char name 0)) :keyword))
      :unidentified))

(defun put-u16 (octets index value)
  (setf (aref octets index) (logand value #xff)
        (aref octets (1+ index)) (logand (ash value -8) #xff))
  (+ index 2))

(defun put-u32 (octets index value)
  (setf (aref octets index) (logand value #xff)
        (aref octets (+ index 1)) (logand (ash value -8) #xff)
        (aref octets (+ index 2)) (logand (ash value -16) #xff)
        (aref octets (+ index 3)) (logand (ash value -24) #xff))
  (+ index 4))

(defun cell-codepoint (text)
  "Return the first codepoint of TEXT, or a space when TEXT is empty."
  (if (and (stringp text) (plusp (length text)))
      (char-code (char text 0))
      32))

(defun write-rgb (octets index color)
  (setf (aref octets index) (or (first color) 0)
        (aref octets (+ index 1)) (or (second color) 0)
        (aref octets (+ index 2)) (or (third color) 0))
  (+ index 4))

(defun theme-color-rgb (reader fallback)
  "Return the red, green, and blue of the theme color READER, or FALLBACK."
  (let ((theme (and *browser* (theme *browser*))))
    (or (and theme (css-color-rgb (funcall reader theme)))
        fallback)))

(defun cursor-color ()
  "Return the block cursor color."
  (theme-color-rgb #'theme:action-color '(55 168 228)))

(defun cell-flags (cells)
  "Return the style flags of CELLS, or 0 when the cell is unstyled."
  (if (cl-libghostty:cell-styled-p cells)
      (cl-libghostty:cell-style-flags cells)
      0))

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

(defun selection-text (mode from to &key continues-p)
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

(defun show-copy-row (mode copy row)
  "Show ROW at the top of the copy viewport, subject to scrollback limits."
  (cl-libghostty:scroll-to-row (screen mode) row)
  (setf (copy-top copy) (cl-libghostty:terminal-scrollbar (screen mode))
        (packed-columns mode) nil)
  (cl-libghostty:render-state-update (render-state mode) (screen mode)))

(defun marked-text (mode copy)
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

(defun reset-copy-cursor (mode copy)
  "Start at the program cursor or the first visible cell in scrollback."
  (cl-libghostty:render-state-update (render-state mode) (screen mode))
  (multiple-value-bind (x y) (cl-libghostty:render-cursor (render-state mode))
    (setf (copy-top copy) (cl-libghostty:terminal-scrollbar (screen mode))
          (copy-cursor copy) (+ (or x 0) (* (columns mode) (+ (copy-top copy) (or y 0))))
          (copy-anchor copy) nil
          (copy-dirty-p copy) t
          (packed-columns mode) nil))
  (request-frame mode))

(defun copy-row-cells (mode copy row)
  "Point the cell iterator at the visible scrollback row ROW."
  (let ((iterator (row-iterator mode)))
    (cl-libghostty:row-iterator-load (render-state mode) iterator)
    (loop while (cl-libghostty:row-next iterator)
          when (= (- row (copy-top copy)) (cl-libghostty:row-viewport-y iterator))
            return (cl-libghostty:row-cells-load iterator (row-cells mode)))))

(defun copy-line-end (mode copy row)
  "Return the last nonblank column of ROW, counting cells rather than characters."
  (loop with cells = (copy-row-cells mode copy row)
        for x downfrom (1- (columns mode)) to 0
        do (cl-libghostty:cell-select cells x)
        unless (member (cl-libghostty:cell-text cells) '("" " ") :test #'equal)
          return x
        finally (return 0)))

(defun move-copy-cursor (mode copy row column &key page-p (top (copy-top copy)))
  "Move to ROW and COLUMN without moving the program cursor."
  (let* ((rows (rows mode))
         (columns (columns mode))
         (last-row (1- (nth-value 1 (cl-libghostty:terminal-scrollbar (screen mode)))))
         (target (if (eq row :last) last-row (max 0 (min row last-row))))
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
    (setf (copy-cursor copy) (+ (* columns target) (max 0 (min (1- columns) column)))
          (copy-dirty-p copy) t)
    (request-frame mode)))

(defun move-copy-word (mode copy step)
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

(defun write-cell (octets offset cells foreground background cursor-color
                   cursor-p width previous)
  "Pack the current cell of CELLS at OFFSET.
Inverse swaps the resolved colors, which is how `top' draws its header bar.
A cursor cell uses CURSOR-COLOR behind the glyph and BACKGROUND for the glyph,
which is a solid block on an empty cell. Invisible text is packed as a space.
WIDTH is the result of `cl-libghostty:cell-width'. A spacer after a wide character repeats
PREVIOUS so the page can draw the right half of that glyph."
  (let ((fore (or (cl-libghostty:cell-foreground cells) foreground))
        (back (or (cl-libghostty:cell-background cells) background))
        (flags (cell-flags cells))
        (text (case width
                (:spacer-tail previous)
                (:spacer-head "")
                (otherwise (cl-libghostty:cell-text cells)))))
    (when (plusp (logand flags cl-libghostty:+style-inverse+))
      (rotatef fore back))
    (when cursor-p
      (setf fore background
            back cursor-color))
    (when (plusp (logand flags cl-libghostty:+style-invisible+))
      (setf text ""))
    (put-u32 octets offset (cell-codepoint text))
    (write-rgb octets (+ offset 4) fore)
    (setf (aref octets (+ offset 7))
          (logior (if (eq width :spacer-tail) 8 0)
                  (if (plusp (logand flags cl-libghostty:+style-underline-mask+))
                      1
                      0)
                  (if (plusp (logand flags cl-libghostty:+style-bold+))
                      2
                      0)))
    (write-rgb octets (+ offset 8) back)))

(defun ensure-frame-octets (mode needed)
  "Return MODE's frame vector, growing it to at least NEEDED bytes."
  (let ((octets (frame-octets mode)))
    (unless (and octets (>= (length octets) needed))
      (setf octets (make-array needed :element-type '(unsigned-byte 8)
                               :initial-element 0)
            (frame-octets mode) octets))
    octets))

(defun write-frame-header (octets columns rows cursor-x cursor-y cursor-visible)
  "Write the grid size and cursor at the start of OCTETS.
The cursor cell itself is recolored by `write-cell'."
  (put-u16 octets 0 columns)
  (put-u16 octets 2 rows)
  (put-u16 octets 4 (or cursor-x #xffff))
  (put-u16 octets 6 (or cursor-y #xffff))
  (setf (aref octets 8) (if cursor-visible 1 0)))

(defun pack-row (mode octets base y columns foreground background cursor
                 cursor-x cursor-y cursor-visible)
  "Pack viewport row Y into OCTETS starting at BASE."
  (cl-libghostty:row-cells-load (row-iterator mode) (row-cells mode))
  (loop with previous = ""
        with cursor-row-p = (and cursor-visible cursor-x cursor-y (= y cursor-y)
                                 (not (active-copy-mode mode)))
        for x below columns
        for width = (progn
                      (cl-libghostty:cell-select (row-cells mode) x)
                      (cl-libghostty:cell-width (row-cells mode)))
        do (write-cell octets (+ base (* x 12)) (row-cells mode)
                       foreground background cursor
                       (and cursor-row-p (= x cursor-x))
                       width previous)
           (setf previous
                 (if (eq width :wide)
                     (or (cl-libghostty:cell-text (row-cells mode)) "")
                     ""))))

(defun pack-viewport (mode)
  "Pack MODE's whole viewport into its frame vector.
Return the number of bytes used. Byte 9 is 0, so the page replaces every row.
The vector starts with the grid size and the cursor, then one 12-byte cell:
codepoint, foreground, background. `packed-columns' records that the page can
accept a later partial frame of this size."
  (let* ((state (render-state mode))
         (columns (or (cl-libghostty:render-columns state) (columns mode)))
         (rows (or (cl-libghostty:render-rows state) (rows mode)))
         (needed (+ 16 (* columns rows 12)))
         (octets (ensure-frame-octets mode needed)))
    (fill octets 0 :end needed)
    (multiple-value-bind (cursor-x cursor-y cursor-visible)
        (cl-libghostty:render-cursor state)
      (write-frame-header octets columns rows cursor-x cursor-y cursor-visible)
      (let ((foreground (or (cl-libghostty:render-foreground state)
                            '(255 255 255)))
            (background (or (cl-libghostty:render-background state)
                            '(0 0 0)))
            (cursor (cursor-color)))
        (cl-libghostty:row-iterator-load state (row-iterator mode))
        (loop while (cl-libghostty:row-next (row-iterator mode))
              for y = (cl-libghostty:row-viewport-y (row-iterator mode))
              when (and y (<= 0 y (1- rows)))
                do (pack-row mode octets (+ 16 (* y columns 12)) y columns
                             foreground background cursor
                             cursor-x cursor-y cursor-visible))))
    (setf (frame-length mode) needed
          (packed-columns mode) columns
          (packed-rows mode) rows)
    needed))

(defun pack-rows (mode ys)
  "Pack viewport rows YS into MODE's frame as a partial update.
Return the number of bytes used. Byte 9 is 1 and offset 10 holds the row
count. Each row is a viewport y, two pad bytes, then one 12-byte cell per
column. YS are unique viewport rows. A row the iterator does not yield is
left out and the count is the number of rows actually written."
  (let* ((state (render-state mode))
         (columns (or (cl-libghostty:render-columns state) (columns mode)))
         (rows (or (cl-libghostty:render-rows state) (rows mode)))
         (stride (+ 4 (* columns 12)))
         (needed (+ 16 (* (length ys) stride)))
         (octets (ensure-frame-octets mode needed)))
    (fill octets 0 :end needed)
    (multiple-value-bind (cursor-x cursor-y cursor-visible)
        (cl-libghostty:render-cursor state)
      (write-frame-header octets columns rows cursor-x cursor-y cursor-visible)
      (setf (aref octets 9) 1)
      (let ((foreground (or (cl-libghostty:render-foreground state)
                            '(255 255 255)))
            (background (or (cl-libghostty:render-background state)
                            '(0 0 0)))
            (cursor (cursor-color))
            (written 0)
            (offset 16))
        (cl-libghostty:row-iterator-load state (row-iterator mode))
        (loop while (cl-libghostty:row-next (row-iterator mode))
              for y = (cl-libghostty:row-viewport-y (row-iterator mode))
              when (and y (<= 0 y (1- rows)) (member y ys))
                do (put-u16 octets offset y)
                   (pack-row mode octets (+ offset 4) y columns
                             foreground background cursor
                             cursor-x cursor-y cursor-visible)
                   (incf written)
                   (incf offset stride))
        (put-u16 octets 10 written)
        (setf (frame-length mode) offset)))
    (frame-length mode)))

(defun frame-script (b64)
  "Return the script that delivers the viewport B64 to the page."
  (ps:ps
    (when (ps:@ window nyxt-vt)
      (ps:chain window nyxt-vt (frame (ps:lisp b64))))))

(defun send-viewport (mode)
  "Send MODE's packed viewport to its page.
Return T when the page was sent the frame."
  (let ((buffer (buffer mode))
        (octets (frame-octets mode))
        (used (frame-length mode)))
    (when (and buffer (find buffer (buffer-list) :test #'eq) (plusp used))
      ;; Shared memory skips the base64 script. An older libcl-cef has no
      ;; such call, and the page still accepts the script.
      (unless (ffi-buffer-post-bytes buffer "nyxt-terminal-frame" octets :end used)
        (ffi-buffer-evaluate-javascript-async
         buffer
         (frame-script
          (cl-base64:usb8-array-to-base64-string
           (make-array used :element-type '(unsigned-byte 8) :displaced-to octets)
           :columns 0))))
      (incf (frames mode))
      t)))

(defun request-frame (mode)
  "Wake MODE's frame thread. The caller holds MODE's lock."
  (setf (frame-requested-p mode) t)
  (bt:condition-notify (frame-cond mode)))

(defun frame-loop (mode)
  "Publish a viewport when the emulator changes.
The first change is drawn immediately. Changes that arrive in the same
sixtieth of a second share the next frame."
  (let ((next 0))
    (loop
      (bt:with-lock-held ((lock mode))
        (unless (running-p mode)
          (return))
        (unless (frame-requested-p mode)
          (bt:condition-wait (frame-cond mode) (lock mode) :timeout 0.05))
        (unless (running-p mode)
          (return))
        (setf (frame-requested-p mode) nil))
      (let ((now (get-internal-real-time)))
        (when (< now next)
          (sleep (/ (- next now) internal-time-units-per-second))))
      (bt:with-lock-held ((lock mode))
        (setf (frame-requested-p mode) nil))
      (handler-case (publish-frame mode)
        (error (condition)
          (log:debug "Terminal frame failed: ~a" condition)))
      (setf next (+ (get-internal-real-time)
                    (floor internal-time-units-per-second 60))))))

(defun feed-octets (mode octets)
  "Write OCTETS into MODE's emulator and count them."
  (when (plusp (length octets))
    (let ((started (get-internal-real-time)))
      (bt:with-lock-held ((lock mode))
        (when (screen mode)
          (cl-libghostty:terminal-write (screen mode) octets)
          (incf (bytes-in mode) (length octets))
          (incf (write-ticks mode) (- (get-internal-real-time) started))
          (request-frame mode))))))

(defun accept-output (mode octets)
  "Emulate OCTETS from the pseudoterminal."
  (feed-octets mode octets))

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

(defparameter *default-font-size* 14
  "Terminal face size in CSS pixels.")

(defun vt-script (buffer)
  "Return the script that draws BUFFER's viewport with WebGL."
  (let* ((theme (theme *browser*))
         (mode (find-mode buffer 'terminal-mode))
         (font-size (if mode (font-size mode) *default-font-size*)))
    (ps:ps
      ((lambda ()
         (let* ((buffer-id (ps:lisp (id buffer)))
                (font-family (ps:lisp (or (theme:monospace-font-family theme)
                                          "DejaVu Sans Mono")))
                (face "")
                (node (ps:chain document (get-element-by-id "terminal")))
                (canvas (ps:chain document (get-element-by-id "screen")))
                (gl nil)
                (atlas nil)
                (instance-buffer nil)
                (instance-floats nil)
                (grid-location nil)
                (selection-location nil)
                (copy-cursor-location nil)
                (copy-cursor -1)
                (anchor -1)
                (extent -1)
                (dragging ps:false)
                (tracking 0)
                (pressed 0)
                (cols 0)
                (rows 0)
                (sent-size "")
                (resize-observer nil)
                (frames 0)
                (screen-lines (array))
                (css-cell-w 8)
                (css-cell-h 18)
                (device-cell-w 8)
                (device-cell-h 18)
                (atlas-font "")
                (atlas-pad 1)
                (glyph-baseline 12)
                (quad-buffer nil)
                (atlas-sampler-location nil)
                (bg-r (ps:lisp (let ((rgb (or (and theme
                                                   (css-color-rgb
                                                    (theme:background-color theme)))
                                              '(248 248 248))))
                                 (/ (first rgb) 255.0))))
                (bg-g (ps:lisp (let ((rgb (or (and theme
                                                   (css-color-rgb
                                                    (theme:background-color theme)))
                                              '(248 248 248))))
                                 (/ (second rgb) 255.0))))
                (bg-b (ps:lisp (let ((rgb (or (and theme
                                                   (css-color-rgb
                                                    (theme:background-color theme)))
                                              '(248 248 248))))
                                 (/ (third rgb) 255.0))))
                (atlas-grid-location nil)
                (atlas-inset-location nil)
                (gl-program nil)
                (vertex (ps:lisp *vertex-shader*))
                (fragment (ps:lisp *fragment-shader*)))
           (defun send (action query)
             (ps:chain window
                       (fetch (ps:+ "nyxt-terminal://session/" action "?" query)
                              (ps:create mode "no-cors"))))
           (defun quoted-family ()
             (let* ((family (or font-family "DejaVu Sans Mono"))
                    (first (if (>= (ps:chain family (index-of ",")) 0)
                               (aref (ps:chain family (split ",")) 0)
                               family)))
               (ps:chain (ps:chain first (trim)) (split "\"") (join ""))))
           (defun face-of (px)
             (ps:+ px "px \"" (quoted-family) "\""))
           (defun font-of (px)
             (ps:+ (face-of px) ", monospace"))
           (defun font-px ()
             (let ((size (or (and (ps:@ window nyxt-vt)
                                  (ps:@ window nyxt-vt font-size))
                             (ps:lisp font-size))))
               (ps:chain -math
                         (max 6 (ps:chain -math
                                          (min 72 (ps:chain -math (round size))))))))
           (defun use-atlas-font (ctx)
             (setf (ps:@ ctx font) atlas-font
                   (ps:@ ctx text-align) "left"
                   (ps:@ ctx text-baseline) "alphabetic"
                   (ps:@ ctx font-kerning) "none"
                   (ps:@ ctx letter-spacing) "0px"
                   (ps:@ ctx image-smoothing-enabled) ps:false))
           (defun wide-p (cp)
             (or (and (>= cp #x1100) (<= cp #x115f))
                 (and (>= cp #x2e80) (<= cp #xa4cf))
                 (and (>= cp #xac00) (<= cp #xd7a3))
                 (and (>= cp #xf900) (<= cp #xfaff))
                 (and (>= cp #xfe10) (<= cp #xfe6f))
                 (and (>= cp #xff00) (<= cp #xff60))
                 (and (>= cp #x1f300) (<= cp #x1f64f))
                 (and (>= cp #x1f900) (<= cp #x1f9ff))))
           (defun box-mask (cp)
             (cond ((= cp #x2500) 3) ((= cp #x2501) 3) ((= cp #x2550) 3)
                   ((= cp #x2502) 12) ((= cp #x2503) 12) ((= cp #x2551) 12)
                   ((= cp #x250c) 10) ((= cp #x2554) 10) ((= cp #x256d) 10)
                   ((= cp #x2510) 9) ((= cp #x2557) 9) ((= cp #x256e) 9)
                   ((= cp #x2514) 6) ((= cp #x255a) 6) ((= cp #x2570) 6)
                   ((= cp #x2518) 5) ((= cp #x255d) 5) ((= cp #x256f) 5)
                   ((= cp #x251c) 14) ((= cp #x2560) 14)
                   ((= cp #x2524) 13) ((= cp #x2563) 13)
                   ((= cp #x252c) 11) ((= cp #x2566) 11)
                   ((= cp #x2534) 7) ((= cp #x2569) 7)
                   ((= cp #x253c) 15) ((= cp #x256c) 15)
                   (t 0)))
           (defun draw-box (ctx cp x y w h)
             (let ((mask (box-mask cp))
                   (thickness (ps:chain -math (max 1 (ps:chain -math (round (/ (ps:chain -math (min w h)) 8))))))
                   (mid-x (ps:chain -math (floor (+ x (/ w 2)))))
                   (mid-y (ps:chain -math (floor (+ y (/ h 2))))))
               (cond ((> mask 0)
                      (let ((left (ps:chain -math (floor (- (+ y (/ h 2)) (/ thickness 2)))))
                            (top (ps:chain -math (floor (- (+ x (/ w 2)) (/ thickness 2))))))
                        (setf (ps:@ ctx fill-style) "#000000")
                        (when (> (logand mask 1) 0)
                          (ps:chain ctx (fill-rect x left (- mid-x x) thickness)))
                        (when (> (logand mask 2) 0)
                          (ps:chain ctx (fill-rect mid-x left (- (+ x w) mid-x) thickness)))
                        (when (> (logand mask 4) 0)
                          (ps:chain ctx (fill-rect top y thickness (- mid-y y))))
                        (when (> (logand mask 8) 0)
                          (ps:chain ctx (fill-rect top mid-y thickness (- (+ y h) mid-y)))))
                      t)
                     ((= cp #x2588)
                      (setf (ps:@ ctx fill-style) "#000000")
                      (ps:chain ctx (fill-rect x y w h))
                      t)
                     ((= cp #x2580)
                      (setf (ps:@ ctx fill-style) "#000000")
                      (ps:chain ctx (fill-rect x y w (- mid-y y)))
                      t)
                     ((= cp #x2584)
                      (setf (ps:@ ctx fill-style) "#000000")
                      (ps:chain ctx (fill-rect x mid-y w (- (+ y h) mid-y)))
                      t)
                     ((= cp #x258c)
                      (setf (ps:@ ctx fill-style) "#000000")
                      (ps:chain ctx (fill-rect x y (- mid-x x) h))
                      t)
                     ((= cp #x2590)
                      (setf (ps:@ ctx fill-style) "#000000")
                      (ps:chain ctx (fill-rect mid-x y (- (+ x w) mid-x) h))
                      t)
                     ((and (>= cp #x2591) (<= cp #x2593))
                      (setf (ps:@ ctx fill-style)
                            (cond ((= cp #x2591) "#c0c0c0")
                                  ((= cp #x2592) "#808080")
                                  (t "#404040")))
                      (ps:chain ctx (fill-rect x y w h))
                      t)
                     (t ps:false))))
           (defun paint-glyph (ctx ch x y w h)
             (let* ((cp (ps:chain ch (code-point-at 0)))
                    (x0 (ps:chain -math (round (+ x atlas-pad))))
                    (y0 (ps:chain -math (round (+ y atlas-pad))))
                    (cw (ps:chain -math (max 1 (- w (* atlas-pad 2)))))
                    (content-h (ps:chain -math (max 1 (- h (* atlas-pad 2))))))
               (ps:chain ctx (save))
               (ps:chain ctx (begin-path))
               (ps:chain ctx (rect x y w h))
               (ps:chain ctx (clip))
               (setf (ps:@ ctx fill-style) "#ffffff")
               (ps:chain ctx (fill-rect x y w h))
               (unless (draw-box ctx cp x0 y0 cw content-h)
                 (setf (ps:@ ctx fill-style) "#000000")
                 (ps:chain ctx (fill-text ch x0 (ps:chain -math (round (+ y0 glyph-baseline))))))
               (ps:chain ctx (restore))))
           ;; DejaVu Sans Mono's advance is 1233/2048 em. At 12px that is 7.22 device
           ;; pixels, and ceiling it to 8 leaves a gap between every letter.
           ;; Nudge the raster size so the advance lands on a whole pixel.
           (defun measure ()
             (let* ((dpr (or (ps:@ window device-pixel-ratio) 1))
                    (px (ps:chain -math (max 1 (ps:chain -math (round (* (font-px) dpr))))))
                    (probe (ps:chain (ps:chain document (create-element "canvas"))
                                     (get-context "2d")))
                    (fitted px)
                    (advance 0)
                    (slot 8)
                    (metrics nil)
                    (ascent px)
                    (descent 2))
               (setf (ps:@ probe text-baseline) "alphabetic"
                     (ps:@ probe font-kerning) "none"
                     (ps:@ probe letter-spacing) "0px"
                     (ps:@ probe font) (font-of fitted)
                     advance (or (ps:@ (ps:chain probe (measure-text "M")) width) 0)
                     slot (ps:chain -math
                                    (max 1 (ps:chain -math
                                                     (round (if (> advance 0) advance 8))))))
               (when (and (> advance 0)
                          (> (ps:chain -math (abs (- advance slot))) 0.05))
                 (setf fitted (* fitted (/ slot advance))
                       (ps:@ probe font) (font-of fitted)
                       advance (or (ps:@ (ps:chain probe (measure-text "M")) width) 0))
                 (when (> advance 0)
                   (setf fitted (* fitted (/ slot advance))
                         (ps:@ probe font) (font-of fitted)
                         advance (or (ps:@ (ps:chain probe (measure-text "M")) width) 0))))
               (setf metrics (ps:chain probe (measure-text "M"))
                     atlas-font (ps:@ probe font)
                     device-cell-w (ps:chain -math
                                            (max 1 (ps:chain -math
                                                             (round (or (ps:@ metrics width)
                                                                        slot)))))
                     ascent (ps:chain -math
                                      (round (or (ps:@ metrics font-bounding-box-ascent)
                                                 (* px 0.8))))
                     descent (ps:chain -math
                                       (ceil (or (ps:@ metrics font-bounding-box-descent)
                                                 (* px 0.2))))
                     glyph-baseline (ps:chain -math (max 1 ascent))
                     device-cell-h (ps:chain -math (max px (+ glyph-baseline descent)))
                     css-cell-w (/ device-cell-w dpr)
                     css-cell-h (/ device-cell-h dpr))))
           (defun compile-shader (type source)
             (let ((shader (ps:chain gl (create-shader type))))
               (ps:chain gl (shader-source shader source))
               (ps:chain gl (compile-shader shader))
               shader))
           (defun bind-atlas-metrics ()
             (when (and atlas atlas-grid-location)
               (ps:chain gl (uniform2f atlas-grid-location
                                       (ps:@ atlas cols)
                                       (ps:@ atlas rows)))
               (when atlas-inset-location
                 (ps:chain gl (uniform2f atlas-inset-location
                                         (/ (ps:@ atlas pad) (ps:@ atlas cell-w))
                                         (/ (ps:@ atlas pad) (ps:@ atlas cell-h)))))))
           (defun build-atlas (cell-w cell-h)
             (let* ((atlas-cols 16)
                    (atlas-rows 32)
                    (drawn 95)
                    (full-w (+ cell-w (* atlas-pad 2)))
                    (full-h (+ cell-h (* atlas-pad 2)))
                    (sheet (ps:chain document (create-element "canvas")))
                    (ctx nil)
                    (texture (ps:chain gl (create-texture))))
               (setf (ps:@ sheet width) (* atlas-cols full-w)
                     (ps:@ sheet height) (* atlas-rows full-h)
                     (ps:@ sheet style position) "fixed"
                     (ps:@ sheet style left) "-10000px"
                     (ps:@ sheet style top) "0"
                     ctx (ps:chain sheet (get-context "2d" (ps:create alpha ps:false))))
               (unless (ps:@ sheet parent-node)
                 (ps:chain document body (append-child sheet)))
               (use-atlas-font ctx)
               (setf (ps:@ ctx fill-style) "#ffffff")
               (ps:chain ctx (fill-rect 0 0 (ps:@ sheet width) (ps:@ sheet height)))
               (loop for i from 0 below drawn
                     for column = (ps:rem i atlas-cols)
                     for row = (ps:chain -math (floor (/ i atlas-cols)))
                     do (paint-glyph ctx
                                     (ps:chain -string (from-char-code (+ 32 i)))
                                     (* column full-w)
                                     (* row full-h)
                                     full-w
                                     full-h))
               (ps:chain gl (bind-texture (ps:@ gl "TEXTURE_2D") texture))
               (ps:chain gl (pixel-storei (ps:@ gl "UNPACK_FLIP_Y_WEBGL") ps:false))
               (ps:chain gl (pixel-storei (ps:@ gl "UNPACK_PREMULTIPLY_ALPHA_WEBGL") ps:false))
               (ps:chain gl (tex-image2-d (ps:@ gl "TEXTURE_2D") 0 (ps:@ gl "RGBA")
                                          (ps:@ gl "RGBA") (ps:@ gl "UNSIGNED_BYTE")
                                          sheet))
               (setf (ps:@ window nyxt-vt-log)
                     (ps:+ "atlas " (ps:@ sheet width) "x" (ps:@ sheet height)
                           " err " (ps:chain gl (get-error))))
               (ps:chain gl (tex-parameteri (ps:@ gl "TEXTURE_2D")
                                            (ps:@ gl "TEXTURE_MIN_FILTER")
                                            (ps:@ gl "NEAREST")))
               (ps:chain gl (tex-parameteri (ps:@ gl "TEXTURE_2D")
                                            (ps:@ gl "TEXTURE_MAG_FILTER")
                                            (ps:@ gl "NEAREST")))
               (ps:chain gl (tex-parameteri (ps:@ gl "TEXTURE_2D")
                                            (ps:@ gl "TEXTURE_WRAP_S")
                                            (ps:@ gl "CLAMP_TO_EDGE")))
               (ps:chain gl (tex-parameteri (ps:@ gl "TEXTURE_2D")
                                            (ps:@ gl "TEXTURE_WRAP_T")
                                            (ps:@ gl "CLAMP_TO_EDGE")))
               (ps:create texture texture
                          cols atlas-cols
                          rows atlas-rows
                          ctx ctx
                          sheet sheet
                          cell-w full-w
                          cell-h full-h
                          pad atlas-pad
                          count drawn
                          glyphs (ps:create)
                          wide (ps:create))))
           (defun glyph-index (cp half)
             (cond
               ((and (>= cp 32) (<= cp 126)) (- cp 32))
               ((not atlas) 31)
               (t (let ((known (aref (ps:@ atlas glyphs) cp)))
                    (if (not (eql known undefined))
                        (+ known (if (and half (aref (ps:@ atlas wide) cp)) half 0))
                        (if (>= (ps:@ atlas count) (* (ps:@ atlas cols) (ps:@ atlas rows)))
                            31
                            (let* ((index (ps:@ atlas count))
                                   (column (ps:rem index (ps:@ atlas cols)))
                                   (row (ps:chain -math (floor (/ index (ps:@ atlas cols)))))
                                   (span (and (wide-p cp)
                                              (< column (1- (ps:@ atlas cols)))
                                              (< (+ index 1)
                                                 (* (ps:@ atlas cols) (ps:@ atlas rows))))))
                              (setf (aref (ps:@ atlas glyphs) cp) index
                                    (ps:@ atlas count) (+ index (if span 2 1)))
                              (when span
                                (setf (aref (ps:@ atlas wide) cp) t))
                              (let* ((x (* column (ps:@ atlas cell-w)))
                                     (y (* row (ps:@ atlas cell-h)))
                                     (ch (ps:chain -string (from-code-point cp))))
                                (use-atlas-font (ps:@ atlas ctx))
                                (if span
                                    (paint-glyph (ps:@ atlas ctx) ch x y
                                                 (* (ps:@ atlas cell-w) 2)
                                                 (ps:@ atlas cell-h))
                                    (paint-glyph (ps:@ atlas ctx) ch x y
                                                 (ps:@ atlas cell-w)
                                                 (ps:@ atlas cell-h))))
                              (ps:chain gl (bind-texture (ps:@ gl "TEXTURE_2D")
                                                        (ps:@ atlas texture)))
                              (ps:chain gl (pixel-storei (ps:@ gl "UNPACK_FLIP_Y_WEBGL") ps:false))
                              (ps:chain gl (tex-image2-d (ps:@ gl "TEXTURE_2D") 0
                                                        (ps:@ gl "RGBA")
                                                        (ps:@ gl "RGBA")
                                                        (ps:@ gl "UNSIGNED_BYTE")
                                                        (ps:@ atlas sheet)))
                              (+ index (if (and span half) half 0)))))))))
           (defun init-gl ()
             (setf gl (ps:chain canvas
                                (get-context "webgl2"
                                             (ps:create antialias ps:false
                                                        alpha t
                                                        preserve-drawing-buffer t))))
             (when gl
               (let* ((program (ps:chain gl (create-program)))
                      (quad (ps:new (-float32-array (array 0 0 1 0 0 1
                                                          0 1 1 0 1 1))))
                      (dpr (or (ps:@ window device-pixel-ratio) 1)))
                 (ps:chain gl (attach-shader
                               program
                               (compile-shader (ps:@ gl "VERTEX_SHADER") vertex)))
                 (ps:chain gl (attach-shader
                               program
                               (compile-shader (ps:@ gl "FRAGMENT_SHADER") fragment)))
                 (ps:chain gl (link-program program))
                 (setf (ps:@ window nyxt-vt-log)
                       (ps:chain gl (get-program-info-log program)))
                 (ps:chain gl (use-program program))
                 (setf instance-buffer (ps:chain gl (create-buffer))
                       quad-buffer (ps:chain gl (create-buffer))
                       atlas (build-atlas device-cell-w device-cell-h)
                       grid-location (ps:chain gl (get-uniform-location program "grid"))
                       selection-location (ps:chain gl (get-uniform-location program "selection"))
                       copy-cursor-location (ps:chain gl (get-uniform-location program "copyCursor"))
                       gl-program program
                       atlas-grid-location (ps:chain gl (get-uniform-location program "atlasGrid"))
                       atlas-inset-location (ps:chain gl (get-uniform-location program "atlasInset")))
                 (bind-atlas-metrics)
                 (ps:chain gl (uniform1i (ps:chain gl (get-uniform-location program "atlas")) 0))
                 (ps:chain gl (bind-buffer (ps:@ gl "ARRAY_BUFFER") quad-buffer))
                 (ps:chain gl (buffer-data (ps:@ gl "ARRAY_BUFFER") quad
                                           (ps:@ gl "STATIC_DRAW")))
                 (ps:chain gl (enable-vertex-attrib-array 0))
                 (ps:chain gl (vertex-attrib-pointer 0 2 (ps:@ gl "FLOAT") ps:false 0 0))
                 (ps:chain gl (bind-buffer (ps:@ gl "ARRAY_BUFFER") instance-buffer))
                 (ps:chain gl (enable-vertex-attrib-array 1))
                 (ps:chain gl (enable-vertex-attrib-array 2))
                 (ps:chain gl (enable-vertex-attrib-array 3))
                 (ps:chain gl (enable-vertex-attrib-array 4))
                 (ps:chain gl (vertex-attrib-pointer 1 1 (ps:@ gl "FLOAT") ps:false 32 0))
                 (ps:chain gl (vertex-attrib-pointer 2 3 (ps:@ gl "FLOAT") ps:false 32 4))
                 (ps:chain gl (vertex-attrib-pointer 3 3 (ps:@ gl "FLOAT") ps:false 32 16))
                 (ps:chain gl (vertex-attrib-pointer 4 1 (ps:@ gl "FLOAT") ps:false 32 28))
                 (ps:chain gl (vertex-attrib-divisor 1 1))
                 (ps:chain gl (vertex-attrib-divisor 2 1))
                 (ps:chain gl (vertex-attrib-divisor 3 1))
                 (ps:chain gl (vertex-attrib-divisor 4 1))
                 (ps:chain gl (active-texture (ps:@ gl "TEXTURE0")))
                 (ps:chain gl (bind-texture (ps:@ gl "TEXTURE_2D") (ps:@ atlas texture))))))
           (defun draw ()
             (when (and gl gl-program atlas quad-buffer (ps:> cols 0) (ps:> rows 0))
               (ps:chain gl (use-program gl-program))
               (ps:chain gl (active-texture (ps:@ gl "TEXTURE0")))
               (ps:chain gl (bind-texture (ps:@ gl "TEXTURE_2D") (ps:@ atlas texture)))
               (ps:chain gl (bind-buffer (ps:@ gl "ARRAY_BUFFER") quad-buffer))
               (ps:chain gl (enable-vertex-attrib-array 0))
               (ps:chain gl (vertex-attrib-pointer 0 2 (ps:@ gl "FLOAT") ps:false 0 0))
               (ps:chain gl (bind-buffer (ps:@ gl "ARRAY_BUFFER") instance-buffer))
               (ps:chain gl (enable-vertex-attrib-array 1))
               (ps:chain gl (enable-vertex-attrib-array 2))
               (ps:chain gl (enable-vertex-attrib-array 3))
               (ps:chain gl (enable-vertex-attrib-array 4))
               (ps:chain gl (vertex-attrib-pointer 1 1 (ps:@ gl "FLOAT") ps:false 32 0))
               (ps:chain gl (vertex-attrib-pointer 2 3 (ps:@ gl "FLOAT") ps:false 32 4))
               (ps:chain gl (vertex-attrib-pointer 3 3 (ps:@ gl "FLOAT") ps:false 32 16))
               (ps:chain gl (vertex-attrib-pointer 4 1 (ps:@ gl "FLOAT") ps:false 32 28))
               (ps:chain gl (vertex-attrib-divisor 1 1))
               (ps:chain gl (vertex-attrib-divisor 2 1))
               (ps:chain gl (vertex-attrib-divisor 3 1))
               (ps:chain gl (vertex-attrib-divisor 4 1))
               (bind-atlas-metrics)
               (ps:chain gl (viewport 0 0 (ps:@ canvas width) (ps:@ canvas height)))
               (ps:chain gl (clear-color bg-r bg-g bg-b 1))
               (ps:chain gl (clear (ps:@ gl "COLOR_BUFFER_BIT")))
               ;; Keep each cell at its device size. Stretching the previous
               ;; grid into the new canvas clips the left column and jumps.
               (let ((grid-w (* cols device-cell-w))
                     (grid-h (* rows device-cell-h)))
                 (ps:chain gl (viewport 0
                                        (- (ps:@ canvas height) grid-h)
                                        grid-w
                                        grid-h)))
               (ps:chain gl (uniform2f grid-location cols rows))
               (ps:chain gl (uniform1i copy-cursor-location copy-cursor))
               (ps:chain gl (uniform2i selection-location (min anchor extent)
                                       (if (or (< anchor 0) (= anchor extent))
                                           -1 (max anchor extent))))
               (ps:chain gl (draw-arrays-instanced (ps:@ gl "TRIANGLES") 0 6 (* cols rows)))))
           (defun decode (b64)
             (if (ps:@ -uint8-array from-base64)
                 (ps:chain -uint8-array (from-base64 b64))
                 (let* ((binary ((ps:@ window atob) b64))
                        (bytes (ps:new (-uint8-array (ps:@ binary length)))))
                   (loop for i from 0 below (ps:@ binary length)
                         do (setf (aref bytes i) (ps:chain binary (char-code-at i))))
                   bytes)))
           (defun store-cell (view base index)
             (let* ((cp (ps:chain view (get-uint32 base t)))
                    (flags (ps:chain view (get-uint8 (+ base 7))))
                    (origin (* index 8)))
               (setf (aref instance-floats origin)
                     (glyph-index cp (if (> (logand flags 8) 0) 1 0))
                     (aref instance-floats (+ origin 1))
                     (/ (ps:chain view (get-uint8 (+ base 4))) 255)
                     (aref instance-floats (+ origin 2))
                     (/ (ps:chain view (get-uint8 (+ base 5))) 255)
                     (aref instance-floats (+ origin 3))
                     (/ (ps:chain view (get-uint8 (+ base 6))) 255)
                     (aref instance-floats (+ origin 4))
                     (/ (ps:chain view (get-uint8 (+ base 8))) 255)
                     (aref instance-floats (+ origin 5))
                     (/ (ps:chain view (get-uint8 (+ base 9))) 255)
                     (aref instance-floats (+ origin 6))
                     (/ (ps:chain view (get-uint8 (+ base 10))) 255)
                     (aref instance-floats (+ origin 7))
                     (logand flags 3))
               (if (> (logand flags 8) 0) "" (ps:chain -string (from-code-point cp)))))
           (defun join-screen ()
             (if (> (ps:@ screen-lines length) 0)
                 (let ((newline (ps:lisp (string #\Newline))))
                   (ps:+ (ps:chain screen-lines (join newline)) newline))
                 ""))
           (defun apply-rows (view byte-length n-cols n-rows)
             ;; A partial frame patches rows the page already has. A different
             ;; grid size is ignored so a resize cannot paint a short row over
             ;; the new screen.
             (when (and (= n-cols cols)
                        (= n-rows rows)
                        instance-floats
                        (= (ps:@ screen-lines length) rows))
               (let ((row-count (ps:chain view (get-uint16 10 t)))
                     (stride (+ 4 (* n-cols 12))))
                 (ps:chain gl (bind-buffer (ps:@ gl "ARRAY_BUFFER") instance-buffer))
                 (loop for r from 0 below row-count
                       for record = (+ 16 (* r stride))
                       when (<= (+ record stride) byte-length)
                         do (let ((y (ps:chain view (get-uint16 record t)))
                                  (chars (array)))
                              (when (and (>= y 0) (< y rows))
                                (loop for x from 0 below n-cols
                                      do (ps:chain chars
                                                   (push (store-cell
                                                          view
                                                          (+ record 4 (* x 12))
                                                          (+ (* y n-cols) x)))))
                                (setf (aref screen-lines y)
                                      (ps:chain chars (join "")))
                                (ps:chain gl
                                          (buffer-sub-data
                                           (ps:@ gl "ARRAY_BUFFER")
                                           (* y n-cols 32)
                                           (ps:chain instance-floats
                                                     (subarray (* y n-cols 8)
                                                               (* (+ y 1)
                                                                  n-cols 8))))))))
                 (draw)
                 (incf frames))))
           (defun paint-frame (view byte-length)
             (when gl
               (let* ((n-cols (ps:chain view (get-uint16 0 t)))
                      (n-rows (ps:chain view (get-uint16 2 t)))
                      (count (* n-cols n-rows)))
                 (if (= (ps:chain view (get-uint8 8)) 2)
                     (setf copy-cursor (ps:chain view (get-uint32 4 t))
                           anchor (ps:chain view (get-int32 12 t))
                           extent copy-cursor
                           tracking 0
                           pressed 0
                           dragging ps:false)
                     (progn
                       (setf copy-cursor -1
                             tracking (ps:chain view (get-uint16 12 t)))
                       (unless dragging
                         (setf anchor -1 extent -1))))
                 (setf (ps:@ canvas style cursor) (if (> tracking 0) "default" "text"))
                 (if (= (ps:chain view (get-uint8 9)) 1)
                     (apply-rows view byte-length n-cols n-rows)
                     (progn
                       (when (or (null instance-floats)
                                 (< (ps:@ instance-floats length) (* count 8)))
                         (setf instance-floats
                               (ps:new (-float32-array (* count 8))))
                         (ps:chain gl (bind-buffer (ps:@ gl "ARRAY_BUFFER")
                                                   instance-buffer))
                         (ps:chain gl (buffer-data (ps:@ gl "ARRAY_BUFFER")
                                                   (* count 8 4)
                                                   (ps:@ gl "DYNAMIC_DRAW"))))
                       (setf screen-lines (array))
                       (let ((chars (array)))
                         (loop for i from 0 below count
                               for base = (+ 16 (* i 12))
                               do (ps:chain chars (push (store-cell view base i)))
                                  (when (= (ps:rem (+ i 1) n-cols) 0)
                                    (ps:chain screen-lines
                                              (push (ps:chain chars (join ""))))
                                    (setf chars (array)))))
                       (setf cols n-cols
                             rows n-rows)
                       (ps:chain gl (bind-buffer (ps:@ gl "ARRAY_BUFFER")
                                                 instance-buffer))
                       (ps:chain gl (buffer-sub-data
                                     (ps:@ gl "ARRAY_BUFFER")
                                     0
                                     (ps:chain instance-floats
                                               (subarray 0 (* count 8)))))
                       (draw)
                       (incf frames))))))
           (defun frame (b64)
             (when gl
               (let ((bytes (decode b64)))
                 (paint-frame (ps:new (-data-view (ps:@ bytes buffer)
                                                 (ps:@ bytes byte-offset)
                                                 (ps:@ bytes byte-length)))
                              (ps:@ bytes length)))))
           (defun frame-bytes (buffer)
             (when (and gl buffer)
               (paint-frame (ps:new (-data-view buffer))
                            (ps:@ buffer byte-length))))
           ;; Place the canvas on whole device pixels. A CSS size that does not
           ;; map back to the bitmap makes the browser scale it, and that
           ;; scale clips the left column.
           (defun align-canvas (grid-w grid-h)
             (let* ((dpr (or (ps:@ window device-pixel-ratio) 1))
                    (css-w (/ grid-w dpr))
                    (css-h (/ grid-h dpr))
                    (box nil)
                    (got-w 0)
                    (got-h 0))
               (setf (ps:@ canvas style width) (ps:+ css-w "px")
                     (ps:@ canvas style height) (ps:+ css-h "px"))
               (setf box (ps:chain canvas (get-bounding-client-rect))
                     got-w (ps:chain -math (round (* (ps:@ box width) dpr)))
                     got-h (ps:chain -math (round (* (ps:@ box height) dpr))))
               (when (/= got-w grid-w)
                 (setf css-w (+ css-w (/ (* (- grid-w got-w) 0.5) dpr))
                       (ps:@ canvas style width) (ps:+ css-w "px")))
               (when (/= got-h grid-h)
                 (setf css-h (+ css-h (/ (* (- grid-h got-h) 0.5) dpr))
                       (ps:@ canvas style height) (ps:+ css-h "px")))))
           (defun fit (device-w device-h)
             (let* ((dpr (or (ps:@ window device-pixel-ratio) 1))
                    (rect (ps:chain node (get-bounding-client-rect)))
                    (pad (ps:lisp *terminal-padding*))
                    (pad-dev (ps:chain -math (round (* pad dpr))))
                    (have-device (and (= (ps:typeof device-w) "number")
                                      (= (ps:typeof device-h) "number")
                                      (> device-w 0)
                                      (> device-h 0)))
                    (content-left (+ (* (ps:@ rect left) dpr) pad-dev))
                    (content-top (+ (* (ps:@ rect top) dpr) pad-dev))
                    (left-dev (ps:chain -math (ceil content-left)))
                    (top-dev (ps:chain -math (ceil content-top)))
                    (right-dev (ps:chain -math
                                         (floor (- (* (+ (ps:@ rect left)
                                                         (ps:@ rect width))
                                                      dpr)
                                                   pad-dev))))
                    (bottom-dev (ps:chain -math
                                          (floor (- (* (+ (ps:@ rect top)
                                                          (ps:@ rect height))
                                                       dpr)
                                                    pad-dev))))
                    (avail-w (ps:chain -math
                                       (max 0 (if have-device
                                                  (- device-w (- left-dev content-left))
                                                  (- right-dev left-dev)))))
                    (avail-h (ps:chain -math
                                       (max 0 (if have-device
                                                  (- device-h (- top-dev content-top))
                                                  (- bottom-dev top-dev)))))
                    (next-cols (ps:chain -math
                                         (max 2 (ps:chain -math
                                                          (floor (/ avail-w
                                                                    device-cell-w))))))
                    (next-rows (ps:chain -math
                                         (max 1 (ps:chain -math
                                                          (floor (/ avail-h
                                                                    device-cell-h))))))
                    (next-width (* next-cols device-cell-w))
                    (next-height (* next-rows device-cell-h))
                    (box nil))
               (setf (ps:@ canvas style left)
                     (ps:+ (- (/ left-dev dpr) (ps:@ rect left)) "px")
                     (ps:@ canvas style top)
                     (ps:+ (- (/ top-dev dpr) (ps:@ rect top)) "px"))
               (align-canvas next-width next-height)
               (setf box (ps:chain canvas (get-bounding-client-rect)))
               (when (and (< (ps:chain -math (round (* (ps:@ box width) dpr)))
                             next-width)
                          (> next-cols 2))
                 (setf next-cols (- next-cols 1)
                       next-width (* next-cols device-cell-w)))
               (when (and (< (ps:chain -math (round (* (ps:@ box height) dpr)))
                             next-height)
                          (> next-rows 1))
                 (setf next-rows (- next-rows 1)
                       next-height (* next-rows device-cell-h)))
               (align-canvas next-width next-height)
               (when (or (/= (ps:@ canvas width) next-width)
                         (/= (ps:@ canvas height) next-height))
                 (setf (ps:@ canvas width) next-width
                       (ps:@ canvas height) next-height)
                 (draw))
               (let ((size (ps:+ "&columns=" next-cols "&rows=" next-rows
                                 "&width=" device-cell-w "&height=" device-cell-h)))
                 (unless (string= size sent-size)
                   (setf sent-size size)
                   (send "resize" (ps:+ "buffer=" buffer-id size))))))
           (defun modifiers (event)
             (+ (if (ps:@ event shift-key) 1 0)
                (if (ps:@ event ctrl-key) 2 0)
                (if (ps:@ event alt-key) 4 0)
                (if (ps:@ event meta-key) 8 0)))
           (defun on-key (event)
             (ps:chain event (prevent-default))
             (let* ((text (if (= (ps:@ (ps:@ event key) length) 1)
                              (ps:@ event key)
                              ""))
                    (cp (if (ps:> (ps:@ text length) 0)
                            (ps:chain text (code-point-at 0))
                            0)))
               (send "key"
                     (ps:+ "buffer=" buffer-id
                           "&key=" (encode-u-r-i-component (ps:@ event key))
                           "&mods=" (modifiers event)
                           "&cp=" cp
                           "&text=" (encode-u-r-i-component text)))))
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
               (send "copy" (ps:+ "buffer=" buffer-id
                                  "&from=" (min anchor extent) "&to=" (max anchor extent)))))
           (defun report-mouse (event action button)
             (let ((point (pointer-position event)))
               (send "mouse" (ps:+ "buffer=" buffer-id "&action=" action "&button=" button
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
                   (send "scroll" (ps:+ "buffer=" buffer-id "&delta=" (if down 3 -3))))))
           (defun on-paste (event)
             (ps:chain event (prevent-default))
             (send "paste"
                   (ps:+ "buffer=" buffer-id
                         "&text="
                         (encode-u-r-i-component
                          (ps:chain (ps:@ event clipboard-data)
                                    (get-data "text/plain"))))))
           (defun rebuild-atlas ()
             (when (and gl gl-program)
               (when (and atlas (ps:@ atlas sheet) (ps:@ (ps:@ atlas sheet) parent-node))
                 (ps:chain (ps:@ (ps:@ atlas sheet) parent-node)
                           (remove-child (ps:@ atlas sheet))))
               (ps:chain gl (use-program gl-program))
               (setf atlas (build-atlas device-cell-w device-cell-h))
               (bind-atlas-metrics)
               (ps:chain gl (bind-texture (ps:@ gl "TEXTURE_2D")
                                          (ps:@ atlas texture)))))
           (defun refit ()
             (measure)
             (rebuild-atlas)
             (fit)
             (draw))
           (defun raster-px ()
             (let ((dpr (or (ps:@ window device-pixel-ratio) 1)))
               (ps:chain -math (max 1 (ps:chain -math (round (* (font-px) dpr)))))))
           (defun note-font ()
             (let ((face (face-of (raster-px))))
               (setf (ps:@ window nyxt-vt-log)
                     (ps:+ (or (ps:@ window nyxt-vt-log) "")
                           " font "
                           (if (and (ps:@ document fonts)
                                    (ps:chain document fonts (check face)))
                               "ok"
                               "missing")
                           " "
                           (font-px)
                           "px cell "
                           device-cell-w))))
           ;; Load the named face before measuring. A font string that also
           ;; names the generic monospace resolves immediately, and the atlas
           ;; is then baked from that fallback.
           (let ((booted ps:false))
             (defun boot ()
               (if booted
                   (progn
                     (refit)
                     (note-font))
                   (progn
                     (setf booted t)
                     (measure)
                     (init-gl)
                     (when gl
                       (when (ps:@ window nyxt-vt-cleanup)
                         (ps:chain window (nyxt-vt-cleanup)))
                       (setf (ps:@ window nyxt-vt-cleanup)
                             (lambda ()
                               (ps:chain canvas (remove-event-listener "keydown" on-key))
                               (ps:chain canvas (remove-event-listener "pointerdown" on-down))
                               (ps:chain canvas (remove-event-listener "pointermove" on-move))
                               (ps:chain canvas (remove-event-listener "pointerup" on-up))
                               (ps:chain canvas (remove-event-listener "pointercancel" on-up))
                               (ps:chain canvas (remove-event-listener "contextmenu" on-menu))
                               (ps:chain canvas (remove-event-listener "wheel" on-wheel))
                               (ps:chain canvas (remove-event-listener "paste" on-paste))
                               (ps:chain window (remove-event-listener "resize" fit))
                               (when resize-observer
                                 (ps:chain resize-observer (disconnect)))))
                       (setf (ps:@ window nyxt-vt)
                             (ps:create frame frame
                                        frame-bytes frame-bytes
                                        font-size (ps:lisp font-size)
                                        refit refit
                                        text join-screen
                                        copy copy-selection
                                        frames (lambda () frames)
                                        error (lambda () (ps:chain gl (get-error))))
                             (ps:@ window cl-cef-bytes)
                             (lambda (name buffer)
                               (when (and (string= name "nyxt-terminal-frame")
                                          (ps:@ window nyxt-vt))
                                 (ps:chain window nyxt-vt (frame-bytes buffer)))))
                       (ps:chain canvas (add-event-listener "keydown" on-key))
                       (ps:chain canvas (add-event-listener "pointerdown" on-down))
                       (ps:chain canvas (add-event-listener "pointermove" on-move))
                       (ps:chain canvas (add-event-listener "pointerup" on-up))
                       (ps:chain canvas (add-event-listener "pointercancel" on-up))
                       (ps:chain canvas (add-event-listener "contextmenu" on-menu))
                       (ps:chain canvas (add-event-listener "wheel" on-wheel
                                                            (ps:create passive ps:false)))
                       (ps:chain canvas (add-event-listener "paste" on-paste))
                       (ps:chain window (add-event-listener "resize" fit))
                       (when (ps:@ window -resize-observer)
                         (setf resize-observer
                               (ps:new (-resize-observer
                                        (lambda (entries)
                                          (let* ((entry (aref entries 0))
                                                 (boxes (ps:@ entry device-pixel-content-box-size))
                                                 (box (and boxes (aref boxes 0))))
                                            (if box
                                                (fit (ps:@ box inline-size)
                                                     (ps:@ box block-size))
                                                (fit)))))))
                         (ps:chain resize-observer
                                   (observe node
                                            (ps:create box "device-pixel-content-box"))))
                       (fit)
                       (ps:chain canvas (focus))
                       (send "ready" (ps:+ "buffer=" buffer-id))
                       (note-font)))))
             (if (and (ps:@ document fonts) (ps:@ document fonts load))
                 (progn
                   (ps:chain (ps:chain document fonts (load (face-of (raster-px))))
                             (then boot boot))
                   (ps:chain window (set-timeout boot 400)))
                 (boot)))))))))

(defun install-vt-ui (mode)
  "Load the WebGL renderer into MODE's buffer."
  (ffi-buffer-evaluate-javascript-async (buffer mode) (vt-script (buffer mode))))

(defun query-integer (params name)
  "Return the integer query parameter NAME, or NIL."
  (let ((value (assoc-value params name :test #'equal)))
    (when (and value (plusp (length value)))
      (handler-case (parse-integer value) (error () nil)))))

(defun request-action (url)
  "Return the path or host action of URL."
  (let* ((uri (quri:uri url))
         (path (string-trim '(#\/) (or (quri:uri-path uri) ""))))
    (if (plusp (length path))
        path
        (or (quri:uri-host uri) ""))))

(defun buffer-by-id (id-string)
  "Return the buffer whose id is ID-STRING."
  (let ((id (and id-string (handler-case (parse-integer id-string) (error () nil)))))
    (when id
      (find id (buffer-list) :key #'id))))

(defun encode-mouse (mode action button x y mods)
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

(defun resize-screen (mode columns rows width height)
  "Resize MODE to COLUMNS by ROWS cells, each WIDTH by HEIGHT pixels."
  (bt:with-lock-held ((lock mode))
    (when (and (screen mode) (plusp columns) (plusp rows) (plusp width) (plusp height))
      (setf (columns mode) columns
            (rows mode) rows
            ;; The page's grid no longer matches the packed one. The next
            ;; frame has to be complete or untouched rows stay blank.
            (packed-columns mode) nil
            (packed-rows mode) nil)
      (cl-libghostty:terminal-resize (screen mode) columns rows
                                     :cell-width width :cell-height height)
      (cl-libghostty:mouse-encoder-set-size (mouse-encoder mode) columns rows width height)
      (when (pty mode)
        (terminal:resize (pty mode) rows columns))
      ;; Reflow invalidates cell indices, but keys must still stay out of the pty.
      (if (and (active-copy-mode mode)
               (or (/= columns (cl-libghostty:render-columns (render-state mode)))
                   (/= rows (cl-libghostty:render-rows (render-state mode)))))
          (reset-copy-cursor mode (active-copy-mode mode))
          (request-frame mode)))))

(defun key-text (text mods)
  "Return TEXT when it should be encoded as characters."
  (if (and (stringp text)
           (plusp (length text))
           (zerop (logand mods (logior cl-libghostty:+mod-ctrl+
                                       cl-libghostty:+mod-alt+
                                       cl-libghostty:+mod-super+))))
      text
      ""))

(defun encode-browser-key (mode name mods codepoint text)
  "Return the octets NAME produces under MODE's keyboard modes."
  (let ((event (key-event mode))
        (encoder (key-encoder mode))
        (key (browser-key (or name ""))))
    (cl-libghostty:key-event-set-action event :press)
    (cl-libghostty:key-event-set-key event key)
    (cl-libghostty:key-event-set-mods event (or mods 0))
    (cl-libghostty:key-event-set-codepoint event (or codepoint 0))
    (cl-libghostty:key-event-set-text event (key-text text mods))
    (bt:with-lock-held ((lock mode))
      (when (screen mode)
        (cl-libghostty:key-encoder-set-from-terminal encoder (screen mode))))
    (cl-libghostty:encode-key encoder event)))

(defun handle-terminal-request (url)
  "Handle input and viewport requests from the terminal page."
  (let* ((params (quri:uri-query-params (quri:uri url)))
         (buffer (buffer-by-id (assoc-value params "buffer" :test #'equal)))
         (mode (and buffer (find-mode buffer 'terminal-mode)))
         (pty (and mode (pty mode))))
    (when pty
      (let ((action (request-action url)))
        (cond
          ((string= action "resize")
           (let ((columns (query-integer params "columns"))
                 (rows (query-integer params "rows"))
                 (width (query-integer params "width"))
                 (height (query-integer params "height")))
             (when (and columns rows width height)
               (resize-screen mode columns rows width height))))
          ((string= action "ready")
           (bt:with-lock-held ((lock mode))
             (setf (page-ready-p mode) t
                   (packed-columns mode) nil
                   (packed-rows mode) nil)
             (request-frame mode)))
          ((string= action "scroll")
           (when-let ((delta (query-integer params "delta")))
             (bt:with-lock-held ((lock mode))
               (when (screen mode)
                 (if-let ((copy (active-copy-mode mode)))
                   (multiple-value-bind (row column) (floor (copy-cursor copy) (columns mode))
                     (move-copy-cursor mode copy (+ row delta) column :page-p t))
                   (progn
                     (cl-libghostty:scroll-viewport (screen mode) delta)
                     (request-frame mode)))))))
          ;; The last frame on the canvas can lag behind a mode change.
          ((active-copy-mode mode) nil)
          ((string= action "key")
           (let ((octets (encode-browser-key
                          mode
                          (assoc-value params "key" :test #'equal)
                          (query-integer params "mods")
                          (query-integer params "cp")
                          (assoc-value params "text" :test #'equal))))
             (when (plusp (length octets))
               (bt:with-lock-held ((lock mode))
                 (when (screen mode)
                   (cl-libghostty:scroll-to-bottom (screen mode))))
               (terminal:enqueue-input pty octets))))
          ((string= action "paste")
           (let* ((text (or (assoc-value params "text" :test #'equal) ""))
                  (octets (cl-libghostty:paste-encode
                           (babel:string-to-octets text :encoding :utf-8))))
             (when (plusp (length octets))
               (bt:with-lock-held ((lock mode))
                 (when (screen mode)
                   (cl-libghostty:scroll-to-bottom (screen mode))))
               (terminal:enqueue-input pty octets))))
          ((string= action "mouse")
           (bt:with-lock-held ((lock mode))
             (when (screen mode)
               (when-let ((bytes (encode-mouse mode
                                               (query-integer params "action")
                                               (query-integer params "button")
                                               (query-integer params "x")
                                               (query-integer params "y")
                                               (query-integer params "mods"))))
                 (terminal:enqueue-input pty bytes)))))
          ((string= action "copy")
           (let ((text (bt:with-lock-held ((lock mode))
                         (when (render-state mode)
                           (selection-text mode (query-integer params "from")
                                           (query-integer params "to"))))))
             (when (plusp (length text))
               (copy-to-clipboard text)))))))))

(define-internal-scheme "nyxt-terminal"
    (lambda (url)
      (handler-case (handle-terminal-request url)
        (error (condition)
          (log:debug "Terminal request failed: ~a" condition)))
      (values "ok" "text/plain" 200
              '(("Access-Control-Allow-Origin" . "*")
                ("Access-Control-Allow-Methods" . "GET, OPTIONS"))
              "OK"))
  (lambda (condition)
    (log:debug "Terminal scheme failed: ~a" condition)))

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
    :type boolean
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
   (frame-requested-p
    nil
    :type boolean
    :export nil
    :documentation "Whether a viewport is waiting to be drawn.")
   (running-p nil :type boolean :export nil :documentation "Whether the frame thread should run.")
   (page-ready-p
    nil
    :type boolean
    :export nil
    :documentation "Whether the page has created its WebGL context.")
   (columns 80 :type integer :export nil :documentation "Viewport width in cells.")
   (rows 24 :type integer :export nil :documentation "Viewport height in cells.")
   (frame-octets nil :export nil :documentation "Packed viewport bytes.")
   (frame-length 0 :type integer :export nil :documentation "Used length of `frame-octets'.")
   (packed-columns
    nil
    :type (or null integer)
    :export nil
    :documentation "Columns of the last full grid packed for the page.
NIL until that grid is packed. A later change sends only its dirty rows
when this still matches the viewport.")
   (packed-rows
    nil
    :type (or null integer)
    :export nil
    :documentation "Rows of the last full grid packed for the page.")
   (bytes-in 0 :type integer :export nil :documentation "Octets fed to the emulator.")
   (write-ticks
    0
    :type integer
    :export nil
    :documentation "Internal time spent in `terminal-write'.")
   (frames 0 :type integer :export nil :documentation "Viewports sent to the page.")
   (last-cursor
    nil
    :export nil
    :documentation "Column, row, and visibility sent in the last frame.")
   (foreground-name
    nil
    :export nil
    :documentation "Name of the program last seen in the foreground.")
   (title-from-program-p
    nil
    :type boolean
    :export nil
    :documentation "Whether the buffer title was set by the program itself.")
   (last-program-title
    ""
    :type string
    :export nil
    :documentation "The last title read from the emulator.")
   (delete-handler
    nil
    :export nil
    :documentation "Hook that closes the shell when the buffer is deleted.")
   (exit-handler nil :export nil :documentation "Hook that closes the shell when Nyxt quits."))
  (:toggler-command-p nil))

(defun viewport-cursor (state)
  "Return the column, row, and visibility of STATE's cursor."
  (multiple-value-list (cl-libghostty:render-cursor state)))

(defun dirty-rows (mode rows)
  "Return the viewport rows libghostty marked dirty since the last clean."
  (cl-libghostty:row-iterator-load (render-state mode) (row-iterator mode))
  (loop for y = (cl-libghostty:row-next-dirty (row-iterator mode))
        while y
        when (<= 0 y (1- rows))
          collect y))

(defun cursor-rows (previous current rows)
  "Return the viewport rows occupied by PREVIOUS and CURRENT.
Both are lists from `viewport-cursor'. A cursor move does not dirty a row,
and the cursor is drawn by recoloring its cell, so those rows are sent again."
  (loop for cursor in (list previous current)
        for y = (second cursor)
        when (and (integerp y) (<= 0 y (1- rows)))
          collect y))

(defun partial-frame-p (mode dirty columns rows)
  "Return whether the page already has the unchanged rows of this grid."
  (and (not (eq dirty :full))
       (eql (packed-columns mode) columns)
       (eql (packed-rows mode) rows)))

(defun rows-for-frame (mode cursor rows)
  "Return the rows to send, or `:FULL' when more than half the screen changed."
  (let ((ys (remove-duplicates
             (append (dirty-rows mode rows)
                     (cursor-rows (last-cursor mode) cursor rows)))))
    (if (> (length ys) (max 1 (floor rows 2)))
        :full
        ys)))

(defun pack-copy-frame (mode copy)
  "Keep the render state fixed while the program continues to write.
Cursor movement alone needs only a partial frame with no changed rows."
  (when (or (copy-dirty-p copy) (null (packed-columns mode)))
    (if (packed-columns mode)
        (let ((octets (frame-octets mode)))
          (setf (frame-length mode) 16
                (aref octets 9) 1)
          (put-u16 octets 10 0))
        (pack-viewport mode))
    ;; Cursor kind 2 uses the cursor and mouse fields for the two cell indices.
    (let ((octets (frame-octets mode))
          (base (* (columns mode) (copy-top copy)))
          (last-cell (1- (* (columns mode) (rows mode)))))
      (setf (aref octets 8) 2)
      (put-u32 octets 4 (- (copy-cursor copy) base))
      (put-u32 octets 12 (if (copy-anchor copy)
                             (max 0 (min last-cell (- (copy-anchor copy) base)))
                             -1)))
    (setf (copy-dirty-p copy) nil)
    t))

(defun pack-live-frame (mode)
  "Pack a frame when the cells, cursor or mouse tracking mode change.
A cursor move or mode change does not necessarily dirty any row."
  (let* ((state (render-state mode))
         (dirty (cl-libghostty:render-state-update state (screen mode)))
         (cursor (viewport-cursor state))
         (tracking (cl-libghostty:mouse-tracking-mode (screen mode)))
         (columns (or (cl-libghostty:render-columns state) (columns mode)))
         (rows (or (cl-libghostty:render-rows state) (rows mode))))
    (when (or (null (packed-columns mode))
              (/= tracking (mouse-tracking mode))
              (not (equal cursor (last-cursor mode)))
              (member dirty '(:partial :full)))
      (let ((ys (when (partial-frame-p mode dirty columns rows)
                  (rows-for-frame mode cursor rows))))
        (if (consp ys)
            (pack-rows mode ys)
            (pack-viewport mode)))
      (put-u16 (frame-octets mode) 12 tracking)
      (note-screen-title mode)
      (setf (mouse-tracking mode) tracking
            (last-cursor mode) cursor)
      (values t dirty))))

(defun publish-frame (mode)
  "Send a changed viewport without holding the terminal lock during delivery."
  (multiple-value-bind (changed dirty)
      (bt:with-lock-held ((lock mode))
        (when (and (running-p mode) (page-ready-p mode) (screen mode))
          (if-let ((copy (active-copy-mode mode)))
            (pack-copy-frame mode copy)
            (pack-live-frame mode))))
    (when changed
      (let ((sent (send-viewport mode)))
        (bt:with-lock-held ((lock mode))
          (unless sent
            (setf (packed-columns mode) nil
                  (packed-rows mode) nil))
          (when (and (member dirty '(:partial :full)) (render-state mode))
            (cl-libghostty:render-state-clean (render-state mode))))))))

(defun program-argv (mode)
  "Return the program and arguments for MODE."
  (let ((program (or (and (stringp (program mode))
                          (plusp (length (program mode)))
                          (program mode))
                     (uiop:getenv "SHELL")
                     "/bin/sh")))
    (list program "-i")))

(defun free-screen (mode)
  "Release MODE's libghostty objects."
  (setf (last-cursor mode) nil
        (packed-columns mode) nil
        (packed-rows mode) nil)
  (when (mouse-event mode)
    (cl-libghostty:mouse-event-free (mouse-event mode))
    (setf (mouse-event mode) nil))
  (when (mouse-encoder mode)
    (cl-libghostty:mouse-encoder-free (mouse-encoder mode))
    (setf (mouse-encoder mode) nil))
  (when (key-event mode)
    (cl-libghostty:key-event-free (key-event mode))
    (setf (key-event mode) nil))
  (when (key-encoder mode)
    (cl-libghostty:key-encoder-free (key-encoder mode))
    (setf (key-encoder mode) nil))
  (when (row-cells mode)
    (cl-libghostty:row-cells-free (row-cells mode))
    (setf (row-cells mode) nil))
  (when (row-iterator mode)
    (cl-libghostty:row-iterator-free (row-iterator mode))
    (setf (row-iterator mode) nil))
  (when (render-state mode)
    (cl-libghostty:render-state-free (render-state mode))
    (setf (render-state mode) nil))
  (when (screen mode)
    (cl-libghostty:terminal-free (screen mode))
    (setf (screen mode) nil)))

(defun stop-vt (mode)
  "Stop MODE's frame thread, shell, and emulator."
  (when (active-copy-mode mode)
    (disable-modes* 'terminal-copy-mode (buffer mode)))
  (bt:with-lock-held ((lock mode))
    (setf (running-p mode) nil)
    (when (frame-cond mode)
      (bt:condition-notify (frame-cond mode))))
  (when (and (frame-thread mode)
             (bt:thread-alive-p (frame-thread mode))
             (not (eq (frame-thread mode) (bt:current-thread))))
    (bt:join-thread (frame-thread mode))
    (setf (frame-thread mode) nil))
  (when (pty mode)
    (terminal:stop (pty mode))
    (setf (pty mode) nil))
  (bt:with-lock-held ((lock mode))
    (free-screen mode))
  (when (buffer mode)
    (setf (forward-input-events-p (buffer mode)) nil)))

(defun detach-handlers (mode)
  "Remove MODE's buffer-delete and browser-exit hook handlers."
  (when (and (delete-handler mode) (buffer mode))
    (hooks:remove-hook (buffer-delete-hook (buffer mode)) (delete-handler mode))
    (setf (delete-handler mode) nil))
  (when (exit-handler mode)
    (hooks:remove-hook (before-exit-hook *browser*) (exit-handler mode))
    (setf (exit-handler mode) nil)))

(defun ensure-delete-handler (mode)
  "Close MODE's shell when its buffer is deleted."
  (unless (delete-handler mode)
    (setf (delete-handler mode)
          (make-instance 'hooks:handler
                         :name (gensym "TERMINAL-VT-DELETE")
                         :fn (lambda (buffer)
                               (declare (ignore buffer))
                               (detach-handlers mode)
                               (stop-vt mode))))
    (hooks:add-hook (buffer-delete-hook (buffer mode))
                    (delete-handler mode))))

(defun ensure-exit-handler (mode)
  "Close MODE's shell when Nyxt quits."
  (when (and *browser* (not (exit-handler mode)))
    (setf (exit-handler mode)
          (make-instance 'hooks:handler
                         :name (gensym "TERMINAL-VT-EXIT")
                         :fn (lambda ()
                               (stop-vt mode))))
    (hooks:add-hook (before-exit-hook *browser*)
                    (exit-handler mode))))

(defun open-screen (mode)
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
  (configure-scrollback (screen mode))
  (apply-theme-colors (screen mode))
  (setf (running-p mode) t
        (frame-thread mode)
        (bt:make-thread (lambda () (frame-loop mode)) :name "terminal")))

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
                (terminal:start (program-argv mode)
                                :on-output (lambda (octets)
                                             (accept-output mode octets))
                                :on-exit (lambda ()
                                           (echo "Terminal exited."))))
          (feed-octets mode (terminal:take-transcript (pty mode)))
          (ensure-delete-handler mode)
          (ensure-exit-handler mode)))
    (error (condition)
      (echo-warning "Terminal failed to start: ~a" condition)
      (stop-vt mode))))

(defmethod disable ((mode terminal-mode) &key)
  (detach-handlers mode)
  (stop-vt mode))

(defmethod on-signal-load-finished ((mode terminal-mode) url title)
  (declare (ignore title))
  (when (screen mode)
    (install-vt-ui mode))
  url)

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

(defun apply-font-size (mode)
  "Draw MODE at its `font-size'."
  (when (buffer mode)
    (ffi-buffer-evaluate-javascript-async
     (buffer mode)
     (ps:ps
       (when (ps:@ window nyxt-vt)
         (setf (ps:@ window nyxt-vt font-size) (ps:lisp (font-size mode)))
         (when (ps:@ window nyxt-vt refit)
           (ps:chain window nyxt-vt (refit))))))))

(defun set-font-size (buffer size)
  "Set BUFFER's terminal face to SIZE pixels."
  (let ((mode (find-mode buffer 'terminal-mode)))
    (if mode
        (let ((next (max 6 (min 72 size))))
          (setf (font-size mode) next)
          (apply-font-size mode)
          (echo "Terminal font size: ~a." next))
        (echo "This buffer has no terminal."))))

(define-command increase-font-size (buffer)
  "Increase the terminal font size."
  (let ((mode (find-mode buffer 'terminal-mode)))
    (set-font-size buffer (if mode (1+ (font-size mode)) *default-font-size*))))

(define-command decrease-font-size (buffer)
  "Decrease the terminal font size."
  (let ((mode (find-mode buffer 'terminal-mode)))
    (set-font-size buffer (if mode (1- (font-size mode)) *default-font-size*))))

(define-command reset-font-size (buffer)
  "Restore the terminal font size."
  (let ((mode (find-mode buffer 'terminal-mode)))
    (set-font-size buffer (if mode
                              (or (font-size-default mode) *default-font-size*)
                              *default-font-size*))))

(defun terminal-copy-bindings ()
  "Return the bindings for `terminal-copy-mode'."
  (list
   "left" 'copy-cursor-left
   "right" 'copy-cursor-right
   "up" 'copy-cursor-up
   "down" 'copy-cursor-down
   "home" 'copy-cursor-home
   "end" 'copy-cursor-end
   "pageup" 'copy-page-up
   "pagedown" 'copy-page-down
   "C-home" 'copy-first-row
   "C-end" 'copy-last-row
   "shift-left" 'select-left
   "shift-right" 'select-right
   "shift-up" 'select-up
   "shift-down" 'select-down
   "shift-home" 'select-to-line-beginning
   "shift-end" 'select-to-line-end
   "C-shift-home" 'select-to-first-row
   "C-shift-end" 'select-to-last-row
   "shift-pageup" 'select-page-up
   "shift-pagedown" 'select-page-down
   "space" 'toggle-copy-mark
   "return" 'copy-marked-text
   "C-c" 'copy-marked-text
   "C-shift-c" 'copy-marked-text
   "escape" 'cancel-copy
   "h" 'copy-cursor-left
   "l" 'copy-cursor-right
   "k" 'copy-cursor-up
   "j" 'copy-cursor-down
   "0" 'copy-cursor-home
   "$" 'copy-cursor-end
   "g" 'copy-first-row
   "G" 'copy-last-row
   "v" 'toggle-copy-mark
   "y" 'copy-marked-text
   "q" 'cancel-copy
   "C-b" 'copy-cursor-left
   "C-f" 'copy-cursor-right
   "C-p" 'copy-cursor-up
   "C-n" 'copy-cursor-down
   "C-a" 'copy-cursor-home
   "C-e" 'copy-cursor-end
   "M-b" 'copy-backward-word
   "M-f" 'copy-forward-word
   "M-v" 'copy-page-up
   "C-v" 'copy-page-down
   "M-<" 'copy-first-row
   "M->" 'copy-scrollback-end
   "C-space" 'toggle-copy-mark
   "C-@" 'toggle-copy-mark
   "M-w" 'copy-marked-text
   "C-g" 'cancel-copy))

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
      keyscheme:cua
      (append (terminal-copy-bindings)
              (list "C-left" 'copy-backward-word
                    "C-right" 'copy-forward-word))
      keyscheme:emacs (terminal-copy-bindings)
      keyscheme:vi-normal
      (append (terminal-copy-bindings)
              (list "b" 'copy-backward-word
                    "e" 'copy-forward-word))
      keyscheme:vi-insert (terminal-copy-bindings)))
   (copy-cursor 0 :export nil :documentation "Cell counted from the top of scrollback.")
   (copy-anchor nil :type (or null integer) :export nil
                :documentation "Marked cell in the same coordinates as `copy-cursor'.")
   (copy-top 0 :export nil :documentation "First visible scrollback row.")
   (copy-dirty-p nil :type boolean :export nil :documentation "Redraw the keyboard selection.")))

(defmethod enable :around ((copy terminal-copy-mode) &key)
  (let ((mode (find-mode (buffer copy) 'terminal-mode)))
    (when (and mode (screen mode))
      (call-next-method))))

(defmethod enable ((copy terminal-copy-mode) &key)
  (let* ((buffer (buffer copy))
         (mode (find-mode buffer 'terminal-mode)))
    (bt:with-lock-held ((lock mode))
      (reset-copy-cursor mode copy)
      (setf (active-copy-mode mode) copy))
    (setf (forward-input-events-p buffer) nil)))

(defmacro with-copy-screen ((mode copy) &body body)
  "Lock COPY's terminal as MODE if the command still belongs to the active selection."
  `(when-let ((,mode (find-mode (buffer ,copy) 'terminal-mode)))
     (bt:with-lock-held ((lock ,mode))
       (when (eq ,copy (active-copy-mode ,mode))
         ,@body))))

(defmethod disable ((copy terminal-copy-mode) &key)
  (with-copy-screen (mode copy)
    (setf (active-copy-mode mode) nil
          (copy-anchor copy) nil
          (forward-input-events-p (buffer copy)) (keys-to-terminal-p mode)
          (packed-columns mode) nil)
    (cl-libghostty:scroll-to-bottom (screen mode))
    (request-frame mode)))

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
    (setf (copy-anchor copy) (unless (copy-anchor copy) (copy-cursor copy))
          (copy-dirty-p copy) t)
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

(define-command copy (buffer)
  "Copy the terminal selection in BUFFER to the system clipboard."
  (if-let ((copy (find-mode buffer 'terminal-copy-mode)))
    (copy-marked-text copy)
    (ps-eval :async t :buffer buffer
      (when (ps:@ window nyxt-vt)
        (ps:chain window nyxt-vt (copy))))))

(define-command paste (buffer)
  "Paste the clipboard into BUFFER's terminal."
  (let ((mode (find-mode buffer 'terminal-mode))
        (text (clipboard-text)))
    (when (and mode (not (active-copy-mode mode)) (pty mode) (stringp text) (plusp (length text)))
      (terminal:enqueue-input
       (pty mode)
       (cl-libghostty:paste-encode
        (babel:string-to-octets text :encoding :utf-8))))))

(define-command-global toggle-terminal-keys (buffer)
  "Toggle whether keys go to the terminal or to Nyxt."
  (let ((mode (find-mode buffer 'terminal-mode)))
    (if mode
        (let ((to-terminal (not (keys-to-terminal-p mode))))
          (disable-modes* 'terminal-copy-mode buffer)
          (setf (keys-to-terminal-p mode) to-terminal
                (forward-input-events-p buffer) to-terminal)
          (when to-terminal
            (ffi-buffer-evaluate-javascript-async
             buffer
             (ps:ps (when (ps:@ window nyxt-vt)
                      (ps:chain (ps:chain document (get-element-by-id "screen"))
                                (focus))))))
          (echo (if to-terminal
                    "Keys go to the terminal."
                    "Keys go to Nyxt.")))
        (echo "This buffer has no terminal."))))

(-> write-ticks-seconds (terminal-mode) (values double-float &optional))
