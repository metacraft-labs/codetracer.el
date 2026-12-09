;;; codetracer-graphics.el --- Terminal and nested panel graphics for CodeTracer  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Metacraft Labs

;; Author: Metacraft Labs <info@metacraft-labs.com>
;; Maintainer: Metacraft Labs <info@metacraft-labs.com>
;; URL: https://github.com/metacraft-labs/codetracer.el
;; Keywords: debugging, tools, multimedia
;; SPDX-License-Identifier: Apache-2.0

;; Licensed under the Apache License, Version 2.0 (the "License");
;; you may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;;     http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.

;;; Commentary:

;; Multi-backend graphical rendering for CodeTracer panes in both GUI Emacs
;; and terminal Emacs (`emacs -nw'), plus nested inline graphics anchored in
;; regular CodeTracer panel buffers and an interactive test-drive panel
;; (`M-x codetracer-graphics-panel').
;;
;; Supported backends:
;; - `gui': native Emacs `create-image' overlays when `display-images-p'.
;; - `sixel': raw unwrapped Sixel positioned at exact window screen edges,
;;   working natively across nested tmux 3.8 + SSH + iTerm2 sessions.
;; - `kitty': chunked Kitty Graphics Protocol APC with `d=i' cleanup.
;; - `iterm2': iTerm2 OSC 1337 inline images.
;; - `octant': 24-bit TrueColor half-block propertized overlay lines that
;;   clip and scroll natively in every terminal.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defgroup codetracer-graphics nil
  "Terminal and nested panel graphics for CodeTracer."
  :group 'codetracer
  :prefix "codetracer-graphics-")

(defcustom codetracer-graphics-backend 'auto
  "Backend used to draw CodeTracer graphics.
With `auto', GUI Emacs uses native images (`gui') and terminal Emacs selects
`kitty', `sixel' (including native tmux 3.8 Sixel), `iterm2', or `octant'.
Set to `none' or nil to disable built-in terminal graphics."
  :type '(choice (const :tag "Auto-detect" auto)
                 (const :tag "GUI Emacs native images" gui)
                 (const :tag "Native Sixel (tmux 3.8 compatible)" sixel)
                 (const :tag "Kitty Graphics Protocol" kitty)
                 (const :tag "iTerm2 Inline Images (OSC 1337)" iterm2)
                 (const :tag "TrueColor Octant / Half-Block" octant)
                 (const :tag "Disabled" none)))

(defcustom codetracer-graphics-renderer nil
  "Path to CodeTracer's Rich HTML renderer (`ct-md-tui' or `ct-rich-render').
When nil, CodeTracer checks `CODETRACER_GRAPHICS_RENDERER', common temp
paths, and the variable `exec-path'."
  :type '(choice (const :tag "Auto-detect" nil)
                 (file :tag "Renderer executable")))

(defconst codetracer-graphics-default-demo "/tmp/ct-demos/tall-graphical-demo.html"
  "Default tall graphical demo HTML file when present on disk.")

(defconst codetracer-graphics-views '(tall visualizer eventlog)
  "Built-in views cycled by `codetracer-graphics-cycle-view'.")

(defconst codetracer-graphics-terminal-backends '(sixel kitty iterm2 octant)
  "Terminal graphics backends cycled in `codetracer-graphics-mode'.")

(defvar codetracer-graphics-writer nil
  "Function called with raw escape byte strings to emit terminal graphics.
When nil, `codetracer-graphics--default-writer' sends bytes via
`send-string-to-terminal'.  Tests bind this variable to capture emitted
sequences headlessly.")

(defvar codetracer-graphics--next-kitty-id 5000
  "Monotonically increasing image identifier for Kitty placements.")

(defvar codetracer-graphics--render-cache (make-hash-table :test #'equal)
  "Cache mapping renderer keys to exported PNG metadata plists.")

(defvar codetracer-graphics--crc-table nil
  "Precomputed 256-entry IEEE CRC-32 lookup table.")

(defvar-local codetracer-graphics--nested nil
  "Hash table mapping nested graphic IDs to their overlay records.")

(defvar-local codetracer-graphics--panel-state nil
  "Plist storing state for an active `codetracer-graphics-mode' buffer.")

;;;; Pure Elisp PNG helpers & viewport clipping

(defun codetracer-graphics--u32be (n)
  "Encode integer N as a 4-byte big-endian unibyte string."
  (unibyte-string (logand (ash n -24) #xff)
                  (logand (ash n -16) #xff)
                  (logand (ash n -8) #xff)
                  (logand n #xff)))

(defun codetracer-graphics--read-u32be (bytes offset)
  "Read a 4-byte big-endian unsigned integer from BYTES at OFFSET."
  (when (<= (+ offset 4) (length bytes))
    (+ (ash (aref bytes offset) 24)
       (ash (aref bytes (+ offset 1)) 16)
       (ash (aref bytes (+ offset 2)) 8)
       (aref bytes (+ offset 3)))))

(defun codetracer-graphics--crc32 (bytes)
  "Compute the IEEE CRC-32 checksum of unibyte string BYTES."
  (unless codetracer-graphics--crc-table
    (let ((tbl (make-vector 256 0)))
      (dotimes (i 256)
        (let ((c i))
          (dotimes (_ 8)
            (setq c (if (= (logand c 1) 1)
                        (logxor #xedb88320 (ash c -1))
                      (ash c -1))))
          (aset tbl i c)))
      (setq codetracer-graphics--crc-table tbl)))
  (let ((c #xffffffff)
        (tbl codetracer-graphics--crc-table)
        (len (length bytes)))
    (dotimes (i len)
      (setq c (logxor (aref tbl (logand (logxor c (aref bytes i)) #xff))
                      (ash c -8))))
    (logand (logxor c #xffffffff) #xffffffff)))

(defun codetracer-graphics--adler32 (bytes)
  "Compute the Adler-32 checksum of unibyte string BYTES."
  (let ((a 1)
        (b 0)
        (len (length bytes)))
    (dotimes (i len)
      (setq a (% (+ a (aref bytes i)) 65521)
            b (% (+ b a) 65521)))
    (+ (ash b 16) a)))

(defun codetracer-graphics--png-chunk (kind data)
  "Build one PNG chunk with 4-byte KIND and unibyte DATA."
  (let ((body (concat kind data)))
    (concat (codetracer-graphics--u32be (length data))
            body
            (codetracer-graphics--u32be (codetracer-graphics--crc32 body)))))

(defun codetracer-graphics--unibyte (str)
  "Return STR as a raw unibyte byte string."
  (if (multibyte-string-p str)
      (encode-coding-string str 'raw-text)
    str))

(defun codetracer-graphics-parse-png-dimensions (png-bytes)
  "Parse (WIDTH . HEIGHT) from PNG-BYTES IHDR header, or return nil."
  (when (and (stringp png-bytes) (>= (length png-bytes) 24))
    (let ((raw (codetracer-graphics--unibyte png-bytes)))
      (when (and (string= (substring raw 0 8) "\x89PNG\r\n\x1a\n")
                 (string= (substring raw 12 16) "IHDR"))
        (cons (codetracer-graphics--read-u32be raw 16)
              (codetracer-graphics--read-u32be raw 20))))))

(defun codetracer-graphics-encode-png (grid)
  "Encode RGB pixel plist GRID (`:width', `:height', `:pixels') as PNG bytes.
Returns a valid unibyte PNG string using uncompressed zlib stored blocks."
  (let* ((w (max 1 (truncate (or (plist-get grid :width) 1))))
         (h (max 1 (truncate (or (plist-get grid :height) 1))))
         (pixels (plist-get grid :pixels))
         (row-len (1+ (* w 3)))
         (raw (make-string (* h row-len) 0)))
    (dotimes (y h)
      (let ((dst (* y row-len))
            (src (* y w 3)))
        (aset raw dst 0)
        (dotimes (x (* w 3))
          (aset raw (+ dst 1 x) (logand (or (aref pixels (+ src x)) 0) #xff)))))
    (let* ((total (length raw))
           (pos 0)
           (parts (list (unibyte-string #x78 #x01))))
      (while (< pos total)
        (let* ((chunk-len (min 65535 (- total pos)))
               (last (if (>= (+ pos chunk-len) total) 1 0))
               (nlen (logxor chunk-len #xffff)))
          (push (unibyte-string last
                                (logand chunk-len #xff)
                                (logand (ash chunk-len -8) #xff)
                                (logand nlen #xff)
                                (logand (ash nlen -8) #xff))
                parts)
          (push (substring raw pos (+ pos chunk-len)) parts)
          (setq pos (+ pos chunk-len))))
      (push (codetracer-graphics--u32be (codetracer-graphics--adler32 raw)) parts)
      (let ((ihdr (concat (codetracer-graphics--u32be w)
                          (codetracer-graphics--u32be h)
                          (unibyte-string 8 2 0 0 0)))
            (idat (apply #'concat (nreverse parts))))
        (codetracer-graphics--unibyte
         (concat (unibyte-string #x89 ?P ?N ?G ?\r ?\n #x1a ?\n)
                 (codetracer-graphics--png-chunk "IHDR" ihdr)
                 (codetracer-graphics--png-chunk "IDAT" idat)
                 (codetracer-graphics--png-chunk "IEND" "")))))))

(defun codetracer-graphics-clip-viewport (total-h view-h scroll-px &optional bar-rows)
  "Clamp SCROLL-PX for TOTAL-H and VIEW-H and return scrollbar geometry plist.
BAR-ROWS specifies the number of scrollbar slots (default 10)."
  (let* ((th (max 1 (truncate (or total-h 1))))
         (vh (max 1 (truncate (or view-h 1))))
         (max-scroll (max 0 (- th vh)))
         (clamped (max 0 (min max-scroll (truncate (or scroll-px 0)))))
         (pct (if (<= max-scroll 0)
                  100
                (round (/ (* clamped 100.0) max-scroll))))
         (rows (max 1 (truncate (or bar-rows 10))))
         (thumb-len (if (<= th vh)
                        rows
                      (max 1 (min rows (round (/ (* rows (float vh)) th))))))
         (max-top (max 0 (- rows thumb-len)))
         (thumb-top (if (<= max-scroll 0)
                        0
                      (round (/ (* max-top (float clamped)) max-scroll)))))
    (list :scroll-px clamped
          :max-scroll-px max-scroll
          :view-h (min vh th)
          :total-h th
          :pct pct
          :thumb-top thumb-top
          :thumb-len thumb-len)))

(defun codetracer-graphics-crop-and-scale-grid (grid scroll-px view-h out-w out-h)
  "Crop GRID vertically at SCROLL-PX for VIEW-H and scale to OUT-W by OUT-H.
Returns a cons cell (CROPPED-GRID . CLIP-PLIST)."
  (let* ((sw (max 1 (plist-get grid :width)))
         (sh (max 1 (plist-get grid :height)))
         (clip (codetracer-graphics-clip-viewport sh (or view-h sh) (or scroll-px 0)))
         (sy0 (plist-get clip :scroll-px))
         (crop-h (max 1 (min (plist-get clip :view-h) (- sh sy0))))
         (dw (max 1 (truncate (or out-w sw))))
         (dh (max 1 (truncate (or out-h crop-h))))
         (src (plist-get grid :pixels))
         (dst (make-vector (* dw dh 3) 0))
         (k 0))
    (dotimes (y dh)
      (let* ((sy (+ sy0 (min (1- crop-h) (/ (* y crop-h) dh))))
             (row-base (* sy sw 3)))
        (dotimes (x dw)
          (let* ((sx (min (1- sw) (/ (* x sw) dw)))
                 (idx (+ row-base (* sx 3))))
            (aset dst k (aref src idx))
            (aset dst (+ k 1) (aref src (+ idx 1)))
            (aset dst (+ k 2) (aref src (+ idx 2)))
            (setq k (+ k 3))))))
    (cons (list :width dw :height dh :pixels dst) clip)))

(defun codetracer-graphics-synthetic-grid (view width height theme)
  "Build a deterministic tall visual RGB grid for VIEW, WIDTH, HEIGHT, THEME."
  (let* ((w (max 16 (truncate (or width 160))))
         (h (max 16 (truncate (or height 480))))
         (light (eq theme 'light))
         (bg (if light [246 248 251] [18 22 30]))
         (card (if light [255 255 255] [28 34 46]))
         (border (if light [205 214 226] [54 66 86]))
         (accent1 (pcase view
                    ('visualizer [99 179 237])
                    ('eventlog [104 211 145])
                    (_ [129 140 248])))
         (accent2 (pcase view
                    ('visualizer [246 173 85])
                    ('eventlog [245 101 101])
                    (_ [56 189 248])))
         (pixels (make-vector (* w h 3) 0))
         (k 0))
    (dotimes (y h)
      (let ((band (/ y 60))
            (by (% y 60)))
        (dotimes (x w)
          (let ((r (aref bg 0))
                (g (aref bg 1))
                (b (aref bg 2)))
            (cond
             ((< y 24)
              (let ((ratio (/ (float x) (max 1 (1- w)))))
                (setq r (truncate (+ (* (aref accent1 0) (- 1.0 ratio))
                                     (* (aref accent2 0) ratio)))
                      g (truncate (+ (* (aref accent1 1) (- 1.0 ratio))
                                     (* (aref accent2 1) ratio)))
                      b (truncate (+ (* (aref accent1 2) (- 1.0 ratio))
                                     (* (aref accent2 2) ratio))))))
             ((and (>= x 8) (< x (- w 8)) (>= by 8) (< by 52))
              (cond
               ((< x 12)
                (let ((c (if (zerop (% band 2)) accent1 accent2)))
                  (setq r (aref c 0) g (aref c 1) b (aref c 2))))
               ((or (= by 8) (= by 51) (= x (- w 9)))
                (setq r (aref border 0) g (aref border 1) b (aref border 2)))
               (t
                (let ((bar-w (/ (* (+ (% (+ (* band 37) 29) 70) 20) (max 8 (- w 32))) 100)))
                  (if (and (>= by 22) (<= by 34) (>= x 20) (< x (+ 20 bar-w)))
                      (let ((c (if (zerop (% (+ band (/ x 24)) 2)) accent1 accent2)))
                        (setq r (aref c 0) g (aref c 1) b (aref c 2)))
                    (setq r (aref card 0) g (aref card 1) b (aref card 2))))))))
            (aset pixels k r)
            (aset pixels (+ k 1) g)
            (aset pixels (+ k 2) b)
            (setq k (+ k 3))))))
    (list :width w :height h :pixels pixels)))

;;;; Protocol encoders: Sixel, Kitty, iTerm2, Octant/Half-Block

(defun codetracer-graphics--sixel-rle (ch count acc)
  "Push RLE-compressed Sixel CH repeated COUNT times onto ACC."
  (cond
   ((<= count 0) acc)
   ((>= count 4) (cons (format "!%d%c" count ch) acc))
   (t (cons (make-string count ch) acc))))

(defun codetracer-graphics-encode-sixel (grid)
  "Encode RGB pixel GRID as raw unwrapped Sixel (`ESC P q ... ESC \\').
Emits no `DCS tmux;' passthrough wrapper so tmux 3.8 handles native Sixel
clipping across nested tmux sessions."
  (let* ((w (max 1 (plist-get grid :width)))
         (h (max 1 (plist-get grid :height)))
         (pixels (plist-get grid :pixels))
         (pal-map (make-hash-table :test #'eql))
         (pal-defs nil)
         (indexed (make-vector (* w h) 0))
         (next-id 0))
    (dotimes (i (* w h))
      (let* ((base (* i 3))
             (qr (/ (+ (* (aref pixels base) 5) 127) 255))
             (qg (/ (+ (* (aref pixels (+ base 1)) 5) 127) 255))
             (qb (/ (+ (* (aref pixels (+ base 2)) 5) 127) 255))
             (key (+ (* qr 36) (* qg 6) qb))
             (cid (gethash key pal-map)))
        (unless cid
          (setq cid next-id
                next-id (1+ next-id))
          (puthash key cid pal-map)
          (push (format "#%d;2;%d;%d;%d" cid (* qr 20) (* qg 20) (* qb 20)) pal-defs))
        (aset indexed i cid)))
    (let ((out (list (apply #'concat (nreverse pal-defs))
                     (format "\eP9;0q\"1;1;%d;%d" w h)))
          (band-y 0))
      (while (< band-y h)
        (let ((max-dy (min 5 (- h 1 band-y)))
              (seen (make-hash-table :test #'eql))
              (colors nil))
          (dotimes (dy (1+ max-dy))
            (let ((row-off (* (+ band-y dy) w)))
              (dotimes (x w)
                (let ((cid (aref indexed (+ row-off x))))
                  (unless (gethash cid seen)
                    (puthash cid t seen)
                    (push cid colors))))))
          (let ((first-color t))
            (dolist (cid (nreverse colors))
              (unless first-color
                (push "$" out))
              (setq first-color nil)
              (push (format "#%d" cid) out)
              (let ((run-ch nil)
                    (run-len 0))
                (dotimes (x w)
                  (let ((mask 0))
                    (dotimes (dy (1+ max-dy))
                      (when (= (aref indexed (+ (* (+ band-y dy) w) x)) cid)
                        (setq mask (logior mask (ash 1 dy)))))
                    (let ((ch (+ 63 mask)))
                      (if (eql ch run-ch)
                          (setq run-len (1+ run-len))
                        (setq out (codetracer-graphics--sixel-rle run-ch run-len out)
                              run-ch ch
                              run-len 1)))))
                (setq out (codetracer-graphics--sixel-rle run-ch run-len out))))))
        (when (< (+ band-y 6) h)
          (push "-" out))
        (setq band-y (+ band-y 6)))
      (push "\e\\" out)
      (apply #'concat (nreverse out)))))

(defun codetracer-graphics-alloc-kitty-id ()
  "Allocate and return the next unique Kitty graphics image identifier."
  (prog1 codetracer-graphics--next-kitty-id
    (setq codetracer-graphics--next-kitty-id
          (1+ codetracer-graphics--next-kitty-id))))

(cl-defun codetracer-graphics-encode-kitty
    (png-data &key id (placement-id 1) cols rows (chunk-size 4096) is-base64)
  "Encode PNG-DATA as chunked Kitty Graphics Protocol APC sequences.
Optional keys ID, PLACEMENT-ID, COLS, ROWS, CHUNK-SIZE, and IS-BASE64
configure the Kitty header and chunking."
  (let* ((b64 (if is-base64
                  png-data
                (base64-encode-string (codetracer-graphics--unibyte png-data) t)))
         (kid (or id (codetracer-graphics-alloc-kitty-id)))
         (header (list "a=T" "f=100"
                       (format "i=%d" kid)
                       (format "p=%d" placement-id)
                       "C=1" "q=2"))
         (total (length b64))
         (pos 0)
         (first t)
         (parts nil))
    (when (and cols (> cols 0))
      (setq header (append header (list (format "c=%d" (truncate cols))))))
    (when (and rows (> rows 0))
      (setq header (append header (list (format "r=%d" (truncate rows))))))
    (if (= total 0)
        (format "\e_G%s,m=0;\e\\" (string-join header ","))
      (while (< pos total)
        (let* ((end (min total (+ pos chunk-size)))
               (chunk (substring b64 pos end))
               (more (if (< end total) 1 0)))
          (if first
              (progn
                (push (format "\e_G%s,m=%d;%s\e\\"
                              (string-join header ",") more chunk)
                      parts)
                (setq first nil))
            (push (format "\e_Gm=%d;%s\e\\" more chunk) parts))
          (setq pos end)))
      (apply #'concat (nreverse parts)))))

(defun codetracer-graphics-encode-kitty-delete (id)
  "Return the Kitty Graphics Protocol delete escape sequence for image ID."
  (format "\e_Ga=d,d=i,i=%d,q=2\e\\" id))

(cl-defun codetracer-graphics-encode-iterm2
    (png-data &key cols rows preserve-aspect is-base64)
  "Encode PNG-DATA as an iTerm2 OSC 1337 inline image escape sequence.
Optional keys COLS, ROWS, PRESERVE-ASPECT, and IS-BASE64 configure the
OSC 1337 parameters."
  (let* ((b64 (if is-base64
                  png-data
                (base64-encode-string (codetracer-graphics--unibyte png-data) t)))
         (params (list "inline=1")))
    (when (and cols (> cols 0))
      (setq params (append params (list (format "width=%d" (truncate cols))))))
    (when (and rows (> rows 0))
      (setq params (append params (list (format "height=%d" (truncate rows))))))
    (setq params (append params (list (format "preserveAspectRatio=%d"
                                              (if preserve-aspect 1 0)))))
    (format "\e]1337;File=%s:%s\a" (string-join params ";") b64)))

(defun codetracer-graphics--rgb-hex (r g b)
  "Format integer channels R, G, B as a `#rrggbb' hex color string."
  (format "#%02x%02x%02x"
          (max 0 (min 255 (or r 0)))
          (max 0 (min 255 (or g 0)))
          (max 0 (min 255 (or b 0)))))

(defun codetracer-graphics-encode-octant-lines (grid cols rows)
  "Encode RGB pixel GRID into ROWS propertized TrueColor lines of width COLS.
Each cell uses an upper half-block glyph with 24-bit `:foreground' and
`:background' faces."
  (let* ((c (max 1 (truncate (or cols (plist-get grid :width) 1))))
         (r (max 1 (truncate (or rows (/ (1+ (or (plist-get grid :height) 2)) 2)))))
         (scaled (car (codetracer-graphics-crop-and-scale-grid
                       grid 0 (plist-get grid :height) c (* r 2))))
         (px (plist-get scaled :pixels))
         (lines nil))
    (dotimes (row r)
      (let ((y-top (* row 2))
            (y-bot (1+ (* row 2)))
            (chunks nil)
            (cur-fg nil)
            (cur-bg nil)
            (run 0))
        (dotimes (col c)
          (let* ((it (* (+ (* y-top c) col) 3))
                 (ib (* (+ (* y-bot c) col) 3))
                 (fg (codetracer-graphics--rgb-hex
                      (aref px it) (aref px (+ it 1)) (aref px (+ it 2))))
                 (bg (codetracer-graphics--rgb-hex
                      (aref px ib) (aref px (+ ib 1)) (aref px (+ ib 2)))))
            (if (and (equal fg cur-fg) (equal bg cur-bg))
                (setq run (1+ run))
              (when (> run 0)
                (push (propertize (make-string run ?▀)
                                  'face (list :foreground cur-fg :background cur-bg))
                      chunks))
              (setq cur-fg fg cur-bg bg run 1))))
        (when (> run 0)
          (push (propertize (make-string run ?▀)
                            'face (list :foreground cur-fg :background cur-bg))
                chunks))
        (push (apply #'concat (nreverse chunks)) lines)))
    (nreverse lines)))

;;;; Backend detection & terminal writer

(defun codetracer-graphics--env-get (name &optional env)
  "Look up environment variable NAME in alist ENV, or via `getenv'."
  (if env
      (cdr (assoc name env))
    (getenv name)))

(defun codetracer-graphics-detect-backend (&optional env has-gui)
  "Detect the best graphics backend for environment alist ENV.
When HAS-GUI is non-nil (or when ENV is nil and `display-images-p'),
returns `gui'.  Otherwise returns `kitty', `sixel', `iterm2', or `octant'."
  (let ((gui (if env has-gui (or has-gui (display-images-p)))))
    (if gui
        'gui
      (let ((term (downcase (or (codetracer-graphics--env-get "TERM" env) "")))
            (prog (downcase (or (codetracer-graphics--env-get "TERM_PROGRAM" env) "")))
            (kitty-id (codetracer-graphics--env-get "KITTY_WINDOW_ID" env))
            (tmux (codetracer-graphics--env-get "TMUX" env))
            (iterm-id (codetracer-graphics--env-get "ITERM_SESSION_ID" env)))
        (cond
         ((or (and kitty-id (not (string-empty-p kitty-id)))
              (string-match-p "kitty\\|ghostty\\|wezterm" term)
              (string-match-p "kitty\\|ghostty\\|wezterm" prog))
          'kitty)
         ((or (and tmux (not (string-empty-p tmux)))
              (string-match-p "sixel\\|mlterm\\|foot\\|yaft" term))
          'sixel)
         ((or (string= prog "iterm.app")
              (and iterm-id (not (string-empty-p iterm-id))))
          'iterm2)
         (t 'octant))))))

(defun codetracer-graphics-resolve-backend (&optional env)
  "Resolve the active graphics backend symbol, or nil if disabled.
When ENV is non-nil, auto-detection inspects ENV directly."
  (pcase codetracer-graphics-backend
    ((or 'nil 'none) nil)
    ('gui (and (display-images-p) 'gui))
    ((and b (guard (memq b '(sixel kitty iterm2 octant)))) b)
    ('auto
     (cond
      ((display-images-p) 'gui)
      ((or env (not noninteractive))
       (codetracer-graphics-detect-backend env nil))
      (t nil)))
    (_ nil)))

(defun codetracer-graphics-available-p ()
  "Return non-nil when CodeTracer graphics can render in this Emacs."
  (not (null (codetracer-graphics-resolve-backend))))

(defun codetracer-graphics--default-writer (bytes)
  "Send terminal escape BYTES through `send-string-to-terminal'."
  (when (and (stringp bytes)
             (not (string-empty-p bytes))
             (not noninteractive)
             (not (display-graphic-p)))
    (send-string-to-terminal bytes)))

(defun codetracer-graphics-write-escape (bytes)
  "Emit raw escape BYTES through `codetracer-graphics-writer' or the terminal."
  (when (and (stringp bytes) (not (string-empty-p bytes)))
    (funcall (or codetracer-graphics-writer
                 #'codetracer-graphics--default-writer)
             bytes)
    t))

(defun codetracer-graphics-place-escape (screen-row screen-col payload)
  "Wrap PAYLOAD with cursor save, 1-based SCREEN-ROW and SCREEN-COL CUP, restore."
  (format "\e[s\e[%d;%dH%s\e[u"
          (max 1 (truncate (or screen-row 1)))
          (max 1 (truncate (or screen-col 1)))
          payload))

;;;; Shared renderer bridge (`ct-md-tui` / `ct-rich-render` + Python stdlib crop)

(defun codetracer-graphics-find-renderer ()
  "Locate CodeTracer's Rich HTML renderer binary, or return nil."
  (let ((candidates (delq nil
                          (list codetracer-graphics-renderer
                                (getenv "CODETRACER_GRAPHICS_RENDERER")
                                "/tmp/ct-md-tui-iterm"
                                "/tmp/ct-md-tui"
                                "ct-md-tui"
                                "ct-rich-render"))))
    (seq-some (lambda (cmd)
                (cond
                 ((and (file-name-absolute-p cmd) (file-executable-p cmd)) cmd)
                 ((executable-find cmd))))
              candidates)))

(defconst codetracer-graphics--py-crop-helper
  "import struct, sys, zlib
def read_png(path):
    with open(path, 'rb') as f:
        data = f.read()
    pos, idat, plte = 8, bytearray(), None
    w = h = bd = ct = 0
    while pos + 8 <= len(data):
        ln, kind = struct.unpack('>I4s', data[pos:pos+8])
        chunk = data[pos+8:pos+8+ln]
        pos += 12 + ln
        if kind == b'IHDR':
            w, h, bd, ct = struct.unpack('>IIBB', chunk[:10])
        elif kind == b'PLTE':
            plte = chunk
        elif kind == b'IDAT':
            idat.extend(chunk)
        elif kind == b'IEND':
            break
    raw = zlib.decompress(bytes(idat))
    bpp = {0:1, 2:3, 3:1, 4:2, 6:4}[ct]
    stride = w * bpp
    out = bytearray(h * stride)
    prev = bytes(stride)
    p = 0
    for y in range(h):
        ft = raw[p]; p += 1
        row = bytearray(raw[p:p+stride]); p += stride
        if ft == 1:
            for i in range(bpp, stride): row[i] = (row[i] + row[i-bpp]) & 0xff
        elif ft == 2:
            for i in range(stride): row[i] = (row[i] + prev[i]) & 0xff
        elif ft == 3:
            for i in range(stride):
                a = row[i-bpp] if i >= bpp else 0
                row[i] = (row[i] + ((a + prev[i]) >> 1)) & 0xff
        elif ft == 4:
            for i in range(stride):
                a = row[i-bpp] if i >= bpp else 0
                b = prev[i]
                c = prev[i-bpp] if i >= bpp else 0
                pa, pb, pc = abs(b-c), abs(a-c), abs(a+b-2*c)
                pr = a if (pa <= pb and pa <= pc) else (b if pb <= pc else c)
                row[i] = (row[i] + pr) & 0xff
        out[y*stride:(y+1)*stride] = row
        prev = row
    rgb = bytearray(w * h * 3)
    di = 0
    if ct == 2: rgb[:] = out
    elif ct == 6:
        for i in range(0, len(out), 4):
            rgb[di:di+3] = out[i:i+3]; di += 3
    elif ct == 0:
        for v in out: rgb[di] = rgb[di+1] = rgb[di+2] = v; di += 3
    elif ct == 4:
        for i in range(0, len(out), 2):
            v = out[i]; rgb[di] = rgb[di+1] = rgb[di+2] = v; di += 3
    elif ct == 3 and plte:
        for idx in out:
            o = idx * 3; rgb[di:di+3] = plte[o:o+3]; di += 3
    return w, h, rgb
def write_png(path, w, h, rgb):
    def ck(k, p):
        b = k + p
        return struct.pack('>I', len(p)) + b + struct.pack('>I', zlib.crc32(b) & 0xffffffff)
    raw = bytearray(); stride = w * 3
    for y in range(h):
        raw.append(0); raw.extend(rgb[y*stride:(y+1)*stride])
    ihdr = struct.pack('>IIBBBBB', w, h, 8, 2, 0, 0, 0)
    with open(path, 'wb') as f:
        f.write(b'\\x89PNG\\r\\n\\x1a\\n' + ck(b'IHDR', ihdr) + ck(b'IDAT', zlib.compress(bytes(raw), 1)) + ck(b'IEND', b''))
mode, src, sy, vh, ow, oh, dst = sys.argv[1], sys.argv[2], int(sys.argv[3]), int(sys.argv[4]), int(sys.argv[5]), int(sys.argv[6]), sys.argv[7]
w, h, rgb = read_png(src)
sy0 = max(0, min(max(0, h - vh), sy))
ch = max(1, min(vh, h - sy0))
res = bytearray(ow * oh * 3); di = 0
for y in range(oh):
    yy = sy0 + min(ch - 1, (y * ch) // oh)
    rb = yy * w * 3
    for x in range(ow):
        xx = min(w - 1, (x * w) // ow)
        si = rb + xx * 3
        res[di:di+3] = rgb[si:si+3]; di += 3
if mode == 'png':
    write_png(dst, ow, oh, res)
else:
    with open(dst, 'wb') as f:
        f.write(struct.pack('>II', ow, oh))
        f.write(res)
"
  "Stdlib-only Python 3 script for cropping and resizing compressed PNG files.")

(defun codetracer-graphics--read-file-bytes (path)
  "Read raw unibyte contents of file PATH."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally path)
    (buffer-string)))

(defun codetracer-graphics--write-file-bytes (path bytes)
  "Write raw unibyte BYTES to file PATH."
  (let ((coding-system-for-write 'binary))
    (with-temp-file path
      (set-buffer-multibyte nil)
      (insert (codetracer-graphics--unibyte bytes)))))

(defun codetracer-graphics-crop-png-file (png-path scroll-px view-h out-w out-h mode)
  "Crop and scale PNG-PATH at SCROLL-PX for VIEW-H to OUT-W by OUT-H.
MODE is \"png\" (returns unibyte PNG bytes) or \"rgb\" (returns grid plist)."
  (let ((py (executable-find "python3")))
    (when (and py (file-readable-p png-path))
      (let* ((out-path (make-temp-file "codetracer-gfx-" nil
                                       (if (equal mode "png") ".png" ".rgb")))
             (exit (unwind-protect
                       (call-process py nil nil nil
                                     "-c" codetracer-graphics--py-crop-helper
                                     (or mode "rgb")
                                     png-path
                                     (number-to-string (max 0 (truncate (or scroll-px 0))))
                                     (number-to-string (max 1 (truncate (or view-h 1))))
                                     (number-to-string (max 1 (truncate (or out-w 1))))
                                     (number-to-string (max 1 (truncate (or out-h 1))))
                                     out-path)
                     nil)))
        (unwind-protect
            (when (and (eql exit 0) (file-readable-p out-path))
              (let ((bytes (codetracer-graphics--read-file-bytes out-path)))
                (if (equal mode "png")
                    bytes
                  (when (>= (length bytes) 8)
                    (let* ((rw (codetracer-graphics--read-u32be bytes 0))
                           (rh (codetracer-graphics--read-u32be bytes 4))
                           (plen (- (length bytes) 8))
                           (pixels (make-vector plen 0)))
                      (dotimes (i plen)
                        (aset pixels i (aref bytes (+ i 8))))
                      (list :width rw :height rh :pixels pixels))))))
          (when (file-exists-p out-path)
            (ignore-errors (delete-file out-path))))))))

(cl-defun codetracer-graphics-render-source
    (source &key (theme 'dark) (px-width 640) (px-height 960) (use-renderer t))
  "Render SOURCE plist into PNG bytes/path or a synthetic RGB pixel grid.
Optional keys THEME, PX-WIDTH, PX-HEIGHT, and USE-RENDERER control rendering."
  (let ((w (max 160 (truncate px-width)))
        (h (max 160 (truncate px-height))))
    (cond
     ((plist-get source :grid)
      (let ((g (plist-get source :grid)))
        (list :grid g :width (plist-get g :width) :height (plist-get g :height))))
     ((plist-get source :png-bytes)
      (let* ((bytes (codetracer-graphics--unibyte (plist-get source :png-bytes)))
             (dims (codetracer-graphics-parse-png-dimensions bytes)))
        (list :png-bytes bytes :width (or (car dims) w) :height (or (cdr dims) h))))
     ((plist-get source :png-base64)
      (let* ((bytes (codetracer-graphics--unibyte
                     (base64-decode-string (plist-get source :png-base64))))
             (dims (codetracer-graphics-parse-png-dimensions bytes)))
        (list :png-bytes bytes :width (or (car dims) w) :height (or (cdr dims) h))))
     ((and (plist-get source :png-path)
           (file-readable-p (plist-get source :png-path)))
      (let* ((path (plist-get source :png-path))
             (bytes (codetracer-graphics--read-file-bytes path))
             (dims (codetracer-graphics-parse-png-dimensions bytes)))
        (list :png-path path :png-bytes bytes
              :width (or (car dims) w) :height (or (cdr dims) h))))
     (t
      (let ((renderer (and use-renderer (codetracer-graphics-find-renderer))))
        (or
         (when renderer
           (let* ((key (list renderer
                             (plist-get source :file)
                             (plist-get source :view)
                             (and (plist-get source :html)
                                  (md5 (plist-get source :html)))
                             w theme))
                  (cached (gethash key codetracer-graphics--render-cache)))
             (if (and cached (file-readable-p (plist-get cached :png-path)))
                 cached
               (let* ((out-png (make-temp-file "codetracer-gfx-" nil ".png"))
                      (tmp-html nil)
                      (args nil))
                 (cond
                  ((and (plist-get source :file)
                        (file-readable-p (plist-get source :file)))
                   (push (plist-get source :file) args))
                  ((plist-get source :html)
                   (setq tmp-html (make-temp-file "codetracer-gfx-" nil ".html"))
                   (with-temp-file tmp-html
                     (insert (plist-get source :html)))
                   (push tmp-html args))
                  ((eq (plist-get source :view) 'visualizer)
                   (push "--html-demo" args))
                  ((eq (plist-get source :view) 'eventlog)
                   (push "--event-log-demo" args))
                  ((file-readable-p codetracer-graphics-default-demo)
                   (push codetracer-graphics-default-demo args))
                  (t
                   (push "--html-demo" args)))
                 (setq args (append (nreverse args)
                                    (list "--export-png" out-png
                                          "--width" (number-to-string w)
                                          (format "--theme=%s"
                                                  (if (eq theme 'light) "light" "dark")))))
                 (let ((exit (apply #'call-process renderer nil nil nil args)))
                   (when (and tmp-html (file-exists-p tmp-html))
                     (ignore-errors (delete-file tmp-html)))
                   (if (and (eql exit 0) (file-readable-p out-png))
                       (let* ((bytes (codetracer-graphics--read-file-bytes out-png))
                              (dims (codetracer-graphics-parse-png-dimensions bytes))
                              (entry (list :png-path out-png
                                           :png-bytes bytes
                                           :width (or (car dims) w)
                                           :height (or (cdr dims) h))))
                         (puthash key entry codetracer-graphics--render-cache)
                         entry)
                     (when (file-exists-p out-png)
                       (ignore-errors (delete-file out-png)))
                     nil))))))
         (let ((grid (codetracer-graphics-synthetic-grid
                      (or (plist-get source :view) 'tall)
                      (min w 320) h theme)))
           (list :grid grid
                 :width (plist-get grid :width)
                 :height (plist-get grid :height)))))))))

(defun codetracer-graphics--ensure-png (rendered scroll-px view-h target-w target-h)
  "Return unibyte PNG bytes for RENDERED cropped at SCROLL-PX and VIEW-H.
Scales output to TARGET-W by TARGET-H when cropping."
  (cond
   ((plist-get rendered :grid)
    (let ((cropped (car (codetracer-graphics-crop-and-scale-grid
                         (plist-get rendered :grid)
                         scroll-px view-h target-w target-h))))
      (codetracer-graphics-encode-png cropped)))
   ((and (plist-get rendered :png-path)
         (or (and scroll-px (> scroll-px 0))
             (and view-h (plist-get rendered :height)
                  (< view-h (plist-get rendered :height)))))
    (or (codetracer-graphics-crop-png-file
         (plist-get rendered :png-path) scroll-px view-h target-w target-h "png")
        (plist-get rendered :png-bytes)))
   (t (plist-get rendered :png-bytes))))

(defun codetracer-graphics--ensure-grid (rendered scroll-px view-h target-w target-h)
  "Return an RGB pixel grid for RENDERED cropped at SCROLL-PX and VIEW-H.
Scales output to TARGET-W by TARGET-H."
  (if (plist-get rendered :grid)
      (car (codetracer-graphics-crop-and-scale-grid
            (plist-get rendered :grid) scroll-px view-h target-w target-h))
    (let ((path (plist-get rendered :png-path))
          (tmp nil))
      (when (and (not path) (plist-get rendered :png-bytes))
        (setq tmp (make-temp-file "codetracer-gfx-" nil ".png"))
        (codetracer-graphics--write-file-bytes tmp (plist-get rendered :png-bytes))
        (setq path tmp))
      (unwind-protect
          (or (and path (codetracer-graphics-crop-png-file
                         path scroll-px view-h target-w target-h "rgb"))
              (codetracer-graphics-synthetic-grid 'tall target-w target-h 'dark))
        (when (and tmp (file-exists-p tmp))
          (ignore-errors (delete-file tmp)))))))

(cl-defun codetracer-graphics-emit
    (backend rendered &key (cols 40) (rows 10) (scroll-px 0) view-h
             (screen-row 1) (screen-col 1) kitty-id (cell-px-w 8) (cell-px-h 16))
  "Emit RENDERED using BACKEND into a COLS by ROWS region.
SCROLL-PX, VIEW-H, SCREEN-ROW, SCREEN-COL, KITTY-ID, CELL-PX-W, and
CELL-PX-H control viewport cropping and placement.  Returns a result plist."
  (let* ((c (max 1 (truncate cols)))
         (r (max 1 (truncate rows)))
         (vh (or view-h (* r cell-px-h))))
    (pcase backend
      ('gui
       (let* ((png (codetracer-graphics--ensure-png
                    rendered scroll-px vh (min (* c cell-px-w) 960) (min (* r cell-px-h) 960)))
              (img (and png (image-type-available-p 'png)
                        (create-image png 'png t))))
         (list :backend 'gui :image img :png-bytes png)))
      ('octant
       (let* ((grid (codetracer-graphics--ensure-grid rendered scroll-px vh c (* r 2)))
              (lines (codetracer-graphics-encode-octant-lines grid c r)))
         (list :backend 'octant :lines lines)))
      ('sixel
       (let* ((grid (codetracer-graphics--ensure-grid
                     rendered scroll-px vh (min (* c cell-px-w) 640) (min (* r cell-px-h) 640)))
              (payload (codetracer-graphics-encode-sixel grid))
              (esc (codetracer-graphics-place-escape screen-row screen-col payload)))
         (codetracer-graphics-write-escape esc)
         (list :backend 'sixel :payload payload :escape esc)))
      ('kitty
       (let* ((kid (or kitty-id (codetracer-graphics-alloc-kitty-id)))
              (png (codetracer-graphics--ensure-png
                    rendered scroll-px vh (min (* c cell-px-w) 800) (min (* r cell-px-h) 800)))
              (payload (codetracer-graphics-encode-kitty png :id kid :cols c :rows r))
              (esc (codetracer-graphics-place-escape screen-row screen-col payload)))
         (codetracer-graphics-write-escape esc)
         (list :backend 'kitty :kitty-id kid :payload payload :escape esc)))
      ('iterm2
       (let* ((png (codetracer-graphics--ensure-png
                    rendered scroll-px vh (min (* c cell-px-w) 800) (min (* r cell-px-h) 800)))
              (payload (codetracer-graphics-encode-iterm2 png :cols c :rows r))
              (esc (codetracer-graphics-place-escape screen-row screen-col payload)))
         (codetracer-graphics-write-escape esc)
         (list :backend 'iterm2 :payload payload :escape esc)))
      (_ nil))))

;;;; Nested Inline Graphics API (anchors graphics inside regular panel buffers)

(defun codetracer-graphics--blank-block (rows &optional alt-text)
  "Build an overlay placeholder string of ROWS lines with optional ALT-TEXT."
  (let ((lines nil))
    (dotimes (i (max 1 rows))
      (push (if (and (= i 0) alt-text (not (string-empty-p alt-text)))
                (propertize alt-text 'face 'shadow)
              " ")
            lines))
    (concat "\n" (string-join (nreverse lines) "\n"))))

(defun codetracer-graphics--line-end-pos (line)
  "Return the end-of-line position for 1-based LINE in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (forward-line (max 0 (1- line)))
    (line-end-position)))

(defun codetracer-graphics--nested-rel-row (table anchor-line start-line)
  "Compute 0-based visual row offset for ANCHOR-LINE below START-LINE.
Accounts for heights of earlier nested graphics in TABLE."
  (let ((rel (1+ (- anchor-line start-line))))
    (maphash (lambda (_id rec)
               (let ((l (plist-get rec :line)))
                 (when (and (< l anchor-line) (>= l start-line))
                   (setq rel (+ rel (plist-get rec :height-rows))))))
             table)
    rel))

(defun codetracer-graphics--paint-nested-entry (buffer entry window)
  "Render or cull nested graphic ENTRY in BUFFER for WINDOW."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((ov (plist-get entry :overlay))
             (line (max 1 (min (max 1 (count-lines (point-min) (point-max)))
                               (truncate (or (plist-get entry :line) 1)))))
             (rows (max 1 (truncate (or (plist-get entry :height-rows) 6))))
             (backend (or (plist-get entry :backend)
                          (codetracer-graphics-resolve-backend)
                          (codetracer-graphics-detect-backend)))
             (edges (and window (window-live-p window) (window-edges window)))
             (win-left (if edges (nth 0 edges) 0))
             (win-top (if edges (nth 1 edges) 0))
             (win-w (if (and window (window-live-p window))
                        (max 1 (window-body-width window))
                      40))
             (win-h (if (and window (window-live-p window))
                        (max 1 (window-body-height window))
                      20))
             (cols (min win-w (or (plist-get entry :width-cols) win-w)))
             (cell-w (or (plist-get entry :cell-px-w) 8))
             (cell-h (or (plist-get entry :cell-px-h) 16))
             (rendered (or (plist-get entry :rendered)
                           (codetracer-graphics-render-source
                            (plist-get entry :spec)
                            :px-width (* cols cell-w)
                            :px-height (* rows cell-h)
                            :theme (or (plist-get entry :theme) 'dark)
                            :use-renderer (if (plist-member (plist-get entry :spec) :use-renderer)
                                              (plist-get (plist-get entry :spec) :use-renderer)
                                            t)))))
        (plist-put entry :line line)
        (plist-put entry :rendered rendered)
        (let ((pos (codetracer-graphics--line-end-pos line)))
          (if (and ov (overlay-buffer ov))
              (move-overlay ov pos pos buffer)
            (setq ov (make-overlay pos pos buffer))
            (overlay-put ov 'codetracer-nested-graphic (plist-get entry :id))
            (plist-put entry :overlay ov)))
        (pcase backend
          ('gui
           (let* ((res (codetracer-graphics-emit
                        'gui rendered
                        :cols cols :rows rows
                        :scroll-px (or (plist-get entry :scroll-px) 0)
                        :cell-px-w cell-w :cell-px-h cell-h))
                  (img (plist-get res :image))
                  (alt (or (plist-get entry :alt-text) "[graphic]")))
             (overlay-put ov 'after-string
                          (if img
                              (concat "\n" (propertize alt 'display img))
                            (codetracer-graphics--blank-block rows alt)))
             (plist-put entry :image img)
             (plist-put entry :visible (not (null window)))))
          ('octant
           (let* ((res (codetracer-graphics-emit
                        'octant rendered
                        :cols cols :rows rows
                        :scroll-px (or (plist-get entry :scroll-px) 0)
                        :cell-px-w cell-w :cell-px-h cell-h))
                  (lines (plist-get res :lines)))
             (overlay-put ov 'after-string (concat "\n" (string-join lines "\n")))
             (plist-put entry :visible (not (null window)))))
          (_
           (overlay-put ov 'after-string
                        (codetracer-graphics--blank-block
                         rows (plist-get entry :alt-text)))
           (if (not (and window (window-live-p window)))
               (progn
                 (when-let ((kid (plist-get entry :kitty-id)))
                   (codetracer-graphics-write-escape
                    (codetracer-graphics-encode-kitty-delete kid))
                   (plist-put entry :kitty-id nil))
                 (plist-put entry :visible nil))
             (let* ((start-line (line-number-at-pos (window-start window)))
                    (rel-top (codetracer-graphics--nested-rel-row
                              codetracer-graphics--nested line start-line))
                    (rel-bot (+ rel-top rows -1)))
               (if (or (< line start-line) (>= rel-top win-h) (< rel-bot 0))
                   (progn
                     (when-let ((kid (plist-get entry :kitty-id)))
                       (codetracer-graphics-write-escape
                        (codetracer-graphics-encode-kitty-delete kid))
                       (plist-put entry :kitty-id nil))
                     (plist-put entry :visible nil))
                 (let* ((clip-top (max 0 (- rel-top)))
                        (vis-start (max 0 rel-top))
                        (vis-end (min (1- win-h) rel-bot))
                        (vis-rows (1+ (- vis-end vis-start)))
                        (eff-scroll (+ (or (plist-get entry :scroll-px) 0)
                                       (* clip-top cell-h)))
                        (screen-row (+ win-top 1 vis-start))
                        (screen-col (1+ win-left))
                        (res (codetracer-graphics-emit
                              backend rendered
                              :cols cols :rows vis-rows
                              :scroll-px eff-scroll
                              :view-h (* vis-rows cell-h)
                              :screen-row screen-row
                              :screen-col screen-col
                              :kitty-id (plist-get entry :kitty-id)
                              :cell-px-w cell-w :cell-px-h cell-h)))
                   (plist-put entry :kitty-id (plist-get res :kitty-id))
                   (plist-put entry :screen-row screen-row)
                   (plist-put entry :screen-col screen-col)
                   (plist-put entry :visible-rows vis-rows)
                   (plist-put entry :visible t)))))))))))

(defun codetracer-graphics-refresh-buffer (&optional buffer window)
  "Re-evaluate visibility culling and positions for nested graphics in BUFFER.
WINDOW defaults to the live window showing BUFFER."
  (let ((buf (or buffer (current-buffer))))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when codetracer-graphics--nested
          (let ((win (or window (get-buffer-window buf t)))
                (ordered nil))
            (maphash (lambda (_id rec) (push rec ordered))
                     codetracer-graphics--nested)
            (setq ordered (sort ordered (lambda (a b)
                                          (< (or (plist-get a :line) 1)
                                             (or (plist-get b :line) 1)))))
            (dolist (rec ordered)
              (codetracer-graphics--paint-nested-entry buf rec win))))))))

(defun codetracer-graphics--on-window-scroll (window _new-start)
  "Refresh nested graphics when WINDOW scrolls."
  (when (window-live-p window)
    (codetracer-graphics-refresh-buffer (window-buffer window) window)))

(defun codetracer-graphics--on-window-config-change ()
  "Refresh nested graphics in the current buffer for the active layout."
  (codetracer-graphics-refresh-buffer (current-buffer)))

(defun codetracer-graphics--on-kill-buffer ()
  "Clean up all nested graphics when a panel buffer is killed."
  (codetracer-graphics-clear-nested (current-buffer)))

(defun codetracer-graphics--install-buffer-hooks ()
  "Attach buffer-local scroll, resize, and teardown hooks."
  (add-hook 'window-scroll-functions #'codetracer-graphics--on-window-scroll nil t)
  (add-hook 'window-configuration-change-hook
            #'codetracer-graphics--on-window-config-change nil t)
  (add-hook 'kill-buffer-hook #'codetracer-graphics--on-kill-buffer nil t))

(defun codetracer-graphics-insert-nested (buffer spec)
  "Insert or update a nested inline graphic described by SPEC in BUFFER.
SPEC is a plist carrying `:id', `:line', `:height_rows' (or `:height-rows'),
`:width_cols' (or `:width-cols'), `:scroll_px' (or `:scroll-px'),
`:alt_text' (or `:alt-text'), `:backend', and one image source among
`:png-base64', `:png_base64', `:png-path', `:png_path', `:png-bytes',
`:html', or `:grid'."
  (when (and (buffer-live-p buffer) spec)
    (with-current-buffer buffer
      (unless codetracer-graphics--nested
        (setq codetracer-graphics--nested (make-hash-table :test #'equal))
        (codetracer-graphics--install-buffer-hooks))
      (let* ((line (or (plist-get spec :line) 1))
             (id (format "%s" (or (plist-get spec :id)
                                  (format "nested-%s" line))))
             (norm-spec (list :png-base64 (or (plist-get spec :png-base64)
                                              (plist-get spec :png_base64))
                              :png-path (or (plist-get spec :png-path)
                                            (plist-get spec :png_path))
                              :png-bytes (or (plist-get spec :png-bytes)
                                             (plist-get spec :png_bytes))
                              :html (plist-get spec :html)
                              :grid (plist-get spec :grid)
                              :view (plist-get spec :view)
                              :use-renderer (if (plist-member spec :use-renderer)
                                                (plist-get spec :use-renderer)
                                              t)))
             (existing (gethash id codetracer-graphics--nested))
             (entry (or existing (list :id id))))
        (plist-put entry :line line)
        (plist-put entry :height-rows (max 1 (or (plist-get spec :height-rows)
                                                 (plist-get spec :height_rows)
                                                 6)))
        (plist-put entry :width-cols (or (plist-get spec :width-cols)
                                         (plist-get spec :width_cols)))
        (plist-put entry :scroll-px (or (plist-get spec :scroll-px)
                                        (plist-get spec :scroll_px)
                                        0))
        (plist-put entry :alt-text (or (plist-get spec :alt-text)
                                       (plist-get spec :alt_text)))
        (plist-put entry :backend (plist-get spec :backend))
        (plist-put entry :theme (plist-get spec :theme))
        (plist-put entry :cell-px-w (or (plist-get spec :cell-px-w) 8))
        (plist-put entry :cell-px-h (or (plist-get spec :cell-px-h) 16))
        (plist-put entry :spec norm-spec)
        (plist-put entry :rendered nil)
        (puthash id entry codetracer-graphics--nested)
        (codetracer-graphics--paint-nested-entry
         buffer entry (get-buffer-window buffer t))
        entry))))

(defun codetracer-graphics-sync-nested (buffer specs)
  "Reconcile nested inline graphics in BUFFER with list SPECS."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((keep (make-hash-table :test #'equal))
            (idx 0))
        (dolist (spec specs)
          (setq idx (1+ idx))
          (let ((id (format "%s" (or (plist-get spec :id)
                                     (format "nested-%s"
                                             (or (plist-get spec :line) idx))))))
            (puthash id t keep)
            (codetracer-graphics-insert-nested buffer spec)))
        (when codetracer-graphics--nested
          (let ((drop nil))
            (maphash (lambda (id _rec)
                       (unless (gethash id keep)
                         (push id drop)))
                     codetracer-graphics--nested)
            (dolist (id drop)
              (codetracer-graphics-clear-nested buffer id))))))))

(defun codetracer-graphics-clear-nested (buffer &optional id)
  "Remove nested graphic ID, or all nested graphics, from BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when codetracer-graphics--nested
        (let ((targets (if id
                           (list (format "%s" id))
                         (let ((keys nil))
                           (maphash (lambda (k _v) (push k keys))
                                    codetracer-graphics--nested)
                           keys))))
          (dolist (tid targets)
            (when-let ((rec (gethash tid codetracer-graphics--nested)))
              (when-let ((ov (plist-get rec :overlay)))
                (when (overlay-buffer ov)
                  (delete-overlay ov)))
              (when-let ((kid (plist-get rec :kitty-id)))
                (codetracer-graphics-write-escape
                 (codetracer-graphics-encode-kitty-delete kid)))
              (remhash tid codetracer-graphics--nested)))
          (when (= (hash-table-count codetracer-graphics--nested) 0)
            (setq codetracer-graphics--nested nil)))))))

;;;; Interactive custom panel (`M-x codetracer-graphics-panel`)

(defun codetracer-graphics--scrollbar-glyphs (clip &optional slots)
  "Render a proportional ASCII/block scrollbar for CLIP across SLOTS cells."
  (let* ((n (max 4 (or slots 10)))
         (th (plist-get clip :total-h))
         (vh (plist-get clip :view-h))
         (max-s (plist-get clip :max-scroll-px))
         (sc (plist-get clip :scroll-px))
         (thumb-len (max 1 (min n (round (/ (* n (float vh)) th)))))
         (max-top (max 0 (- n thumb-len)))
         (thumb-top (if (<= max-s 0) 0 (round (/ (* max-top (float sc)) max-s))))
         (chars nil))
    (dotimes (i n)
      (push (if (and (>= i thumb-top) (< i (+ thumb-top thumb-len))) ?█ ?░)
            chars))
    (apply #'string (nreverse chars))))

(defun codetracer-graphics--panel-clear-kitty (st)
  "Emit a Kitty delete command for panel state ST when active."
  (when-let ((kid (plist-get st :kitty-id)))
    (codetracer-graphics-write-escape
     (codetracer-graphics-encode-kitty-delete kid))
    (plist-put st :kitty-id nil)))

(defun codetracer-graphics--panel-source (st)
  "Build the render source plist for panel state ST."
  (let ((file (plist-get st :file-path))
        (view (plist-get st :view)))
    (cond
     ((and file (string-match-p "\\.png\\'" (downcase file)))
      (list :png-path file))
     (file
      (list :file file))
     ((and (eq view 'tall)
           (plist-get st :use-renderer)
           (file-readable-p codetracer-graphics-default-demo))
      (list :file codetracer-graphics-default-demo :view 'tall))
     (t (list :view view)))))

(defun codetracer-graphics-panel-render (&optional force)
  "Render the active viewport slice of the current graphics panel buffer.
When FORCE is non-nil, re-render the underlying source image."
  (let ((st codetracer-graphics--panel-state))
    (when st
      (let* ((buf (current-buffer))
             (win (or (get-buffer-window buf t) (selected-window)))
             (edges (and (window-live-p win) (window-edges win)))
             (win-left (if edges (nth 0 edges) 0))
             (win-top (if edges (nth 1 edges) 0))
             (cols (max 10 (if (window-live-p win) (window-body-width win) 60)))
             (rows (max 4 (if (window-live-p win) (window-body-height win) 24)))
             (cell-w (plist-get st :cell-px-w))
             (cell-h (plist-get st :cell-px-h))
             (px-w (* cols cell-w))
             (view-h (* rows cell-h))
             (backend (plist-get st :backend)))
        (when (or force
                  (null (plist-get st :rendered))
                  (not (eql (plist-get st :rendered-w) px-w)))
          (let ((rendered (codetracer-graphics-render-source
                           (codetracer-graphics--panel-source st)
                           :px-width px-w
                           :px-height (max (* view-h 3) 720)
                           :theme (plist-get st :theme)
                           :use-renderer (plist-get st :use-renderer))))
            (plist-put st :rendered rendered)
            (plist-put st :rendered-w px-w)
            (plist-put st :total-h (or (plist-get rendered :height) (* view-h 3)))))
        (let* ((clip (codetracer-graphics-clip-viewport
                      (plist-get st :total-h) view-h (plist-get st :scroll-px) rows))
               (label (if (plist-get st :file-path)
                          (file-name-nondirectory (plist-get st :file-path))
                        (symbol-name (plist-get st :view))))
               (bar (codetracer-graphics--scrollbar-glyphs clip 10)))
          (plist-put st :scroll-px (plist-get clip :scroll-px))
          (plist-put st :view-h view-h)
          (plist-put st :clip clip)
          (setq mode-line-format
                (list ""
                      (format " CodeTracer Graphics | %s | %s | %s | %d/%dpx (%d%%%%) [%s] | j/k g t v q "
                              label backend (plist-get st :theme)
                              (plist-get clip :scroll-px)
                              (plist-get clip :total-h)
                              (plist-get clip :pct)
                              bar)))
          (unless (eq backend 'kitty)
            (codetracer-graphics--panel-clear-kitty st))
          (let ((inhibit-read-only t)
                (defer-term (and (not noninteractive)
                                 (null codetracer-graphics-writer)
                                 (memq backend '(sixel kitty iterm2))))
                (deferred-esc nil)
                (res nil))
            (if defer-term
                ;; Capture escape without writing yet so Emacs finishes buffer
                ;; & mode-line redisplay first and cannot wipe the terminal image.
                (let ((codetracer-graphics-writer
                       (lambda (bytes) (setq deferred-esc bytes))))
                  (setq res (codetracer-graphics-emit
                             backend (plist-get st :rendered)
                             :cols cols :rows rows
                             :scroll-px (plist-get clip :scroll-px)
                             :view-h view-h
                             :screen-row (1+ win-top)
                             :screen-col (1+ win-left)
                             :kitty-id (plist-get st :kitty-id)
                             :cell-px-w cell-w :cell-px-h cell-h)))
              (setq res (codetracer-graphics-emit
                         backend (plist-get st :rendered)
                         :cols cols :rows rows
                         :scroll-px (plist-get clip :scroll-px)
                         :view-h view-h
                         :screen-row (1+ win-top)
                         :screen-col (1+ win-left)
                         :kitty-id (plist-get st :kitty-id)
                         :cell-px-w cell-w :cell-px-h cell-h)))
            (erase-buffer)
            (pcase backend
              ('gui
               (if-let ((img (plist-get res :image)))
                   (insert-image img "[graphic]")
                 (insert "[CodeTracer Graphics: PNG support unavailable]")))
              ('octant
               (insert (string-join (plist-get res :lines) "\n")))
              (_
               (insert "")))
            (goto-char (point-min))
            (when (eq backend 'kitty)
              (plist-put st :kitty-id (plist-get res :kitty-id)))
            (plist-put st :last-result res)
            (force-mode-line-update)
            (when (and defer-term deferred-esc)
              (redisplay t)
              (let ((esc deferred-esc))
                (run-with-timer 0.03 nil
                                (lambda ()
                                  (codetracer-graphics-write-escape esc)))))
            res))))))

(defun codetracer-graphics-scroll-down (&optional pixels)
  "Scroll the graphics panel viewport down by PIXELS (default 4 cell rows)."
  (interactive)
  (when-let ((st codetracer-graphics--panel-state))
    (let ((delta (or pixels (* 4 (plist-get st :cell-px-h)))))
      (plist-put st :scroll-px (+ (plist-get st :scroll-px) delta))
      (codetracer-graphics-panel-render nil))))

(defun codetracer-graphics-scroll-up (&optional pixels)
  "Scroll the graphics panel viewport up by PIXELS (default 4 cell rows)."
  (interactive)
  (when-let ((st codetracer-graphics--panel-state))
    (let ((delta (or pixels (* 4 (plist-get st :cell-px-h)))))
      (plist-put st :scroll-px (- (plist-get st :scroll-px) delta))
      (codetracer-graphics-panel-render nil))))

(defun codetracer-graphics-page-down ()
  "Scroll the graphics panel down by one viewport page."
  (interactive)
  (when-let ((st codetracer-graphics--panel-state))
    (let ((page (max 128 (truncate (* 0.8 (max 160 (plist-get st :view-h)))))))
      (codetracer-graphics-scroll-down page))))

(defun codetracer-graphics-page-up ()
  "Scroll the graphics panel up by one viewport page."
  (interactive)
  (when-let ((st codetracer-graphics--panel-state))
    (let ((page (max 128 (truncate (* 0.8 (max 160 (plist-get st :view-h)))))))
      (codetracer-graphics-scroll-up page))))

(defun codetracer-graphics-scroll-top ()
  "Scroll the graphics panel to the top (0 px)."
  (interactive)
  (when-let ((st codetracer-graphics--panel-state))
    (plist-put st :scroll-px 0)
    (codetracer-graphics-panel-render nil)))

(defun codetracer-graphics-scroll-bottom ()
  "Scroll the graphics panel to the bottom."
  (interactive)
  (when-let ((st codetracer-graphics--panel-state))
    (plist-put st :scroll-px (or (plist-get st :total-h) 0))
    (codetracer-graphics-panel-render nil)))

(defun codetracer-graphics--cycle-next (items current)
  "Return the element after CURRENT in list ITEMS, wrapping around."
  (let ((tail (cdr (memq current items))))
    (if tail (car tail) (car items))))

(defun codetracer-graphics-cycle-backend ()
  "Cycle the graphics panel backend (`gui'/`sixel'/`kitty'/`iterm2'/`octant')."
  (interactive)
  (when-let ((st codetracer-graphics--panel-state))
    (codetracer-graphics--panel-clear-kitty st)
    (let* ((ring (if (display-images-p)
                     (cons 'gui codetracer-graphics-terminal-backends)
                   codetracer-graphics-terminal-backends))
           (next (codetracer-graphics--cycle-next ring (plist-get st :backend))))
      (plist-put st :backend next)
      (codetracer-graphics-panel-render nil)
      next)))

(defun codetracer-graphics-toggle-theme ()
  "Toggle the graphics panel between dark and light themes."
  (interactive)
  (when-let ((st codetracer-graphics--panel-state))
    (let ((next (if (eq (plist-get st :theme) 'dark) 'light 'dark)))
      (plist-put st :theme next)
      (codetracer-graphics-panel-render t)
      next)))

(defun codetracer-graphics-cycle-view ()
  "Cycle the graphics panel built-in view (`tall' -> `visualizer' -> `eventlog')."
  (interactive)
  (when-let ((st codetracer-graphics--panel-state))
    (let ((next (codetracer-graphics--cycle-next
                 codetracer-graphics-views (plist-get st :view))))
      (plist-put st :file-path nil)
      (plist-put st :view next)
      (plist-put st :scroll-px 0)
      (codetracer-graphics-panel-render t)
      next)))

(defun codetracer-graphics-quit ()
  "Close the graphics panel and clean up all active graphics placements."
  (interactive)
  (when-let ((st codetracer-graphics--panel-state))
    (codetracer-graphics--panel-clear-kitty st))
  (let ((win (get-buffer-window (current-buffer) t)))
    (kill-buffer (current-buffer))
    (when (and win (window-live-p win) (> (length (window-list)) 1))
      (delete-window win))))

(defvar-keymap codetracer-graphics-mode-map
  :doc "Keymap for `codetracer-graphics-mode'."
  "j" #'codetracer-graphics-scroll-down
  "n" #'codetracer-graphics-scroll-down
  "<down>" #'codetracer-graphics-scroll-down
  "k" #'codetracer-graphics-scroll-up
  "p" #'codetracer-graphics-scroll-up
  "<up>" #'codetracer-graphics-scroll-up
  "SPC" #'codetracer-graphics-page-down
  "<next>" #'codetracer-graphics-page-down
  "DEL" #'codetracer-graphics-page-up
  "<prior>" #'codetracer-graphics-page-up
  "<" #'codetracer-graphics-scroll-top
  ">" #'codetracer-graphics-scroll-bottom
  "g" #'codetracer-graphics-cycle-backend
  "t" #'codetracer-graphics-toggle-theme
  "v" #'codetracer-graphics-cycle-view
  "q" #'codetracer-graphics-quit)

(define-derived-mode codetracer-graphics-mode special-mode "CT-Graphics"
  "Major mode for CodeTracer's custom tall graphics preview panel."
  (setq truncate-lines t
        cursor-type nil)
  (add-hook 'kill-buffer-hook
            (lambda ()
              (when codetracer-graphics--panel-state
                (codetracer-graphics--panel-clear-kitty
                 codetracer-graphics--panel-state)))
            nil t)
  (add-hook 'window-configuration-change-hook
            (lambda ()
              (when (and codetracer-graphics--panel-state
                         (get-buffer-window (current-buffer) t))
                (codetracer-graphics-panel-render nil)))
            nil t))

;;;###autoload
(cl-defun codetracer-graphics-panel
    (&optional target &key backend (theme 'dark) (use-renderer t))
  "Open CodeTracer's interactive tall graphics panel for TARGET.
TARGET may be nil (defaults to `codetracer-graphics-default-demo' if present
or the built-in `tall' view), a view symbol/string (`tall', `visualizer',
`eventlog'), or a file path.  Optional keys BACKEND, THEME, and USE-RENDERER
configure the initial panel state."
  (interactive
   (list (let ((choice (completing-read
                        "CodeTracer graphics target (blank for default): "
                        '("tall" "visualizer" "eventlog") nil nil)))
           (unless (string-empty-p choice) choice))))
  (let* ((buf (get-buffer-create "*CodeTracer Graphics*"))
         (view 'tall)
         (file-path nil)
         (resolved-backend
          (or backend
              (codetracer-graphics-resolve-backend)
              (codetracer-graphics-detect-backend))))
    (cond
     ((memq target '(tall visualizer eventlog))
      (setq view target))
     ((and (stringp target) (member target '("tall" "visualizer" "eventlog")))
      (setq view (intern target)))
     ((and (stringp target) (not (string-empty-p target)))
      (setq file-path (expand-file-name target))))
    (with-current-buffer buf
      (codetracer-graphics-mode)
      (setq codetracer-graphics--panel-state
            (list :view view
                  :file-path file-path
                  :backend resolved-backend
                  :theme theme
                  :scroll-px 0
                  :total-h 0
                  :view-h 0
                  :cell-px-w 8
                  :cell-px-h 16
                  :use-renderer use-renderer)))
    (let ((win (display-buffer buf '((display-buffer-in-side-window)
                                     (side . right)
                                     (slot . 0)
                                     (window-width . 0.45)))))
      (when (window-live-p win)
        (select-window win))
      (with-current-buffer buf
        (codetracer-graphics-panel-render t))
      buf)))

(provide 'codetracer-graphics)
;;; codetracer-graphics.el ends here
