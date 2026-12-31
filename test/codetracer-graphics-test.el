;;; codetracer-graphics-test.el --- ERT tests for codetracer-graphics  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:

;; Headless unit tests for `codetracer-graphics': backend detection, PNG
;; helpers, GUI + Sixel/Kitty/iTerm2/Octant encoders, tall viewport clipping,
;; nested inline panel graphics (including scroll culling and cleanup), and
;; `codetracer-graphics-panel'.

;;; Code:

(require 'ert)
(require 'codetracer)
(require 'codetracer-graphics)

(defun codetracer-graphics-test--sample-grid (&optional w h)
  "Create a small synthetic RGB pixel grid of size W by H."
  (codetracer-graphics-synthetic-grid 'tall (or w 16) (or h 12) 'dark))

(ert-deftest codetracer-graphics-test-backend-detection ()
  "Backend auto-detection selects GUI, Kitty, Sixel (tmux 3.8), iTerm2, or Octant."
  :tags '(unit)
  (should (eq (codetracer-graphics-detect-backend nil t) 'gui))
  (should (eq (codetracer-graphics-detect-backend '(("KITTY_WINDOW_ID" . "1") ("TMUX" . "/tmp/t")) nil) 'kitty))
  (should (eq (codetracer-graphics-detect-backend '(("TERM_PROGRAM" . "ghostty")) nil) 'kitty))
  (should (eq (codetracer-graphics-detect-backend '(("TERM_PROGRAM" . "WezTerm")) nil) 'kitty))
  (should (eq (codetracer-graphics-detect-backend '(("TMUX" . "/tmp/tmux-1000/default,1,0") ("TERM_PROGRAM" . "iTerm.app")) nil) 'sixel))
  (should (eq (codetracer-graphics-detect-backend '(("TERM" . "mlterm")) nil) 'sixel))
  (should (eq (codetracer-graphics-detect-backend '(("TERM_PROGRAM" . "iTerm.app")) nil) 'iterm2))
  (should (eq (codetracer-graphics-detect-backend '(("TERM" . "xterm-256color")) nil) 'octant))
  ;; Explicit terminal backend declares "image" media even in batch/terminal Emacs.
  (let ((codetracer-media nil)
        (codetracer-graphics-backend 'sixel))
    (should (codetracer-graphics-available-p))
    (should (equal (codetracer--media) '("text" "image"))))
  (let ((codetracer-media nil)
        (codetracer-graphics-backend 'none))
    (should-not (codetracer-graphics-available-p))
    (should (equal (codetracer--media)
                   (if (display-images-p) '("text" "image") '("text"))))))

(ert-deftest codetracer-graphics-test-png-roundtrip ()
  "Pure Elisp PNG encoder and IHDR parser round-trip dimensions."
  :tags '(unit)
  (let* ((grid (codetracer-graphics-test--sample-grid 24 36))
         (png (codetracer-graphics-encode-png grid))
         (dims (codetracer-graphics-parse-png-dimensions png)))
    (should (string-prefix-p "\x89PNG\r\n\x1a\n" png))
    (should (equal dims '(24 . 36)))
    (should-not (codetracer-graphics-parse-png-dimensions "invalid"))))

(ert-deftest codetracer-graphics-test-protocol-encoders ()
  "GUI, Sixel, Kitty, iTerm2, and Octant encoders emit valid outputs."
  :tags '(unit)
  (let* ((grid (codetracer-graphics-test--sample-grid 24 18))
         (png (codetracer-graphics-encode-png grid)))
    ;; 1. Raw unwrapped Sixel (NO DCS tmux passthrough wrapper for tmux 3.8).
    (let ((sixel (codetracer-graphics-encode-sixel grid)))
      (should (string-prefix-p "\eP9;0q" sixel))
      (should (string-suffix-p "\e\\" sixel))
      (should-not (string-match-p "\ePtmux;" sixel))
      (should (string-match-p "\"1;1;24;18" sixel))
      (should (string-match-p "#0;2;" sixel)))
    ;; 2. Kitty chunked APC + d=i delete.
    (let ((kitty (codetracer-graphics-encode-kitty
                  png :id 77 :placement-id 1 :cols 20 :rows 8 :chunk-size 64)))
      (should (string-match-p "\e_Ga=T,f=100,i=77,p=1,C=1,q=2,c=20,r=8,m=1;" kitty))
      (should (string-match-p "\e_Gm=0;" kitty))
      (should (equal (codetracer-graphics-encode-kitty-delete 77)
                     "\e_Ga=d,d=i,i=77,q=2\e\\")))
    ;; 3. iTerm2 OSC 1337.
    (let ((iterm (codetracer-graphics-encode-iterm2 png :cols 20 :rows 8)))
      (should (string-prefix-p "\e]1337;File=" iterm))
      (should (string-match-p "inline=1;width=20;height=8;preserveAspectRatio=0:" iterm))
      (should (string-suffix-p "\a" iterm)))
    ;; 4. Octant / Half-Block TrueColor propertized lines.
    (let ((lines (codetracer-graphics-encode-octant-lines grid 16 6)))
      (should (= (length lines) 6))
      (let* ((line (car lines))
             (face (get-text-property 0 'face line)))
        (should (string-match-p "▀" line))
        (should (string-prefix-p "#" (plist-get face :foreground)))
        (should (string-prefix-p "#" (plist-get face :background)))))
    ;; 5. GUI create-image descriptor (when PNG library is built in).
    (let ((res (codetracer-graphics-emit 'gui (list :grid grid :width 24 :height 18)
                                         :cols 10 :rows 4)))
      (should (eq (plist-get res :backend) 'gui))
      (should (string-prefix-p "\x89PNG" (plist-get res :png-bytes)))
      (when (image-type-available-p 'png)
        (should (eq (car (plist-get res :image)) 'image))
        (should (eq (plist-get (cdr (plist-get res :image)) :type) 'png))))))

(ert-deftest codetracer-graphics-test-viewport-clipping ()
  "Tall viewport clipping clamps offsets cleanly from 0% to 50% to 100%."
  :tags '(unit)
  (let ((c0 (codetracer-graphics-clip-viewport 1200 400 -50 10))
        (c50 (codetracer-graphics-clip-viewport 1200 400 400 10))
        (c100 (codetracer-graphics-clip-viewport 1200 400 9999 10)))
    (should (= (plist-get c0 :scroll-px) 0))
    (should (= (plist-get c0 :pct) 0))
    (should (= (plist-get c0 :max-scroll-px) 800))
    (should (= (plist-get c50 :scroll-px) 400))
    (should (= (plist-get c50 :pct) 50))
    (should (= (plist-get c100 :scroll-px) 800))
    (should (= (plist-get c100 :pct) 100))
    (should (= (+ (plist-get c100 :thumb-top) (plist-get c100 :thumb-len)) 10)))
  (let* ((tall (codetracer-graphics-test--sample-grid 20 120))
         (pair (codetracer-graphics-crop-and-scale-grid tall 60 40 20 40))
         (sliced (car pair))
         (clip (cdr pair)))
    (should (= (plist-get sliced :width) 20))
    (should (= (plist-get sliced :height) 40))
    (should (= (plist-get clip :scroll-px) 60))))

(ert-deftest codetracer-graphics-test-nested-inline-graphics ()
  "Nested graphics anchor in regular panes, cull on scroll, and clean up."
  :tags '(unit)
  (let* ((emitted nil)
         (codetracer-graphics-writer (lambda (bytes) (push bytes emitted)))
         (codetracer-graphics-backend 'kitty)
         (codetracer--sessions (make-hash-table))
         (session (codetracer--make-session :id 42 :trace "/t" :title "t"))
         (png-b64 (base64-encode-string
                   (codetracer-graphics-encode-png
                    (codetracer-graphics-test--sample-grid 16 12))
                   t)))
    (puthash 42 session codetracer--sessions)
    (let ((rows (vconcat
                 (cl-loop for i from 0 below 40
                          collect (list :index i
                                        :text (format "Event #%02d payload" (1+ i))
                                        :spans [])))))
      (unwind-protect
          (progn
            (codetracer--on-pane-content
             (list :session 42 :pane "eventLog" :width 40 :height 40 :full t
                   :rows rows
                   :graphics (vector
                              (list :id "card-top" :line 3 :height_rows 4 :width_cols 30
                                    :png_base64 png-b64 :alt_text "[Top]")
                              (list :id "card-bot" :line 25 :height_rows 4 :width_cols 30
                                    :png_base64 png-b64 :alt_text "[Bot]"))))
            (let ((buf (gethash "eventLog" (codetracer-session-panes session))))
              (should (buffer-live-p buf))
              ;; Display buffer in a short split window so line 3 and line 25 cannot both fit.
              (let ((win (split-window (selected-window) 12)))
                (unwind-protect
                    (progn
                      (set-window-buffer win buf)
                      (set-window-start win (with-current-buffer buf (point-min)))
                      (setq emitted nil)
                      (codetracer-graphics-refresh-buffer buf win)
                      (with-current-buffer buf
                        (let ((ovs (seq-filter
                                    (lambda (o) (overlay-get o 'codetracer-nested-graphic))
                                    (overlays-in (point-min) (point-max))))
                              (top (gethash "card-top" codetracer-graphics--nested))
                              (bot (gethash "card-bot" codetracer-graphics--nested)))
                          (should (= (length ovs) 2))
                          (should (plist-get top :visible))
                          (should (plist-get top :kitty-id))
                          (should-not (plist-get bot :visible))
                          ;; Scroll past line 3 to line 20 so line 3 culls and line 25 shows!
                          (let ((top-kid (plist-get top :kitty-id)))
                            (setq emitted nil)
                            (goto-char (point-min))
                            (forward-line 19)
                            (set-window-start win (point))
                            (codetracer-graphics-refresh-buffer buf win)
                            (should-not (plist-get top :visible))
                            (should (plist-get bot :visible))
                            (let ((joined (apply #'concat (nreverse emitted))))
                              (should (string-match-p
                                       (regexp-quote (codetracer-graphics-encode-kitty-delete top-kid))
                                       joined))
                              (should (string-match-p "\e_Ga=T,f=100" joined)))
                            ;; Killing the buffer cleans up remaining Kitty placement.
                            (let ((bot-kid (plist-get bot :kitty-id)))
                              (setq emitted nil)
                              (codetracer-graphics-clear-nested buf)
                              (should-not codetracer-graphics--nested)
                              (should (= (length
                                          (seq-filter
                                           (lambda (o) (overlay-get o 'codetracer-nested-graphic))
                                           (overlays-in (point-min) (point-max))))
                                         0))
                              (should (string-match-p
                                       (regexp-quote (codetracer-graphics-encode-kitty-delete bot-kid))
                                       (apply #'concat (nreverse emitted)))))))))
                  (when (window-live-p win)
                    (delete-window win))))))
        (maphash (lambda (_ b) (when (buffer-live-p b) (kill-buffer b)))
                 (codetracer-session-panes session))))))

(ert-deftest codetracer-graphics-test-custom-panel ()
  "Custom graphics panel scrolls, cycles backends/themes/views, and cleans up."
  :tags '(unit)
  (let* ((emitted nil)
         (codetracer-graphics-writer (lambda (bytes) (push bytes emitted)))
         (buf (codetracer-graphics-panel 'tall :backend 'sixel :theme 'dark :use-renderer nil)))
    (unwind-protect
        (with-current-buffer buf
          (should (derived-mode-p 'codetracer-graphics-mode))
          (should (eq (plist-get codetracer-graphics--panel-state :backend) 'sixel))
          (should (eq (plist-get codetracer-graphics--panel-state :theme) 'dark))
          (should (eq (plist-get codetracer-graphics--panel-state :view) 'tall))
          (let ((first-out (apply #'concat (nreverse emitted))))
            (should (string-match-p "\eP9;0q" first-out))
            (should-not (string-match-p "\ePtmux;" first-out)))
          (should (string-match-p "0%%" (cadr mode-line-format)))
          ;; Scroll down, bottom, top.
          (codetracer-graphics-scroll-down 128)
          (should (> (plist-get codetracer-graphics--panel-state :scroll-px) 0))
          (codetracer-graphics-scroll-bottom)
          (should (= (plist-get (plist-get codetracer-graphics--panel-state :clip) :pct) 100))
          (codetracer-graphics-scroll-top)
          (should (= (plist-get codetracer-graphics--panel-state :scroll-px) 0))
          ;; Cycle backend: sixel -> kitty -> iterm2 -> octant.
          (setq emitted nil)
          (should (eq (codetracer-graphics-cycle-backend) 'kitty))
          (let ((kid (plist-get codetracer-graphics--panel-state :kitty-id)))
            (should kid)
            (should (string-match-p "\e_Ga=T,f=100" (apply #'concat (nreverse emitted))))
            (setq emitted nil)
            (should (eq (codetracer-graphics-cycle-backend) 'iterm2))
            (let ((out (apply #'concat (nreverse emitted))))
              (should (string-match-p (regexp-quote (codetracer-graphics-encode-kitty-delete kid)) out))
              (should (string-match-p "\e]1337;File=" out))))
          (should (eq (codetracer-graphics-cycle-backend) 'octant))
          (should (string-match-p "▀" (buffer-string)))
          ;; Toggle theme and cycle views.
          (should (eq (codetracer-graphics-toggle-theme) 'light))
          (should (eq (codetracer-graphics-cycle-view) 'visualizer))
          (should (eq (codetracer-graphics-cycle-view) 'eventlog))
          ;; Verify keybindings in mode map.
          (should (eq (keymap-lookup codetracer-graphics-mode-map "j") #'codetracer-graphics-scroll-down))
          (should (eq (keymap-lookup codetracer-graphics-mode-map "k") #'codetracer-graphics-scroll-up))
          (should (eq (keymap-lookup codetracer-graphics-mode-map "g") #'codetracer-graphics-cycle-backend))
          (should (eq (keymap-lookup codetracer-graphics-mode-map "t") #'codetracer-graphics-toggle-theme))
          (should (eq (keymap-lookup codetracer-graphics-mode-map "v") #'codetracer-graphics-cycle-view))
          (should (eq (keymap-lookup codetracer-graphics-mode-map "q") #'codetracer-graphics-quit))
          ;; Switch to kitty and verify quit deletes active placement.
          (codetracer-graphics-cycle-backend)
          (when (eq (plist-get codetracer-graphics--panel-state :backend) 'gui)
            (codetracer-graphics-cycle-backend))
          (codetracer-graphics-cycle-backend)
          (let ((final-kid (plist-get codetracer-graphics--panel-state :kitty-id)))
            (should final-kid)
            (setq emitted nil)
            (codetracer-graphics-quit)
            (should-not (buffer-live-p buf))
            (should (string-match-p
                     (regexp-quote (codetracer-graphics-encode-kitty-delete final-kid))
                     (apply #'concat (nreverse emitted))))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest codetracer-graphics-test-retina-hidpi-scaling ()
  "Retina HiDPI cell-size detection halves Sixel while preserving Kitty/iTerm2."
  :tags '(unit)
  (should (equal (codetracer-graphics-parse-tmux-cell-size "14 34\n") '(14 . 34)))
  (let ((sixel (codetracer-graphics-detect-cell-size 'sixel :tmux-output "14 34\n"))
        (kitty (codetracer-graphics-detect-cell-size 'kitty :tmux-output "14 34\n"))
        (iterm (codetracer-graphics-detect-cell-size 'iterm2 :tmux-output "14 34\n"))
        (std (codetracer-graphics-scale-cell-size 9 18 'sixel))
        (guarded (codetracer-graphics-scale-cell-size 14 99 'sixel)))
    (should (= (plist-get sixel :hidpi) 2))
    (should (= (plist-get sixel :cell-w) 7))
    (should (= (plist-get sixel :cell-h) 17))
    (should (eq (plist-get sixel :source) 'tmux))
    (should (= (plist-get kitty :cell-w) 14))
    (should (= (plist-get kitty :cell-h) 34))
    (should (= (plist-get iterm :cell-w) 14))
    (should (= (plist-get iterm :cell-h) 34))
    (should (= (plist-get std :hidpi) 1))
    (should (= (plist-get std :cell-w) 9))
    (should (= (plist-get std :cell-h) 18))
    (should (= (plist-get guarded :hidpi) 2))
    (should (and (>= (plist-get guarded :cell-h) 12)
                 (<= (plist-get guarded :cell-h) 20)))))

(ert-deftest codetracer-graphics-test-paint-timer-dedup ()
  "Scheduling a new deferred paint cancels any pending `:paint-timer'."
  :tags '(unit)
  (let* ((emitted nil)
         (codetracer-graphics-writer (lambda (bytes) (push bytes emitted)))
         (st (list :paint-timer nil))
         (t1 (codetracer-graphics--schedule-panel-paint st "FRAME-1" 0.05))
         (t2 (codetracer-graphics--schedule-panel-paint st "FRAME-2" 0.02))
         ;; Emacs runs timers in the order they are due, so once this one has
         ;; run, both paints would have. A fixed wait does not give that: Emacs
         ;; looks at the time limit first, and on a busy machine returns from
         ;; the wait without running timers that are due.
         (both-due nil)
         (marker (run-with-timer 0.1 nil (lambda () (setq both-due t)))))
    (unwind-protect
        (progn
          (should (timerp t1))
          (should (timerp t2))
          (should (eq (plist-get st :paint-timer) t2))
          (should-not (memq t1 timer-list))
          (should (memq t2 timer-list))
          (let ((deadline (+ (float-time) 10)))
            (while (and (not both-due) (< (float-time) deadline))
              (sleep-for 0.02)))
          (should both-due)
          (should (equal emitted '("FRAME-2")))
          (should-not (plist-get st :paint-timer)))
      (cancel-timer marker)
      (codetracer-graphics--panel-clear-timers st))))

(ert-deftest codetracer-graphics-test-sync-output-framing ()
  "DEC Synchronized Output wraps terminal escapes by default and is configurable."
  :tags '(unit)
  (should (eq codetracer-graphics-sync-output t))
  (let ((framed (codetracer-graphics-place-escape 3 5 "PAYLOAD")))
    (should (string-prefix-p "\e[?2026h" framed))
    (should (string-suffix-p "\e[?2026l" framed))
    (should (string-match-p (regexp-quote "\e[s\e[3;5HPAYLOAD\e[u") framed))
    (should (equal (codetracer-graphics-wrap-sync-output framed) framed)))
  (let ((plain (codetracer-graphics-place-escape 3 5 "PAYLOAD" nil)))
    (should-not (string-match-p "\e\\[\\?2026h" plain))
    (should (equal plain "\e[s\e[3;5HPAYLOAD\e[u")))
  (let ((codetracer-graphics-sync-output nil))
    (should-not (string-match-p "\e\\[\\?2026h"
                                (codetracer-graphics-place-escape 2 4 "DATA")))))

(ert-deftest codetracer-graphics-test-inline-partial-clipping ()
  "Inline overlay clipping crops partially scrolled-off top and bottom blocks."
  :tags '(unit)
  (let ((buf (generate-new-buffer " *ct-inline-clip-test*")))
    (unwind-protect
        (with-current-buffer buf
          (dotimes (i 20)
            (insert (format "line %02d\n" (1+ i))))
          (let* ((win (split-window (selected-window) 10))
                 (anchor-pos (codetracer-graphics--line-end-pos 5))
                 (next-pos (save-excursion
                             (goto-char anchor-pos)
                             (forward-line 1)
                             (point))))
            (unwind-protect
                (progn
                  (set-window-buffer win buf)
                  (let* ((edges (window-edges win))
                         (win-top (nth 1 edges))
                         (body-h (window-body-height win))
                         ;; Synthetic posn list matching Emacs `posn-at-point' layout.
                         (make-posn (lambda (row)
                                      (list win 1 (cons 0 row) 0 nil 0 (cons 0 row))))
                         ;; Case 1: anchor scrolled ABOVE top; next line at rel row 2 -> 2 of 5 rows visible!
                         (top-clip (codetracer-graphics-compute-inline-clip
                                    win buf anchor-pos 5
                                    :backend 'sixel :cell-px-w 14 :cell-px-h 34
                                    :posn-fn (lambda (pos _w)
                                               (cond
                                                ((= pos anchor-pos) nil)
                                                ((= pos next-pos) (funcall make-posn 2))
                                                (t nil)))))
                         ;; Case 2: anchor near bottom (rel row body-h - 3); next line off-bottom -> 2 of 5 rows fit!
                         (bot-clip (codetracer-graphics-compute-inline-clip
                                    win buf anchor-pos 5
                                    :backend 'sixel :cell-px-w 14 :cell-px-h 34
                                    :posn-fn (lambda (pos _w)
                                               (cond
                                                ((= pos anchor-pos) (funcall make-posn (- body-h 3)))
                                                ((= pos next-pos) nil)
                                                (t nil))))))
                    (should top-clip)
                    (should (= (plist-get top-clip :crop-top-rows) 3))
                    (should (= (plist-get top-clip :vis-rows) 2))
                    (should (= (plist-get top-clip :crop-bottom-rows) 0))
                    (should (= (plist-get top-clip :cell-w) 7))
                    (should (= (plist-get top-clip :cell-h) 17))
                    (should (= (plist-get top-clip :crop-top-px) (* 3 17)))
                    (should (= (plist-get top-clip :crop-h-px) (* 2 17)))
                    (should (= (plist-get top-clip :screen-row) (1+ win-top)))

                    (should bot-clip)
                    (should (= (plist-get bot-clip :crop-top-rows) 0))
                    (should (= (plist-get bot-clip :vis-rows) 2))
                    (should (= (plist-get bot-clip :crop-bottom-rows) 3))
                    (should (= (plist-get bot-clip :crop-h-px) (* 2 17)))))
              (when (window-live-p win)
                (delete-window win)))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest codetracer-graphics-test-debounced-resize-and-native-host ()
  "Debounced resize coalesces bursts and native frame host pipes async frames."
  :tags '(unit)
  ;; 1. Verify debounced resize timer replaces earlier pending timer cleanly.
  (let* ((emitted nil)
         (codetracer-graphics-writer (lambda (bytes) (push bytes emitted)))
         (buf (codetracer-graphics-panel 'tall :backend 'sixel :use-renderer nil)))
    (unwind-protect
        (with-current-buffer buf
          (let ((r1 (codetracer-graphics--schedule-panel-resize buf 0.07))
                (r2 (codetracer-graphics--schedule-panel-resize buf 0.07)))
            (should-not (memq r1 timer-list))
            (should (memq r2 timer-list))
            (should (eq (plist-get codetracer-graphics--panel-state :resize-timer) r2))))
      (when (buffer-live-p buf)
        (kill-buffer buf))))
  ;; 2. Verify persistent native frame host over async make-process pipe.
  (let* ((emitted nil)
         (received nil)
         (codetracer-graphics-writer (lambda (bytes) (push bytes emitted)))
         (mock (make-temp-file "ct-el-host-" nil ".py")))
    (unwind-protect
        (progn
          (with-temp-file mock
            (insert "import base64, sys\n"
                    "for line in sys.stdin:\n"
                    "    s = line.strip()\n"
                    "    if s == 'QUIT':\n"
                    "        break\n"
                    "    parts = s.split()\n"
                    "    if len(parts) >= 13 and parts[0] == 'RENDER':\n"
                    "        bid, kind, row, col, sync = parts[1], parts[2], parts[10], parts[11], parts[12]\n"
                    "        pre = '\\x1b[?2026h' if sync == '1' else ''\n"
                    "        post = '\\x1b[?2026l' if sync == '1' else ''\n"
                    "        payload = f'{pre}\\x1b[s\\x1b[{row};{col}H\\x1bP9;0qELHOST:{kind}\\x1b\\\\\\x1b[u{post}'\n"
                    "        b64 = base64.b64encode(payload.encode()).decode()\n"
                    "        sys.stdout.write(f'OK {bid} 310 {len(payload)} {b64}\\n')\n"
                    "        sys.stdout.flush()\n"))
          (should (codetracer-graphics-render-via-host
                   :command (list "python3" mock)
                   :id "e1" :kind "tearwave" :tick 3
                   :px-w 280 :px-h 85 :crop-top-px 0 :crop-h-px 85
                   :backend 'sixel :screen-row 5 :screen-col 8 :sync-output t
                   :on-frame (lambda (info) (setq received info))))
          (let ((deadline (+ (float-time) 2.0)))
            (while (and (null received) (< (float-time) deadline))
              (accept-process-output codetracer-graphics--host-proc 0.05)))
          (should received)
          (should (equal (plist-get received :id) "e1"))
          (should (= (plist-get received :enc-us) 310))
          (let ((out (apply #'concat (nreverse emitted))))
            (should (string-match-p "\e\\[\\?2026h" out))
            (should (string-match-p "ELHOST:tearwave" out)))
          (should (plist-get (codetracer-graphics-host-status) :running))
          (codetracer-graphics-host-stop)
          (should-not (plist-get (codetracer-graphics-host-status) :running)))
      (codetracer-graphics-host-stop)
      (when (file-exists-p mock)
        (ignore-errors (delete-file mock))))))

(ert-deftest codetracer-graphics-test-renderer-lookup ()
  "The renderer comes from the option, the environment or the variable `exec-path'."
  :tags '(unit)
  (let ((codetracer-graphics-renderer nil)
        (process-environment (cons "CODETRACER_GRAPHICS_RENDERER" process-environment))
        (asked nil))
    (cl-letf (((symbol-function 'file-executable-p) (lambda (_file) t))
              ((symbol-function 'executable-find)
               (lambda (name &optional _remote) (push name asked) nil)))
      (should-not (codetracer-graphics-find-renderer)))
    (should (equal (nreverse asked) '("ct-md-tui" "ct-rich-render")))))

(ert-deftest codetracer-graphics-test-tall-view-demo-page ()
  "The tall view asks the renderer for its own demo page."
  :tags '(unit)
  (let ((ran nil))
    ;; Every file "exists", so a page found at a fixed path would be used.
    (cl-letf (((symbol-function 'codetracer-graphics-find-renderer)
               (lambda () "renderer"))
              ((symbol-function 'file-readable-p) (lambda (_file) t))
              ((symbol-function 'call-process)
               (lambda (&rest args) (push (nth 4 args) ran) 1)))
      (codetracer-graphics-render-source '(:view tall) :px-width 401)
      (codetracer-graphics-render-source
       (codetracer-graphics--panel-source '(:view tall :use-renderer t))
       :px-width 402))
    (should (equal ran '("--html-demo" "--html-demo")))))

(provide 'codetracer-graphics-test)
;;; codetracer-graphics-test.el ends here
