;; Reusable function definitions
;;
;; Interactive functions meant to be used as commands bound to a shortcut.


;; # Init

(defun my/init ()
  (interactive)
  ;; Skip per-file VC/git work and `find-file-hook' while bulk-opening: most of
  ;; the time here is `vc-refresh-state' running git on every file.  The editing
  ;; minor modes (paredit, rainbow-blocks, aggressive-indent, diff-hl) still run
  ;; via the major-mode hooks, so the buffers are fully usable.
  (let ((find-file-hook nil)
        (vc-handled-backends nil))
    ;; The .el config files one level deep in each dir -- this opens the files
    ;; inside my/lisp/ rather than a dired buffer for the dir.
    (dolist (glob '("my/*.el" "my/lisp/*.el"))
      (dolist (f (file-expand-wildcards (expand-file-name glob user-emacs-directory) t))
        (find-file-noselect f)))
    (dolist (filepath my/init-files)
      (if (file-exists-p filepath)
          (find-file-noselect filepath)
        (error "Init file does not exist: %s" filepath))))
  (switch-to-buffer "*Messages*"))


;; # Help

(defun my/help-dwim ()
  "Describes the symbol at point — function or variable (without confirmation)."
  (interactive)
  (let ((word (current-word nil nil)))
    (unless word (user-error "No symbol at point"))
    (describe-symbol (intern word))))

(defun my/goto-to-binding-definition ()
  "Jumps to a definition bound to a key sequence, in the other window."
  (interactive)
  (let ((key (read-key-sequence "Find command bound to key sequence:")))
    (if (and (stringp key) (string= key ""))
        (message "Quit")
      (find-function-on-key-other-window key)
      ;; find-function-on-key-other-window selects the other window at the
      ;; definition, so flash the defun there.
      (my/flash-region (save-excursion (beginning-of-defun) (point))
                       (save-excursion (end-of-defun) (point))))))


;; # Commands

(defun my/quit ()
  "Quits the minibuffer if it's open, otherwise do a normal keyboard-quit."
  (interactive)
  (if (active-minibuffer-window)
      (abort-recursive-edit)
    (keyboard-quit)))

(defun my/kill-terminal (&optional arg)
  "Like `save-buffers-kill-terminal', but with prefix ARG exit without the
\"really exit\" and active-process confirmations, prompting only to save
modified file-visiting buffers."
  (interactive "P")
  (if arg
      (let ((confirm-kill-emacs nil)
            (confirm-kill-processes nil))
        (save-buffers-kill-terminal))
    (save-buffers-kill-terminal)))

(defun my/restart-emacs ()
  "Restart Emacs as a fresh process, preserving its WM_CLASS.
`save-buffers-kill-emacs's RESTART flag re-execs the running binary; under
the snap that binary is `emacs-30.2', so the new frame's WM_CLASS becomes
\"Emacs-30.2\" -- which breaks class-based window matching and shows
\"emacs-30.2\" in the StumpWM modeline.  Instead, launch a fresh detached
`emacs' through its normal wrapper (class stays \"Emacs\") and then quit
this one, prompting only to save modified buffers."
  (interactive)
  (let ((emacs (or (executable-find "emacs") "emacs")))
    ;; `setsid' puts the child in its own session so it outlives this process.
    (call-process "setsid" nil 0 nil emacs))
  (let ((confirm-kill-emacs nil))
    (save-buffers-kill-emacs)))


;; # Projects

(defun my/project-list-buffers ()
  (interactive)
  (project-list-buffers)
  (other-window -1))


;; # Buffers, windows, ibuffer

(defun my/switch-to-other-buffer ()
  (interactive)
  (switch-to-buffer nil))

(defun my/other-window ()
  (interactive)
  (other-window -1))

(defun my/diff-buffer-with-file ()
  "Like `diff-buffer-with-file', but diffs the current buffer, selects the diff,
and jumps to the first hunk."
  (interactive)
  (diff-buffer-with-file (current-buffer))
  (when-let ((win (get-buffer-window "*Diff*")))
    (select-window win)
    (goto-char (point-min))
    (ignore-errors (diff-hunk-next))))

(defun my/split-window-right ()
  (interactive)
  (split-window-right)
  (windmove-right)
  (switch-to-buffer (other-buffer)))

(defun my/ibuffer-delete-no-conf ()
  "Delete marked buffers if any are marked, otherwise delete buffer at point; no confirmation."
  (interactive)
  (let ((marked-buffers (ibuffer-get-marked-buffers)))
    (cond (marked-buffers (dolist (buffer marked-buffers)
                            (kill-buffer buffer))
                          (ibuffer-unmark-all nil))
          (t (when-let ((buffer (ibuffer-current-buffer)))
               (kill-buffer buffer)
               (next-line)))))
  (ibuffer-update nil t))



;; # Text navigation, selection

(defun my/match-delimiter ()
  "Moves point between delimiters."
  (interactive)
  ;; \s( and \s) represent the opening and closing delimiter character groups.
  (cond ((looking-at "\\s\(") (forward-list 1) (backward-char 1))
        ((looking-at "\\s\)") (forward-char 1) (backward-list 1))
        ;; Match opening and closing quotes.
        ((and (looking-at "\"") (looking-back " ")) (forward-sexp) (backward-char 1))
        (t (backward-up-list 1 t t))))

(defvar my/scroll-lines 1
  "Default number of lines `my/scroll-lines-down' and `my/scroll-lines-up' scroll.")

;; `scroll-preserve-screen-position' is t globally, which only keeps point's
;; screen row when a scroll would push it off-screen; a few-line scroll needs
;; `always'. The `scroll-command' property keeps the column steady across
;; repeated presses.
(defun my/scroll-lines-down (&optional n)
  "Scroll the view down N lines, keeping point at the same screen position.
N defaults to `my/scroll-lines'."
  (interactive "^P")
  (let ((scroll-preserve-screen-position 'always))
    (scroll-up-command (if n (prefix-numeric-value n) my/scroll-lines))))

(defun my/scroll-lines-up (&optional n)
  "Scroll the view up N lines, keeping point at the same screen position.
N defaults to `my/scroll-lines'. Once the view is at the top of the
buffer, move point up N lines instead."
  (interactive "^P")
  (let ((n (if n (prefix-numeric-value n) my/scroll-lines))
        (scroll-preserve-screen-position 'always))
    (condition-case nil
        (scroll-down-command n)
      (beginning-of-buffer (line-move (- n))))))

(put 'my/scroll-lines-down 'scroll-command t)
(put 'my/scroll-lines-up 'scroll-command t)

;; <up>/<down> are bound to the scroll commands above, and an unbound
;; S-<up>/S-<down> shift-translates to them, so it would scroll too. These
;; keep the global Shift+arrow on its usual line motion that extends the
;; selection.
(defun my/select-line-up ()
  "Move up a line, extending the shift-selection."
  (interactive)
  (let ((this-command-keys-shift-translated t))
    (setq this-command 'previous-line)  ;; Keep the goal column across presses.
    (call-interactively #'previous-line)))

(defun my/select-line-down ()
  "Move down a line, extending the shift-selection."
  (interactive)
  (let ((this-command-keys-shift-translated t))
    (setq this-command 'next-line)
    (call-interactively #'next-line)))

;; Bound to plain <left>/<right>. The minibuffer maps (and ivy's, which
;; doesn't inherit them) leave the arrows to the global map, so the
;; commands fall back to char motion there.
(defvar my/window-stops '(0 0.25 0.5 0.75 1.0)
  "Fractions of the window height that `my/window-stop-next' and
`my/window-stop-previous' move point between.")

(defvar my/window-stop-edge-scroll 0.25
  "Fraction of the window height to scroll when moving past the last or
first window stop.")

(defvar my/window-stop-edge-page nil
  "Non-nil means moving past the last or first window stop scrolls a page:
point stays put and its line becomes the window's top or bottom line.
Nil means scroll by `my/window-stop-edge-scroll' and land on the edge
stop again.")

(defface my/window-stop-seam
  '((t :underline (:color "#2f5fb0") :extend t))
  "Face underlining the boundary between old and newly scrolled-in lines
after scrolling past an edge window stop.")

(defface my/window-stop-old
  '((((background dark)) :foreground "gray35")
    (t :foreground "gray65"))
  "Face fading the lines that were already in view before scrolling past
an edge window stop, so the newly scrolled-in lines stand out.")

(defvar my/window-stop-marks nil
  "Overlays marking the last edge window-stop scroll (seam and fade).")

(defvar my/window-stop-marks-command nil
  "The window-stop command that made `my/window-stop-marks'.")

(defvar my/window-stop-marks-clear-on-line-scroll nil
  "Non-nil means <up>/<down> (`my/scroll-lines-up'/`-down') clear the
window-stop marks like any other command. Nil keeps them.")

(defun my/window-stop-marks-clear ()
  "Remove the marks before any command other than the window-stop one
that made them, so moving in the opposite direction clears them too.
Line scrolls keep them unless `my/window-stop-marks-clear-on-line-scroll'."
  (unless (or (eq this-command my/window-stop-marks-command)
              (and (not my/window-stop-marks-clear-on-line-scroll)
                   (memq this-command '(my/scroll-lines-up my/scroll-lines-down))))
    (mapc #'delete-overlay my/window-stop-marks)
    (setq my/window-stop-marks nil)
    (remove-hook 'pre-command-hook #'my/window-stop-marks-clear)))

(defvar my/window-stop-fade nil
  "Non-nil means `my/window-stop-mark' also fades the lines that were in
view before the scroll, with the `my/window-stop-old' face.")

(defun my/window-stop-mark (seam old-beg old-end)
  "Mark an edge window-stop scroll in the selected window: underline the
line at SEAM and, if `my/window-stop-fade', fade the lines from OLD-BEG
to OLD-END, which were in view before the scroll. The marks last until
the next command other than the current one, so moving in the opposite
direction clears them. An underline, not an overline, since terminals
can't draw overlines."
  (mapc #'delete-overlay my/window-stop-marks)
  (let ((seam-ov (save-excursion
                   (goto-char seam)
                   (make-overlay (line-beginning-position) (line-beginning-position 2)))))
    (overlay-put seam-ov 'face 'my/window-stop-seam)
    (setq my/window-stop-marks (list seam-ov)
          my/window-stop-marks-command this-command)
    (when my/window-stop-fade
      (let ((old-ov (make-overlay old-beg old-end)))
        (overlay-put old-ov 'face 'my/window-stop-old)
        (push old-ov my/window-stop-marks)))
    (dolist (ov my/window-stop-marks)
      (overlay-put ov 'window (selected-window))))
  (add-hook 'pre-command-hook #'my/window-stop-marks-clear))

(defun my/window-stop-positions ()
  "Buffer positions of the start of each screen line in `my/window-stops'."
  (let ((last-row (1- (window-body-height))))
    (save-excursion
      (mapcar (lambda (f)
                (move-to-window-line (round (* f last-row)))
                (point))
              my/window-stops))))

(defun my/window-stop-edge-lines ()
  "Lines to scroll past an edge window stop; see `my/window-stop-edge-scroll'."
  (max 1 (round (* my/window-stop-edge-scroll (window-body-height)))))

(defun my/window-stop-next ()
  "Move point to the start of the next window stop below it, without scrolling.
From the last stop, scroll down by `my/window-stop-edge-scroll' of the
window and land on the last stop again, or with `my/window-stop-edge-page'
make point's line the top line. Either way, fade the lines that were
already in view and underline the old bottom line; see
`my/window-stop-mark'. Once the end of the buffer is in view, scrolling
brings in no new lines, so the marks are left as they are. In a
minibuffer, move right a character instead."
  (interactive "^")
  (if (minibufferp)
      (right-char)
    (if-let* ((pos (seq-find (lambda (pos) (> pos (point)))
                             (my/window-stop-positions))))
        (goto-char pos)
      (let ((old (point))
            (start (window-start))
            (eob-shown (pos-visible-in-window-p (point-max))))
        (if my/window-stop-edge-page
            (recenter 0 t)  ;; Redisplay so `window-start' reflects the scroll.
          (ignore-error end-of-buffer
            (scroll-up (my/window-stop-edge-lines)))
          (move-to-window-line -1))
        (unless (or eob-shown (= start (window-start)))
          (my/window-stop-mark old (window-start)
                               (save-excursion (goto-char old) (line-beginning-position 2))))))))

(defun my/window-stop-previous ()
  "Move point to the start of the previous window stop above it, without scrolling.
From the first stop, scroll up by `my/window-stop-edge-scroll' of the
window and land on the first stop again, or with `my/window-stop-edge-page'
make point's line the bottom line. Either way, fade the lines that were
already in view and underline the line above the old top line; see
`my/window-stop-mark'. In a minibuffer, move left a character instead."
  (interactive "^")
  (if (minibufferp)
      (left-char)
    (if-let* ((pos (seq-find (lambda (pos) (< pos (point)))
                             (reverse (my/window-stop-positions)))))
        (goto-char pos)
      (let ((old (point))
            (start (window-start))
            (end (window-end nil t)))
        (if my/window-stop-edge-page
            (recenter -1 t)
          (ignore-error beginning-of-buffer
            (scroll-down (my/window-stop-edge-lines)))
          (move-to-window-line 0))
        (unless (= start (window-start))
          (my/window-stop-mark (save-excursion (goto-char old) (forward-line -1) (point))
                               old end))))))

(defvar my/scroll-page-fraction 0.75
  "Fraction of the window height `my/scroll-page-down'/`-up' scroll.")

(defun my/scroll-page-marked (key down)
  "Scroll `my/scroll-page-fraction' of the window by running KEY's binding
outside `my/override-map' with that many lines as its argument, then mark
the scroll with `my/window-stop-mark': fade the lines that stay in view
and underline the boundary. Point lands on the window's center line, the
same line as the 50% window stop. DOWN non-nil means KEY scrolls toward
the end of the buffer."
  (let ((cmd this-command)
        (start (window-start))
        (end (window-end nil t)))
    (let ((current-prefix-arg
           (max 1 (round (* my/scroll-page-fraction (window-body-height))))))
      (call-interactively (my/delegate-key key)))
    ;; `my/delegate-key' sets `this-command' to KEY's command; restore ours so
    ;; the marks clear on any other command, including the opposite scroll.
    (setq this-command cmd)
    (move-to-window-line (round (* 0.5 (1- (window-body-height)))))
    (unless (= start (window-start))
      (if down
          (my/window-stop-mark (1- end) (min (window-start) end) end)
        (my/window-stop-mark (save-excursion (goto-char start) (forward-line -1) (point))
                             start end)))))

(defun my/scroll-page-down ()
  "Scroll part of a page down like C-v, marking the lines that stay in view."
  (interactive)
  (my/scroll-page-marked "C-v" t))

(defun my/scroll-page-up ()
  "Scroll part of a page up like M-v, marking the lines that stay in view."
  (interactive)
  (my/scroll-page-marked "M-v" nil))

;; Keep point's screen position across repeated presses, like C-v/M-v.
(put 'my/scroll-page-down 'scroll-command t)
(put 'my/scroll-page-up 'scroll-command t)

(defun my/match-outside-delimiter ()
  "Moves point between the left of opening delimiter and the right of the
closing delimiter."
  (interactive)
  (cond
   ;; This needs to be the first condition.
   ((my/is-inside-string) (my/goto-beginning-of-string))
   ;; \s( and \s) represent the opening and closing delimiter character groups.
   ((looking-at "\\s\(") (forward-list 1))
   ((looking-back "\\s\)") (backward-list 1))
   ;; Match opening and closing quotes.
   ((looking-at "\"") (forward-sexp))
   ((looking-back "\"") (backward-sexp))
   (t (backward-up-list 1 t t))))

(defun my/mark-current-word (&optional extended-word)
  "Marks either the short or extended word around point."
  (interactive)
  (let* ((origin (point))
         (short-word (current-word nil t))
         (long-word (current-word nil nil))
         (word (if extended-word long-word short-word)))
    (save-excursion
      (condition-case nil
          (backward-char (length word))
        (error nil))
      (search-forward word (+ origin (length word)) t))
    (push-mark (match-end 0) nil t)
    (goto-char (match-beginning 0))))

(defun my/mark-context ()
  "Marks the current context in this order (cycles):
1. Current word (short word)
2. Current word (extended word)
3. Current string (if available)
4. Current list"
  (interactive)
  (when (not (eq last-command 'my/mark-context))
    (setq-local my/mark-context/origin (point))
    (setq-local my/mark-context/is-inside-string (my/is-inside-string))
    (setq-local my/mark-context/short-word (current-word nil t))
    (setq-local my/mark-context/long-word (current-word nil nil)))
  (cond ((and (my/is-at-opening-paren)
              (not (my/is-list-marked)))
         (mark-sexp))
        ((my/is-string-marked)
         (my/mark-list my/mark-context/origin))
        ((string= (my/region-text) my/mark-context/long-word)
         (cond (my/mark-context/is-inside-string
                (my/mark-string my/mark-context/origin))
               (t
                (my/mark-list my/mark-context/origin))))
        ((string= (my/region-text) my/mark-context/short-word)
         (goto-char my/mark-context/origin)
         (my/mark-current-word t))
        (t
         (goto-char my/mark-context/origin)
         (my/mark-current-word nil)
         (if (my/is-at-opening-paren)
             (deactivate-mark)))))

(defun my/mark-paragraph (arg)
  (interactive "p")
  (mark-paragraph arg t)
  (if (my/is-line-empty)
      (forward-line)))


(defun my/outline-folded-p (&optional pos)
  "Return non-nil if POS (default point) is hidden by outline folding.
`outline-invisible-p' only recognizes outline's own `invisible' value,
so it misses org's folds, which carry org's fold spec instead."
  (if (derived-mode-p 'org-mode)
      (org-fold-folded-p pos 'headline)
    (outline-invisible-p pos)))

(defun my/outline-subtrees-shown-p (&optional beg end)
  "Return non-nil if any heading's body or child line is visible in BEG..END.
BEG and END default to the whole buffer.  Only headings that are
themselves visible count, and neither a childless heading's trailing
newline nor a blank line separating two subtrees does, so a fully-folded
region reports nil even when its headings have no bodies."
  (let ((beg (or beg (point-min)))
        (end (or end (point-max))))
    (save-excursion
      (goto-char beg)
      (catch 'shown
        (while (re-search-forward outline-regexp end t)
          (let ((level (funcall outline-level))
                (bol (line-beginning-position))
                (eol (line-end-position)))
            (when (and (not (my/outline-folded-p bol))
                       (< eol end))
              (save-excursion
                (forward-line 1)
                ;; Org keeps the blank lines between subtrees visible even when
                ;; folded, so they say nothing about fold state.  Skip them and
                ;; judge by the first visible line that has content.
                (while (and (< (point) end)
                            (not (my/outline-folded-p (point)))
                            (looking-at-p "[ \t]*$"))
                  (forward-line 1))
                (when (and (< (point) end)
                           (not (my/outline-folded-p (point)))
                           (or (not (looking-at outline-regexp))
                               (> (funcall outline-level) level)))
                  (throw 'shown t))))))
        nil))))

(defun my/outline-before-first-heading-p ()
  "Return non-nil if point precedes every heading, or there are none at all."
  (save-excursion
    (condition-case nil
        (progn (outline-back-to-heading t) nil)
      (error t))))

(defun my/outline-outside-headings-p ()
  "Return non-nil if point is not in any heading's text.
True before the first heading, in a buffer with no headings, and on a
blank line: a blank line carries no heading context -- it is usually the
gap between two subtrees -- so it counts as being outside them all."
  (or (my/outline-before-first-heading-p)
      (save-excursion
        (beginning-of-line)
        (looking-at-p "[ \t]*$"))))

(defvar-local my/outline-toggle-return nil
  "Where `my/outline-toggle-all' last folded from, as (LANDING . ORIGIN).
LANDING is where the fold left point and ORIGIN where point was before.")

(defun my/outline-toggle-all ()
  "Toggle folding of the subtree at point, or of the buffer.
At or inside a heading's text, fold just that heading's subtree, leaving
point on the heading.  Outside every heading -- before the first one or on
a blank line between subtrees -- fold the whole buffer to top-level
headings instead.  Either way the toggle prefers hiding: it only expands
when the subtree or buffer is already folded.  Expanding with point still
where the fold left it returns point to where it was before the fold."
  (interactive)
  ;; Org and outline-mode fold on their own; the minor mode only matters in
  ;; other modes (and in org it shadows `C-c @' with its prefix map).
  (unless (or (derived-mode-p 'outline-mode) (bound-and-true-p outline-minor-mode))
    (outline-minor-mode t))
  (let* ((start (point))
         (back (and my/outline-toggle-return
                    (= start (car my/outline-toggle-return))
                    (cdr my/outline-toggle-return)))
         (hid
          (if (my/outline-outside-headings-p)
              (if (my/outline-subtrees-shown-p)
                  (progn
                    (outline-hide-sublevels 1)
                    ;; A blank line inside a body gets folded away with the rest
                    ;; of it, so pull the cursor back out of the invisible text.
                    (when (my/outline-folded-p (point))
                      (outline-previous-visible-heading 1))
                    t)
                (outline-show-all)
                nil)
            ;; Act on the heading enclosing point, at its own level -- point may
            ;; be anywhere in the body, and hiding would leave it stranded in
            ;; invisible text, so move to the heading first and stay there.
            (outline-back-to-heading t)
            ;; In org, `outline-end-of-subtree' and `outline-hide-subtree' first
            ;; go back to the heading with org's strict visibility check, which
            ;; a stray fold marker on the heading line (e.g. an overlay isearch
            ;; opened and never closed) sends to the previous heading. Org's own
            ;; subtree functions take the heading at point as given.
            (let* ((org (derived-mode-p 'org-mode))
                   (beg (point))
                   (end (save-excursion
                          (if org (org-end-of-subtree t t) (outline-end-of-subtree))
                          (point))))
              (if (my/outline-subtrees-shown-p beg end)
                  (progn (if org (org-fold-hide-subtree) (outline-hide-subtree)) t)
                (if org (org-fold-show-subtree) (outline-show-subtree))
                nil)))))
    (setq my/outline-toggle-return
          (and hid (/= (point) start) (cons (point-marker) (copy-marker start))))
    (when (and back (not hid))
      (goto-char back))))


;; # Search, replace, occur

(defun my/isearch-dwim (&optional is-reverse)
  "Searches for a string. If region matches (current-word), search for that.

ARGUMENTS
IS-REVERSE [optional] [bool] [default = nil]    If true, search backwards."
  (interactive)
  (let ((search-fn (if is-reverse #'isearch-backward-regexp #'isearch-forward-regexp))
        (short-word (current-word nil t))
        (long-word  (current-word nil nil)))
    (if (and (use-region-p)
             (or (string= (my/region-text) short-word)
                 (string= (my/region-text) long-word)))
        (let ((text (my/region-text)))
          (deactivate-mark)
          ;; Move point to avoid superfluous matching on current word.
          (if is-reverse
              (goto-char (- (region-beginning) 1))
            (goto-char (region-end)))
          (funcall search-fn nil t)
          (isearch-yank-string text))
      (funcall search-fn))))

(defun my/isearch-forward-dwim () (interactive) (my/isearch-dwim))
(defun my/isearch-backward-dwim () (interactive) (my/isearch-dwim t))


(defun my/query-replace-dwim (&optional start-at-beginning)
  "Performs an interactive search & replace. If region matches (current-word),
and point is at beginning of region, use region as the search string.

ARGUMENTS
start-at-beginning [optional] [bool] [default = nil]    If true, start replace at beginning of buffer."
  (interactive)
  (let ((short-word (current-word nil t))
        (long-word  (current-word nil nil)))
    (if (and (use-region-p)
             (= (point) (region-beginning))
             (or (string= (my/region-text) short-word)
                 (string= (my/region-text) long-word)))
        (let* ((text (my/region-text))
               (prompt (format "Query replace regexp (default %s → [REGEX])" text))
               (regex (read-regexp prompt)))
          (deactivate-mark)
          (if start-at-beginning
              (query-replace-regexp text regex nil 1 (buffer-size))
            (query-replace-regexp text regex)))
      (call-interactively #'query-replace-regexp))))

(defun my/query-replace-buffer-dwim ()
  "Performs an interactive search & replace from the beginning of the buffer.
If region matches (current-word), and point is at beginning of region, use
region as the search string."
  (interactive)
  (if (use-region-p)
      (my/query-replace-dwim t)
    (beginning-of-buffer)
    (call-interactively #'query-replace-regexp)))

(defun my/dired-jump ()
  "When in a non-dired buffer, jump to dired. If in dired, jump to the
startup project root (`my/project-root', set when Emacs was invoked in a
git repository), falling back to the Emacs directory. From the project
root, jump to the Emacs directory."
  (interactive)
  (cond ((eq major-mode 'dired-mode)
         (let ((project-root (bound-and-true-p my/project-root)))
           (cond ((and project-root
                       (not (string= default-directory project-root)))
                  (dired project-root))
                 ((not (string= default-directory user-emacs-directory))
                  (dired user-emacs-directory)))))
        (t (call-interactively 'dired-jump))))

(defvar my/dired-reuse-buffers nil
  "Non-nil means dired may reuse an existing buffer for a directory.
By default `my/dired-find-buffer-nocreate' makes every dired visit
create a fresh buffer. Bind this to t to get dired's usual reuse.")

(defun my/dired-find-buffer-nocreate (orig &rest args)
  "Around advice for `dired-find-buffer-nocreate'.
Find no existing buffer, so dired creates a fresh one, unless
`my/dired-reuse-buffers' is non-nil."
  (when my/dired-reuse-buffers
    (apply orig args)))

(defun my/bookmark-reuse-dired-buffer (orig bookmark)
  "Around advice for `bookmark-handle-bookmark'.
When BOOKMARK is a directory, reuse an existing dired buffer for it
rather than piling up duplicates like \"downloads<7>\". The exception:
if another window on this frame already shows that directory, create a
fresh buffer, so there are two to work between."
  (let* ((file (bookmark-get-filename bookmark))
         (dir (and file (file-name-as-directory (expand-file-name file))))
         (my/dired-reuse-buffers
          (and dir
               (not (seq-some
                     (lambda (win)
                       (with-current-buffer (window-buffer win)
                         (and (derived-mode-p 'dired-mode)
                              (equal (file-name-as-directory
                                      (expand-file-name default-directory))
                                     dir))))
                     (delq (selected-window) (window-list)))))))
    (funcall orig bookmark)))

(defun my/dired-up-directory ()
  "Like dired-up-directory, but doesn't spawn a new buffer."
  (interactive)
  (find-alternate-file ".."))

(defvar my/dired-goto-line-visit t
  "When non-nil, `my/dired-ret' with a numeric prefix also
visits the file or directory at the target line.")

(defun my/dired-ret (&optional line)
  "Visit the file or directory at point, replacing the dired buffer.
With a numeric prefix LINE (type the digits, then RET — e.g. \"11 RET\"),
jump point to that line instead of visiting anything. If
`my/dired-goto-line-visit' is non-nil, also visit the file or directory
at the target line."
  (interactive "P")
  (if (not line)
      (dired-find-alternate-file)
    (goto-char (point-min))
    (forward-line (1- (prefix-numeric-value line)))
    (dired-move-to-filename)
    (when my/dired-goto-line-visit
      (dired-find-alternate-file))))

(defun my/find-regex-dired ()
  "Like find-dired, but takes a regex option and defaults to ignoring certain directories."
  (interactive)
  (let ((regex (read-from-minibuffer "find . -regex ")))
    (find-dired "."
                (concat "! -regex './node_modules/.*' "
                        "! -regex './.next/.*' "
                        (concat "-regex '" regex "'")))))

(defun my/occur-dwim ()
  (interactive)
  (if (use-region-p)
      (progn
        (deactivate-mark)
        (occur (my/region-text)))
    (call-interactively 'occur)))


;; # dwim region commands

(defun my/key-spc ()
  "Inserts `SPC` normally. If region is active, deactivate region mode instead."
  (interactive)
  (if (use-region-p)
      (call-interactively 'keyboard-quit)
    (call-interactively 'self-insert-command)))

(defun my/key-comma ()
  "Inserts `,` normally. If region is active, call sort-lines on region instead."
  (interactive)
  (if (use-region-p)
      (call-interactively 'sort-lines)
    (call-interactively 'self-insert-command)))

(defun my/key-backslash ()
  "Inserts `\\` normally. If region is active, delete horizontal space instead."
  (interactive)
  (if (use-region-p)
      (call-interactively 'delete-whitespace-rectangle)
    (call-interactively 'self-insert-command)))

(defun my/key-pipe ()
  "Inserts `|` normally. If region is active, call align-regexp instead."
  (interactive)
  (if (use-region-p)
      (call-interactively 'align-regexp)
    (call-interactively 'self-insert-command)))

(defun my/key-c ()
  "Inserts `c` normally. If region is active, call clear-rectangle instead."
  (interactive)
  (if (use-region-p)
      (call-interactively 'clear-rectangle)
    (call-interactively 'self-insert-command)))

(defun my/key-i ()
  "Inserts `i` normally. If region is active, call string-rectangle instead."
  (interactive)
  (if (use-region-p)
      (call-interactively 'string-rectangle)
    (call-interactively 'self-insert-command)))

(defun my/key-k ()
  "Inserts `k` normally. If region is active, call kill-region instead."
  (interactive)
  (if (use-region-p)
      (call-interactively 'kill-region)
    (call-interactively 'self-insert-command)))

(defun my/key-l ()
  "Inserts `l` normally. If region is active, call ispell instead."
  (interactive)
  (if (use-region-p)
      (call-interactively 'ispell)
    (call-interactively 'self-insert-command)))

(defun my/key-n ()
  "Inserts `n` normally. If region is active, call rectangle-number-lines instead."
  (interactive)
  (if (use-region-p)
      (call-interactively 'rectangle-number-lines)
    (call-interactively 'self-insert-command)))

(defun my/key-o ()
  "Inserts `o` normally. If region is active, call open-rectangle instead."
  (interactive)
  (if (use-region-p)
      (call-interactively 'open-rectangle)
    (call-interactively 'self-insert-command)))

(defun my/key-w ()
  "Inserts `w` normally. If region is active, call kill-ring-save instead."
  (interactive)
  (if (use-region-p)
      (call-interactively 'kill-ring-save)
    (call-interactively 'self-insert-command)))

(defun my/key-x ()
  "Inserts `x` normally. If region is active, call exchange-point-and-mark instead."
  (interactive)
  (if (use-region-p)
      (call-interactively 'exchange-point-and-mark)
    (call-interactively 'self-insert-command)))


;; # Editing

(defun my/kill-ring-save-dwim ()
  "Saves the region if region is active, else save the current line."
  (interactive)
  (if (use-region-p)
      (call-interactively 'kill-ring-save)
    (if (eq last-command 'my/kill-ring-save-dwim)
        (kill-ring-save (point-min) (point-max))
      (kill-ring-save (+ (line-beginning-position) (current-indentation))
                      (+ (line-end-position) 1))))
  (message "%s" (string-trim (car kill-ring))))

(defun my/yank ()
  "Works just like yank, but also replaces the active region."
  (interactive)
  (if (use-region-p)
      (delete-region (region-beginning) (region-end)))
  (call-interactively 'yank))

(defun my/kill-line-to-other-window ()
  "Kill from point through the line's newline and yank it at point in the other window.
In org, from the start of a heading or list item, kill the whole subtree
or item instead, as `my/org-kill-line-dwim' does."
  (interactive)
  (let ((win (next-window nil 'nomini)))
    (when (eq win (selected-window))
      (user-error "No other window"))
    (let ((text
           (if (and (derived-mode-p 'org-mode)
                    (save-excursion (skip-chars-backward " \t") (bolp))
                    (or (org-at-heading-p) (org-at-item-p)))
               ;; A kill right after another appends to it; start a fresh
               ;; entry so the kill ring's head is just this text.
               (let ((last-command nil))
                 (my/org-kill-line-dwim)
                 (current-kill 0))
             (let ((end (min (1+ (line-end-position)) (point-max))))
               (prog1 (buffer-substring (point) end)
                 (kill-region (point) end))))))
      ;; Selecting the window inserts at its own point and leaves that point
      ;; after the text, so repeated kills land in order.
      (with-selected-window win
        (insert-for-yank text)))))

(defun my/kill-block (arg)
  (interactive "p")
  (save-excursion
    (mark-paragraph arg)
    (kill-region (region-beginning) (region-end))))

(defun my/indent-block ()
  (interactive)
  (let ((indent-buffer (eq last-command 'my/indent-block)))
    (save-excursion
      (if indent-buffer (mark-whole-buffer) (mark-paragraph))
      (indent-for-tab-command)
      (if indent-buffer (message "Indenting buffer...done")))))

(defun my/indent-rigidly-right ()
  "Like `indent-rigidly-right', but acts on the current line if no region is active."
  (interactive)
  (if (use-region-p)
      (progn
        (indent-rigidly-right (region-beginning) (region-end))
        ;; Keep the region active so the command can be repeated.
        (setq deactivate-mark nil))
    (indent-rigidly-right (line-beginning-position) (line-end-position))))

(defun my/indent-rigidly-left ()
  "Like `indent-rigidly-left', but acts on the current line if no region is active."
  (interactive)
  (if (use-region-p)
      (progn
        (indent-rigidly-left (region-beginning) (region-end))
        ;; Keep the region active so the command can be repeated.
        (setq deactivate-mark nil))
    (indent-rigidly-left (line-beginning-position) (line-end-position))))

(defun my/open-line ()
  "Opens a new line above and indents."
  (interactive)
  (beginning-of-line)
  (open-line 1)
  (indent-according-to-mode))

(defun my/duplicate-block (arg)
  (interactive "p")
  (save-excursion
    (dotimes (n arg)
      (mark-paragraph)
      (copy-to-register '@ (region-beginning) (region-end))
      (insert-register '@))))

(defun my/transpose-line (&optional down?)
  "Moves a line up or down.

ARGUMENTS
DOWN? [bool] [default = t]    If true, transposes the line downwards."
  (interactive)
  (let ((pos (point))
        (col (current-column)))
    (if down?
        (progn
          (next-line)
          (transpose-lines 1)
          (previous-line))
      (transpose-lines 1)
      (previous-line 2))
    (move-to-column col)))

(defun my/transpose-line-down ()
  (interactive)
  (my/transpose-line t))

(defun my/comment-line ()
  (interactive)
  (save-excursion
    (if (use-region-p)
        (progn
          (if (= (point) (region-beginning))
              (progn (beginning-of-line) (exchange-point-and-mark) (end-of-line))
            (progn (end-of-line) (exchange-point-and-mark) (beginning-of-line)))
          (comment-dwim nil))
      (beginning-of-line)
      (set-mark-command nil)
      (move-end-of-line nil)
      (comment-dwim nil))))

(defun my/comment-block (arg)
  (interactive "p")
  (if (use-region-p)
      (comment-dwim nil)
    (save-excursion
      (mark-paragraph arg)
      (comment-dwim nil))))

(defun my/close-html-tag ()
  (interactive)
  (duplicate-dwim 1)
  (back-to-indentation)
  (forward-char 1)
  (insert "/"))

(defun my/revert-buffer ()
  (interactive)
  (revert-buffer t t))

(defun my/ispell-word-or-buffer (arg)
  "Spell-check the word at point. With prefix ARG, check the whole buffer."
  (interactive "P")
  (if arg
      (ispell-buffer)
    (ispell-word)))


;; # Math, numbers

(defun my/increment (&optional arg)
  "Increment next number on line by ARG."
  (interactive "P")
  (cond ((eq arg nil)
         (setq arg 1))
        ((equal arg '(4))
         (setq arg -1)))
  (let ((origin (point)))
    ;; Go to the starting position of the number.
    (while (looking-back "[0-9-\.]")
      (backward-char))
    ;; If number is found, increment it, and move point to start of number.
    (if (search-forward-regexp "-?[0-9]\+" (line-end-position) t)
        (progn
          (replace-match (number-to-string (+ (string-to-number (match-string 0)) arg)))
          (goto-char (match-beginning 0)))
      ;; If number is not found, return point to original position.
      (goto-char origin))))

(defun my/decrement (&optional arg)
  "Decrement next number on line by ARG."
  (interactive "P")
  (cond ((eq arg nil)
         (setq arg -1))
        ((equal arg '(4))
         (setq arg 1))
        (t (setq arg (* arg -1))))
  (my/increment arg))


;; # Keyboard Macros

(defun my/call-macro-dwim (arg)
  "Calls a kmacro. If region is active, apply kmacro to each line."
  (interactive "p")
  (if (use-region-p)
      (progn
        (apply-macro-to-region-lines (region-beginning) (region-end))
        (deactivate-mark))
    (kmacro-end-and-call-macro arg)))


;; # Mini-apps

(defun my/list-packages ()
  (interactive)
  (let ((existing-buffer (get-buffer "*Packages*")))
    (if existing-buffer
        (switch-to-buffer existing-buffer)
      (call-interactively 'list-packages))))

(defun my/visit-snippet-directory ()
  "Visits the yasnippet directory for the current major mode."
  (interactive)
  (let* ((root-snippet-dir (car yas-snippet-dirs))
         (mode-snippet-dir (format "%s/%s/" root-snippet-dir (symbol-name major-mode))))
    (if (file-directory-p mode-snippet-dir)
        (dired mode-snippet-dir)
      (dired root-snippet-dir)
      (message "Could not find snippet directory: %s" mode-snippet-dir))))


;; # org-mode

(defun my/insert-uuid ()
  "Inserts a UUID at point generated from 'org-id-uuid."
  (interactive)
  (insert (org-id-uuid)))

(defun my/org-table-mark-field ()
  (interactive)
  (if (not (looking-back "|[[:blank:]]"))
      (org-table-beginning-of-field 0))
  (set-mark-command nil)
  (org-table-end-of-field 0)
  (exchange-point-and-mark))

(defun my/org-evaluate-time-range ()
  "Evaluates a time range, or a range since now."
  (interactive)
  (condition-case nil
      (call-interactively 'org-evaluate-time-range)
    (error (if (org-at-timestamp-p 'lax)
               (let* ((timestamp (match-string 0))
                      (days-ago (* (org-time-stamp-to-now timestamp) -1))
                      (postfix (if (or (= days-ago 0) (> (abs days-ago) 1)) "s" "")))
                 (message "%s day%s" days-ago postfix))))))

(defun my/org-open-at-point-dwim (arg)
  "Open link at point, or all links in region if mark is active."
  (interactive "P")
  (if (use-region-p)
      (my/org-open-links-in-region (region-beginning) (region-end))
    (org-open-at-point arg)))

;; Stock `C-c C-c' only acts on the item at point, never adds a checkbox
;; without `C-u', and gives the prefixes other meanings (`C-u' toggles
;; presence, `C-u C-u' sets "[-]").
(defun my/org--set-checkboxes (beg end box &optional only-missing)
  "Set the checkbox of each list item between BEG and END to BOX.
BOX is a string like \"[ ]\", or nil to remove the checkbox.  With
ONLY-MISSING, leave items that already have a checkbox alone.
Return non-nil if any item was changed."
  ;; The marker must advance past a checkbox inserted right at END, as
  ;; happens on an empty item, or the next search's bound is behind point.
  (let ((end (copy-marker end t))
        changed)
    (save-excursion
      (goto-char beg)
      (while (org-list-search-forward (org-item-beginning-re) end t)
        (let* ((item (line-beginning-position))
               (struct (org-list-struct))
               (old-struct (copy-tree struct))
               (cur-box (org-list-get-checkbox item struct)))
          (unless (or (equal cur-box box) (and only-missing cur-box))
            (org-list-set-checkbox item struct box)
            (org-list-write-struct struct (org-list-parents-alist struct) old-struct)
            (setq changed t))
          (goto-char item)
          (end-of-line))))
    (move-marker end nil)
    (when changed (org-update-checkbox-count-maybe))
    changed))

(defun my/org-ctrl-c-ctrl-c-checkbox ()
  "Act on the checkboxes of the list items in the active region, or at point.
Items lacking a checkbox get an empty one; once they all have one, toggle
them.  With `C-u', set them to \"[-]\"; with `C-u C-u', remove them.
For `org-ctrl-c-ctrl-c-hook': return nil when there is nothing to do here."
  (let* ((regionp (org-region-active-p))
         (beg (if regionp (region-beginning) (line-beginning-position)))
         (end (if regionp (region-end) (line-end-position))))
    (when (and (not (org-at-radio-list-p))
               (if regionp
                   (save-excursion
                     (goto-char beg)
                     (org-list-search-forward (org-item-beginning-re) end t))
                 (org-at-item-p)))
      (cond ((equal current-prefix-arg '(4)) (my/org--set-checkboxes beg end "[-]"))
            ((equal current-prefix-arg '(16)) (my/org--set-checkboxes beg end nil))
            ((my/org--set-checkboxes beg end "[ ]" t)
             ;; A checkbox added at point (as on an empty item) leaves point
             ;; before it; move past it so typing continues the item.
             (unless regionp
               (save-match-data
                 (when (and (save-excursion
                              (beginning-of-line)
                              (looking-at org-list-full-item-re))
                            (match-end 3)
                            (< (point) (match-end 3)))
                   (goto-char (match-end 3))
                   (skip-chars-forward " \t" (line-end-position))))))
            (t (org-toggle-checkbox)))
      (when regionp
        (setq deactivate-mark nil))  ;; Keep the region, so the key can be repeated.
      t)))

(defun my/org-fill-paragraph (&optional justify)
  "Fill the element at point, or only the lines of the active region.
With a region, `org-fill-paragraph' fills every paragraph the region
touches, out to its full extent; narrowing to the region's lines first
leaves the rest of those paragraphs alone. With a prefix argument,
justify as well."
  (interactive (progn (barf-if-buffer-read-only)
                      (list (when current-prefix-arg 'full))))
  (if (use-region-p)
      (let ((beg (save-excursion (goto-char (region-beginning)) (line-beginning-position)))
            (end (save-excursion (goto-char (region-end))
                                 ;; A region ending at bol doesn't take in that line.
                                 (if (and (bolp) (> (point) (region-beginning)))
                                     (point)
                                   (line-end-position)))))
        (save-restriction
          (narrow-to-region beg end)
          (org-fill-paragraph justify t)))
    (org-fill-paragraph justify)))

(defun my/org-narrow-dwim ()
  "Narrow to the subtree at point, or to the region if one is active.
Anywhere else, fall back to `narrow-to-region'."
  (interactive)
  (if (and (org-at-heading-p) (not (use-region-p)))
      (org-narrow-to-subtree)
    (call-interactively 'narrow-to-region)))

(defvar-local my/org-echo-heading--last-point nil
  "Where point was after the previous command.
The heading is only echoed when point has moved since then, so
messages from other commands aren't clobbered.")

(defun my/org-echo-heading--path ()
  "Outline path to the heading at point, as a list of (LEVEL . TITLE).
TITLE has its todo keyword, priority, tags and statistics cookies
stripped, and links replaced by their descriptions."
  (org-with-wide-buffer
   (let ((path '()))
     (org-back-to-heading t)
     (cl-loop do (push (cons (org-outline-level)
                             (replace-regexp-in-string
                              "[ \t]*\\[[0-9]*\\(?:%\\|/[0-9]*\\)\\][ \t]*" ""
                              (org-link-display-format (org-get-heading t t t t))))
                       path)
              while (org-up-heading-safe))
     path)))

(defun my/org-echo-heading ()
  "Echo the outline path of the heading point is under, if point moved.
Each segment is shown with its stars, e.g. \"* Top > ** Child\"."
  (unless (or (eq (point) my/org-echo-heading--last-point)
              (minibuffer-window-active-p (minibuffer-window))
              (org-before-first-heading-p))
    (let ((message-log-max nil))  ;; Keep it out of *Messages*.
      (message "%s"
               (mapconcat (lambda (h)
                            (propertize (format "%s %s" (make-string (car h) ?*) (cdr h))
                                        'face (nth (% (1- (car h)) org-n-level-faces)
                                                   org-level-faces)))
                          (my/org-echo-heading--path) " > "))))
  (setq my/org-echo-heading--last-point (point)))

(define-minor-mode my/org-echo-heading-mode
  "Echo the heading path point is under whenever point moves."
  :lighter nil
  (if my/org-echo-heading-mode
      (add-hook 'post-command-hook #'my/org-echo-heading nil t)
    (remove-hook 'post-command-hook #'my/org-echo-heading t)))

(defface my/org-today
  '((t :background "yellow" :foreground "black"))
  "Face highlighting timestamps of today's date.")

(defvar-local my/org-today--date nil
  "The date, as YYYY-MM-DD, the buffer's today highlighting was made for.")

(defun my/org-today--match (limit)
  "Font-lock matcher for a timestamp of today's date before LIMIT.
Matches active and inactive stamps, with or without a time, e.g.
\"<2026-10-01 Thu>\" or \"[2026-10-01 Thu 09:30]\"."
  (setq my/org-today--date (format-time-string "%F"))
  (re-search-forward (concat "[<[]" my/org-today--date "\\(?: [^]>\n]*\\)?[]>]")
                     limit t))

(defun my/org-today-refresh (window)
  "Rehighlight WINDOW's buffer if the date changed since it was highlighted.
Emacs sessions outlive days, so a buffer fontified yesterday would keep
yesterday's date highlighted."
  (with-current-buffer (window-buffer window)
    (unless (equal my/org-today--date (format-time-string "%F"))
      (font-lock-flush))))

(define-minor-mode my/org-today-mode
  "Highlight timestamps of today's date."
  :lighter nil
  (let ((keywords '((my/org-today--match 0 'my/org-today prepend))))
    (if my/org-today-mode
        (progn
          (font-lock-add-keywords nil keywords 'append)
          (add-hook 'window-buffer-change-functions #'my/org-today-refresh nil t)
          (add-hook 'window-selection-change-functions #'my/org-today-refresh nil t))
      (font-lock-remove-keywords nil keywords)
      (remove-hook 'window-buffer-change-functions #'my/org-today-refresh t)
      (remove-hook 'window-selection-change-functions #'my/org-today-refresh t))
    (font-lock-flush)))

(defun my/org--subtree-comment-tail ()
  "Where the comment run closing off the subtree at point starts.
Nil unless the subtree ends in one. A subtree runs to the next
heading, so comment lines sitting between the two -- \"# LATER\" and
its kind, marking off a section rather than saying anything about
this subtree -- end up inside it. Only a comment proper counts:
\"#+...\" is a keyword, and content."
  (save-excursion
    (let ((floor (line-beginning-position 2))
          (run (save-excursion (org-end-of-subtree t t) (point)))
          (comment nil))
      (while (and (> run floor)
                  (progn (goto-char run)
                         (forward-line -1)
                         (looking-at-p "^\\(#\\( \\|$\\)\\|[ \t]*$\\)")))
        (when (looking-at-p "^#\\( \\|$\\)") (setq comment t))
        (setq run (point)))
      (and comment run))))

(defun my/org-kill-line-dwim ()
  "Kill line, but kill whole subtrees and list items from their start.

With point before the stars of a heading or the bullet of a list
item, kill that heading or item along with everything under it.
A run of comment lines closing off the subtree is left standing.
Anywhere else, fall back to `org-kill-line'."
  (interactive)
  (let ((at-start (save-excursion (skip-chars-backward " \t") (bolp))))
    (save-restriction
      ;; Keep the kill away from that trailing comment run -- whether it
      ;; cuts the subtree below, or, on a folded heading, falls through
      ;; to `org-kill-line' and runs off through the hidden body. The cut
      ;; takes whole lines and wants the run's own start as its bound;
      ;; the line kill stops a newline short of it, or the comment ends
      ;; up joined onto what is left of the heading.
      (let ((tail (and (org-at-heading-p) (my/org--subtree-comment-tail))))
        (when tail
          (narrow-to-region (point-min)
                            (if (and at-start (org-at-heading-p)) tail (1- tail)))))
      (cond
       ((and at-start (org-at-heading-p))
        ;; `org-cut-subtree' runs to the next heading, so the blank lines
        ;; that separated this subtree from it go too and the two sections
        ;; close up. Count them first and put them back, the way the item
        ;; branch below keeps its own. Cutting through org rather than
        ;; `kill-region' keeps what `org-paste-subtree' reads to re-level
        ;; a yank.
        (let ((blanks 0))
          (save-excursion
            (goto-char (save-excursion (org-end-of-subtree t t) (point)))
            (forward-line -1)
            (while (and (looking-at-p "[ \t]*$") (not (bobp)))
              (setq blanks (1+ blanks))
              (forward-line -1)))
          (org-cut-subtree)
          (save-excursion (insert (make-string blanks ?\n)))))
       ((and at-start (org-at-item-p))
        (let* ((beg (org-in-item-p))
               (end (org-list-get-item-end beg (save-excursion (org-list-struct)))))
          (kill-region beg
                       ;; The item end swallows the blank lines after it; keep them.
                       (save-excursion
                         (goto-char end)
                         (skip-chars-backward " \t\n")
                         (min end (line-beginning-position 2))))))
       (t (org-kill-line))))))

(defun my/org-open-links-in-region (beg end)
  "Open all links in region."
  (interactive "r")
  (save-excursion
    (save-restriction
      (narrow-to-region beg end)
      (org-element-map (org-element-parse-buffer) 'link
        (lambda (link)
          (goto-char (org-element-property :begin link))
          (org-open-at-point))))))


;; # org-table

;; Bind this as needed.
;; (local-set-key (kbd "M-w") 'my/org-table-save-field)
(defun my/org-table-save-field ()
  (interactive)
  (if (use-region-p)
      (kill-ring-save (region-beginning) (region-end))
    (save-excursion
      (my/org-table-mark-field)
      (kill-ring-save (region-beginning) (region-end)))
    (message "Saved: %s" (car kill-ring))))


;; # Dired

(defvar-local my/dired-isearch-visit--origin nil
  "Point position before `my/dired-isearch-visit' moved to the top.")

(defun my/dired-isearch-visit--end ()
  "One-shot `isearch-mode-end-hook' for `my/dired-isearch-visit'.
On RET, visit the entry at point. On quit (C-g), restore point."
  (remove-hook 'isearch-mode-end-hook #'my/dired-isearch-visit--end t)
  (cond (isearch-mode-end-hook-quit
         (goto-char my/dired-isearch-visit--origin))
        ((and (eq this-command 'isearch-exit)
              isearch-success
              (> (length isearch-string) 0))
         (dired-find-alternate-file))))

(defun my/dired-isearch-visit ()
  "Isearch the dired buffer from the top; RET visits the match.
Like `isearch-forward-regexp', but the search always starts from the
beginning of the buffer, and exiting with RET on a match also visits
the file or directory at point (via `dired-find-alternate-file',
replacing the dired buffer). Quitting with C-g restores point."
  (interactive)
  (setq my/dired-isearch-visit--origin (point))
  (goto-char (point-min))
  (add-hook 'isearch-mode-end-hook #'my/dired-isearch-visit--end nil t)
  (isearch-forward-regexp))

(defun my/dired-do-kill-lines ()
  "Like `dired-do-kill-lines', but if no files are marked, kill the
line at point."
  (interactive)
  (if (save-excursion
        (goto-char (point-min))
        (re-search-forward (dired-marker-regexp) nil t))
      (dired-do-kill-lines)
    (dired-do-kill-lines 1)))

(defun my/dired-do-rename-here ()
  "Like dired-do-rename, but restricts target to the current window."
  (interactive)
  (let ((saved-dired-dwim-target dired-dwim-target))
    (setq dired-dwim-target nil)
    (unwind-protect
        (call-interactively 'dired-do-rename)
      (setq dired-dwim-target saved-dired-dwim-target))))

(defvar my/dired-load-handlers
  '(("lisp" . my/dired-load-slime))
  "Alist of (FILE-EXTENSION . LOADER) used by `my/dired-do-load'.
LOADER is called with the file name.  Files whose extension has no
entry are loaded as Emacs Lisp via `dired-load'.")

(defun my/dired-load-slime (file)
  "Load FILE into the connected Common Lisp image (e.g. stumpwm) via SLIME."
  (require 'slime)
  (slime-load-file file))

(defun my/load-file-by-type (file)
  "Load FILE, choosing the loader by extension from `my/dired-load-handlers'.
Files with no matching handler are loaded into Emacs as Emacs Lisp."
  (let ((loader (cdr (assoc (file-name-extension file)
                            my/dired-load-handlers))))
    (if loader
        (funcall loader file)
      (load-file file))))

(defun my/dired-do-load (&optional arg)
  "Like dired-do-load, but dispatches on file type.
Loads the marked (or next ARG) files, choosing the loader by file
extension from `my/dired-load-handlers'.  Files with no matching
handler are loaded into Emacs as usual."
  (interactive "P")
  (require 'dired-aux)
  (dired-map-over-marks-check
   (lambda ()
     (let ((file (dired-get-filename)))
       (condition-case err
           (progn
             (my/load-file-by-type file)
             nil)
         (error
          (dired-log "Load error for %s:\n%s\n" file err)
          (dired-make-relative file)))))
   arg 'load t))

(defun my/find-name-dired ()
  "Like find-name-dired, but uses the current directory by default."
  (interactive)
  (let ((pattern (read-regexp "find . -name PATTERN: ")))
    (find-name-dired default-directory pattern)))

(defun my/dired-context-edit-file ()
  "Opens a program to edit marked files."
  (interactive)
  (let* ((paths (dired-get-marked-files))
         ;; Filter for image file types.
         (image-paths (seq-filter 'my/is-image-p paths))
         ;; Image paths joined and surrounded by single quotes.
         (cmd-arg (mapconcat (lambda (path) (format "'%s'" path)) image-paths " ")))
    (async-shell-command (format "gimp %s" cmd-arg))))

(defun my/dired-open-gallery ()
  "Opens a gallery program to view images in the current directory."
  (interactive)
  (async-shell-command (format "geeqie %s" (replace-regexp-in-string " " "\\\\ " default-directory))))

(defun my/dired-resize-image ()
  "Resize marked images and save to a subdirectory."
  (interactive)
  (let ((marker (point-marker)))
    (dolist (path (seq-filter 'my/is-image-p (dired-get-marked-files)))
      (let* ((filename (file-name-nondirectory path))                        ;; img.jpg
             (extension (file-name-extension filename))                      ;; jpg
             (no-extension (file-name-sans-extension filename))              ;; img
             (directory (file-name-directory path))                          ;; /path/to/
             (output-directory (file-name-as-directory no-extension))        ;; img/
             (full-output-path (concat directory output-directory filename)) ;; /path/to/img/img.jpg
             (full-output-path-2x                                            ;; /path/to/img/img@2x.jpg
              (format "%s%s%s@2x.%s" directory output-directory no-extension extension)))
        (if (not (file-directory-p output-directory))
            (dired-create-directory output-directory))
        ;; (shell-command (format "convert %s -resize 259x324 -quality 92 %s" path full-output-path))
        ;; (shell-command (format "convert %s -resize 518x648 -quality 92 %s" path full-output-path-2x))
        (shell-command (format "convert %s -resize 320x400 -quality 92 %s" path full-output-path))
        (shell-command (format "convert %s -resize 480x600 -quality 92 %s" path full-output-path-2x))
        ))
    (dired-unmark-all-marks)
    (goto-char marker)
    (revert-buffer)))



;; # Deadgrep

(defun my/deadgrep-display-result ()
  "Displays the result in other window without moving point."
  (interactive)
  (deadgrep-visit-result-other-window)
  (other-window -1))

(defun my/deadgrep-display-next-result ()
  "Displays the next result in the other window."
  (interactive)
  (call-interactively 'deadgrep-forward-match)
  (deadgrep-visit-result-other-window)
  (other-window -1))

(defun my/deadgrep-display-prev-result ()
  "Displays the previous result in the other window."
  (interactive)
  (call-interactively 'deadgrep-backward-match)
  (deadgrep-visit-result-other-window)
  (other-window -1))


;; Magit

(defun my/git-staged-renames ()
  "Return a list of (OLD . NEW) conses for staged renames."
  (delq nil
        (mapcar (lambda (line)
                  (when (string-prefix-p "R" line)
                    (pcase-let ((`(,_ ,old ,new) (split-string line "\t")))
                      (cons old new))))
                (magit-git-lines "diff" "--cached" "--find-renames"
                                 "--name-status"))))

(defun my/git-rename-for-file (file renames)
  "Return the (OLD . NEW) pair in RENAMES that involves FILE, or nil."
  (seq-find (lambda (r) (or (equal (car r) file) (equal (cdr r) file)))
            renames))

(defun my/magit-load ()
  "Load the file at point, dispatching on file type like `my/dired-do-load'.
The loader is chosen by file extension from `my/dired-load-handlers';
files with no matching handler are loaded into Emacs as Emacs Lisp."
  (interactive)
  (my/load-file-by-type (magit-file-at-point t t)))

(defun my/magit-quick-commit ()
  "Stage and commit when exactly one file is modified.
Uses 'modified:   filename' as the commit message, or, when the staged
change is a rename, git's 'renamed:    old -> new' format."
  (interactive)
  (let* ((file-at-point (magit-file-at-point))
         (renames (my/git-staged-renames))
         (unstaged (magit-unstaged-files))
         (staged (magit-staged-files)))
    (cond
     (file-at-point
      ;; Highest priority: commit only the file under point.  A path-limited
      ;; commit ("git commit -- FILE") records just this file and leaves any
      ;; other staged files staged, so the staged state is preserved.
      (let ((rename (my/git-rename-for-file file-at-point renames)))
        (if rename
            ;; A detected rename is already fully staged (both sides); commit
            ;; the pair together so it records as a rename.
            (magit-run-git "commit" "-m"
                           (format "renamed:    %s -> %s" (car rename) (cdr rename))
                           "--" (car rename) (cdr rename))
          (magit-run-git "add" "--" file-at-point)
          (magit-run-git "commit" "-m" (format "modified:   %s" file-at-point)
                         "--" file-at-point))))
     (staged
      (let* ((file (car staged))
             (rename (my/git-rename-for-file file renames))
             (msg (if rename
                      (format "renamed:    %s -> %s" (car rename) (cdr rename))
                    (format "modified:   %s" file))))
        (magit-run-git "commit" "-m" msg)))
     (unstaged
      (let* ((file (car unstaged))
             (msg (format "modified:   %s" file)))
        (magit-run-git "add" file)
        (magit-run-git "commit" "-m" msg)))
     ((magit-untracked-files)
      (let* ((file (car (magit-untracked-files)))
             (msg (format "modified:   %s" file)))
        (magit-run-git "add" file)
        (magit-run-git "commit" "-m" msg)))
     (t
      (user-error "my/magit-quick-commit: no modified files")))))

(defun my/commit-current-file ()
  "Save and commit the visited file alone, with no prompts.
Uses the same 'modified:   filename' message as `my/magit-quick-commit'.
A path-limited commit leaves anything else that is staged untouched."
  (interactive)
  (require 'magit)
  (let ((file buffer-file-name)
        (top (magit-toplevel)))
    (unless file (user-error "Buffer is not visiting a file"))
    (unless top (user-error "Not in a git repository"))
    (when (buffer-modified-p) (save-buffer))
    (let* ((default-directory top)
           (rel (file-relative-name file top)))
      (if (and (magit-file-tracked-p rel)
               (magit-git-success "diff" "--quiet" "HEAD" "--" rel))
          (message "No changes to %s" rel)
        (magit-run-git "add" "--" rel)
        (if (zerop (magit-run-git "commit" "-m" (format "modified:   %s" rel) "--" rel))
            (message "Committed %s" rel)
          (user-error "Commit of %s failed; see `magit-process-buffer'" rel))))))

(defun my/magit-display-buffer (buffer)
  "Display magit BUFFER, putting status buffers in another window.
Magit's traditional function gives `display-buffer' no action for status
buffers, so in a single unsplittable window it falls back to the
selected one. Here a status buffer reuses a window already showing it,
else some other window, else a new window split off to the right. If
the selected window already shows it, it stays put. Other buffers are
displayed the traditional way."
  (if (and (eq (buffer-local-value 'major-mode buffer) 'magit-status-mode)
           (not (eq (window-buffer) buffer)))
      (display-buffer buffer '((display-buffer-reuse-window
                                display-buffer-use-some-window
                                display-buffer-in-direction)
                               (direction . right)
                               (inhibit-same-window . t)))
    (magit-display-buffer-traditional buffer)))

(defun my/magit-copy-branch-name ()
  "Save the branch or tag at point to the kill ring, and echo it.
Magit's own `magit-copy-section-value' resolves a ref to its hash before
killing it, so on a branch line it yields the commit rather than the
name. This keeps the name."
  (interactive)
  (if-let ((ref (or (magit-branch-at-point) (magit-tag-at-point))))
      (kill-new (message "%s" ref))
    (user-error "No branch or tag at point")))

(defun my/magit-top-level-sections ()
  "Return the top-level sections of the current magit buffer.
These are the major headings: \"Untracked files\", \"Unstaged changes\",
\"Recent commits\", etc."
  (and (bound-and-true-p magit-root-section)
       (oref magit-root-section children)))

(defun my/magit-section-forward-top-level ()
  "Move to the beginning of the next top-level section."
  (interactive)
  (if-let ((next (seq-find (lambda (s) (> (oref s start) (point)))
                           (my/magit-top-level-sections))))
      (magit-section-goto next)
    (user-error "No next top-level section")))

(defun my/magit-section-backward-top-level ()
  "Move to the beginning of the current or the previous top-level section.
When point is already at the beginning of a top-level section, move to
the previous one."
  (interactive)
  (if-let ((prev (seq-find (lambda (s) (< (oref s start) (point)))
                           (reverse (my/magit-top-level-sections)))))
      (magit-section-goto prev)
    (user-error "No previous top-level section")))


;; php, web-mode

(defun my/eval-php ()
  "Evaluates the line or the region in php interpreter."
  (interactive)
  (if (use-region-p)
      (shell-command-on-region (region-beginning) (region-end) "php -a")
    (shell-command-on-region (+ (line-beginning-position) (current-indentation))
                             (region-end)
                             "php -a")))
