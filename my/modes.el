;; -*- lexical-binding: t; -*-
;;
;; Per-mode configuration.
;;
;; Each mode's whole configuration -- settings, hooks, and keybindings -- lives
;; in one `my/setup' form. Genuinely global configuration stays in my/conf.el;
;; the my/setup / my/bind / my/cmd helpers live in my/util.el.


(my/setup bookmark
  :init (setq bookmark-save-flag 1)  ;; Save ~/.emacs.d/bookmarks on every change.
        ;; Jumping to a directory reuses its dired buffer unless another window shows it.
        (advice-add 'bookmark-handle-bookmark :around #'my/bookmark-reuse-dired-buffer)
  :bindings (:hook bookmark-bmenu-mode-hook) bookmark-bmenu-mode-map
            "D" (my/cmd (bookmark-bmenu-unmark-all)
                        (bookmark-bmenu-delete)
                        (bookmark-bmenu-execute-deletions)))


(my/setup calendar
  :hooks (calendar-mode-hook 'diary-mark-entries)
  :bindings (:after calendar) calendar-mode-map
            "s-d"   'calendar-exit
            "<f12>" 'calendar-exit
            "l"     'calendar-forward-day
            "h"     'calendar-backward-day
            "j"     'calendar-forward-week
            "k"     'calendar-backward-week)


(my/setup css
  :hooks (css-mode-hook (lambda () (setq css-indent-offset 2)))
  :bindings (:hook css-mode-hook) css-mode-map
            "M-q" 'my/indent-block)


(my/setup deadgrep
  :bindings (:after deadgrep) deadgrep-mode-map
            "C-o" 'my/deadgrep-display-result
            "N"   'my/deadgrep-display-next-result
            "P"   'my/deadgrep-display-prev-result)


(my/setup diff-mode
  :bindings (:after diff-mode) diff-mode-map
            "C-c C-c" 'diff-apply-hunk)


(my/setup dired
  :init (setq dired-dwim-target t)  ;; Use other dired window as default copy/move path.
        (setq wdired-allow-to-change-permissions t)  ;; Allow editing file modes.
        (setq dired-listing-switches "-laXGh --group-directories-first")  ;; Order directories first.
        (setq dired-omit-files "^\\.$\\|^\\.\\.$")  ;; Hide . and .. directories.
        (setq dired-omit-lines nil)
        (setq dired-omit-extensions nil)
        ;; Always create a fresh dired buffer instead of reusing an existing one
        ;; (bookmark jumps excepted; see the bookmark setup).
        (advice-add 'dired-find-buffer-nocreate :around #'my/dired-find-buffer-nocreate)
  :after dired
         (add-to-list 'dired-no-confirm 'load)  ;; L (dired-do-load) without confirmation.
  :hooks (dired-mode-hook (lambda ()
                            (dired-hide-details-mode t)
                            (dired-omit-mode t)
                            (put 'dired-find-alternate-file 'disabled nil)
                            (when (file-remote-p default-directory)
                              (setq dired-listing-switches "-l"))))
         ;; wdired (buffer-local map): rebind C-a / M-m to skip dired's permission columns,
         ;; and C-RET to confirm the edit (same as C-c C-c).
         (wdired-mode-hook
          (lambda ()
            (local-set-key (kbd "C-a") (lambda () (interactive) (move-to-column 2)))
            (local-set-key (kbd "M-m") (lambda () (interactive) (move-to-column 2)))
            (local-set-key (kbd "C-<return>") 'wdired-finish-edit)))
  :bindings (:hook dired-mode-hook) dired-mode-map
            "P"        'my/dired-up-directory
            "/"        'my/dired-isearch-visit
            "M"        'dired-mark-files-regexp
            "C-c C-c"  'dired-toggle-read-only
            "r"        'my/dired-do-rename-here
            "+"        'dired-create-empty-file
            "C-+"      'dired-create-directory
            "<return>" 'my/dired-ret
            "I"        'dired-do-isearch-regexp
            "L"        'my/dired-do-load
            "M-r"      'dired-do-query-replace-regexp
            "F"        'my/find-regex-dired
            "N"        'my/find-name-dired
            "E"        'my/dired-context-edit-file
            "G"        'my/dired-open-gallery
            "q"        (my/cmd (quit-window t))  ;; Kill the dired buffer instead of burying it.
            "C-r"      (my/cmd-or 'my/isearch-backward-dwim 'my/dired-resize-image)
            "<backspace>" 'my/dired-do-kill-lines
            "j"        'dired-next-line
            "k"        'dired-previous-line)


(my/setup edebug
  ;; edebug-eval-mode buffers don't default to a Lisp mode; switch them to
  ;; emacs-lisp-mode so they pick up the shared Lisp editing setup and bindings.
  :hooks (edebug-eval-mode-hook (lambda ()
                                  (unless (eq major-mode 'emacs-lisp-mode)
                                    (emacs-lisp-mode)))))


;; empty-line-mode is loaded/enabled in init.el; this sets its fringe bitmap
;; (see the palette in empty-line-mode.el).
(my/setup empty-line
  :init (setq empty-line-bitmap 'hollow-square))


(my/setup git-commit
  :bindings (:after git-commit) git-commit-mode-map
            "C-<return>" 'with-editor-finish)


(my/setup help
  :init (setq help-window-select t)  ;; Focus describe buffers on load.
  :bindings :now help-mode-map
            "<mouse-8>" 'help-go-back
            "<mouse-9>" 'help-go-forward)


(my/setup ibuffer
  :bindings (:after ibuffer) ibuffer-mode-map
            "D"   'my/ibuffer-delete-no-conf
            "M-r" 'ibuffer-do-query-replace-regexp
            "/ ?" 'ibuffer-filter-by-predicate
            "/ e" 'ibuffer-filter-by-file-extension
            "/ q" 'ibuffer-pop-filter)


(my/setup image-mode
  :bindings (:after image-mode) image-mode-map
            "j" 'image-next-file
            "k" 'image-previous-file)


(my/setup js
  :hooks (js-mode-hook (lambda ()
                         (setq js-indent-level 2)
                         (setq-local require-final-newline nil)))
  ;; (local-set-key (kbd "M-.") 'lsp-find-definition)
  ;; (local-set-key (kbd "M-,") 'lsp-find-implementation)
  ;; (local-set-key (kbd "M-'") 'lsp-rename)
  :bindings (:after js) js-mode-map
            "M-q"     'my/indent-block
            "M-."     'my/mark-context
            "C-c C-/" 'my/toggle-jsx-comment
            "C-c /"   'my/close-html-tag)


(my/setup lua
  :init (setq lua-indent-level 2))


;; Reseed the calc stack with a set of demo expression shapes — a personal
;; testing convenience kept here, not in maf itself. The maf repo's
;; project-init.el has its own copy for the dev instance; this is for
;; everyday use, where project-init.el never loads. Bound to <f5> and
;; C-S-n below.
(defun my/maf-seed-calc ()
  "Reset the calc stack to a set of demo expression shapes.
Clears the current stack, then pushes each seed entry — a quick way
back to a known set of shapes for casual testing.  Replaces the stack;
the old contents remain on calc's undo list."
  (interactive)
  ;; calc-wrapper's epilogue renumbers and refreshes the display; raw
  ;; pushes would render every entry as level 1.
  (maf--with-calc-buffer
    (calc-wrapper
     (let ((n (calc-stack-size)))
       (when (> n 0) (calc-pop-stack n)))
     (mapc #'maf-push
           '("3:4"                  ; fraction
             "2.5"                  ; float
             "x"                    ; variable
             "(a + b) (2 c - d)"    ; nested expressions
             "2 x - 3 < 7"          ; inequality
             "f(x) = x^2 + 1"       ; function
             "sin(2 x + 1)"         ; trig
             "[a, b, c]"            ; vector
             "[1 .. 3]"             ; interval
             "6 x + 12"             ; expression
             "1 / (x^2 - 1)"        ; rational function
             "6 x + 12 = 18 y + 6"  ; equation
             )))))

(my/setup maf
  :hooks (calc-mode-hook 'maf-mode)
  :bindings (:after maf) maf-mode-map
            "<f5>"  'my/maf-seed-calc
            "C-S-n" 'my/maf-seed-calc
            "C-S-k" 'maf-erase
            "C-S-l" 'maf-reset-settings
            "C-S-j" 'mafcmd-coordinate-toggle)


(my/setup magit
  :init (setq magit-section-initial-visibility-alist
              '((recent . show)
                (unpushed . show)
                (untracked . show)
                (unstaged . show)        ;; Expand the Unstaged section (show the file list)...
                ([file unstaged] . hide))  ;; ...but keep each file's diff collapsed.
              ;; Update the revision buffer immediately when moving between commits.
              magit-update-other-window-delay 0
              ;; Always open the status buffer in another window.
              magit-display-buffer-function #'my/magit-display-buffer)
  :hooks (magit-mode-hook (lambda ()
                            (setq magit-save-repository-buffers nil)
                            (add-to-list 'magit-no-confirm 'stage-all-changes)
                            (add-to-list 'magit-no-confirm 'unstage-all-changes)))
         ;; Keep diff-hl's gutter in sync with magit's staging/commit operations.
         (magit-pre-refresh-hook 'diff-hl-magit-pre-refresh)
         (magit-post-refresh-hook 'diff-hl-magit-post-refresh)
  :bindings (:after magit) magit-mode-map
            "w"   'my/key-w
            "C-o" 'magit-diff-visit-file-other-window
            "G"   'my/magit-quick-commit
            "L"   'magit-push-current-to-pushremote
            ;; Jump between major headings instead of same-level siblings.
            "M-n" 'my/magit-section-forward-top-level
            "M-p" 'my/magit-section-backward-top-level
  ;; Every section in the refs buffer is a ref, so M-w copies the branch
  ;; (or tag) at point instead of the buffer's revision. Shadows
  ;; magit-copy-buffer-revision here only.
  :bindings (:after magit-refs) magit-refs-mode-map
            "M-w" 'my/magit-copy-branch-name
  ;; Magit stamps this map onto file and hunk sections as a `keymap' text
  ;; property, which outranks my/override-map. Unbind C-j so the override
  ;; (next-line) wins; C-<return> still visits the file.
  :bindings (:after magit-diff) magit-diff-section-map
            "C-j" nil)


(my/setup mathjax
  :init (define-minor-mode mathjax-mode
          "Mode for writing MathJax snippets."
          ;; If t, the minor mode is enabled by default.
          :init-value nil
          ;; Mode Line text when the minor mode is active.
          :lighter " Mathjax"
          ;; Custom keybindings when the minor mode is active.
          :keymap (let ((map (make-sparse-keymap)))
                    ;; (define-key map (kbd "KEY-SEQUENCE") 'COMMAND)
                    map)
          ;; Specifies whether the mode is global (t) or buffer local (nil).
          :global nil
          ;;The customization group under which the mode settings are categorized.
          :group 'mathjax-mode)
  :hooks (mathjax-mode-hook (lambda () (yas-activate-extra-mode 'mathjax-mode))))


(my/setup minibuffer
  :bindings :now minibuffer-mode-map
            "M-/" 'dabbrev-expand)


(my/setup occur
  :hooks (occur-mode-hook (lambda () (switch-to-buffer-other-window "*Occur*")))
  :bindings :now occur-mode-map
            "n" (my/cmd (occur-next) (occur-mode-display-occurrence))
            "p" (my/cmd (occur-prev) (occur-mode-display-occurrence)))


(my/setup org
  :init (setq org-adapt-indentation t)  ;; Indent after headings.
        (setq org-confirm-babel-evaluate nil)  ;; Evaluate code without confirmation.
        (setq org-startup-folded 'showeverything)  ;; Open files fully expanded, not folded.
        (custom-set-faces
         '(org-ellipsis ((t (:foreground "gray50")))))
        (setq org-ellipsis " [...]")
        (setq org-todo-keywords '((sequence "TODO"              "NEXT"                 "IN-PROGRESS"             "REVIEW"              "WAITING"              "FAILED"                "QUESTION"              "LIMBO"              "BACKLOG"      "|"     "NOTE"              "DONE-INT"                  "DONE")))
        (setq org-todo-keyword-faces     '(("TODO" . "yellow") ("NEXT" . "OrangeRed") ("IN-PROGRESS" . "cyan1") ("REVIEW" . "orchid") ("WAITING" . "orange") ("FAILED" . "DeepPink") ("QUESTION" . "grey50") ("LIMBO" . "grey50") ("BACKLOG" . "grey50") ("NOTE" . "grey50") ("DONE-INT" . "PaleGreen2") ("DONE" . "green")))
        (font-lock-add-keywords 'org-mode '(("`[^`\n]+`" 0 'org-code t)))  ;; Highlight `backtick` spans like =code=.
  :after org
         (set-face-attribute 'org-block-begin-line nil :foreground (face-foreground 'org-verbatim nil t))
         (set-face-attribute 'org-block-end-line nil :foreground (face-foreground 'org-verbatim nil t))
         (modify-syntax-entry ?` "\"" org-mode-syntax-table)  ;; Make autopair pair backticks, like "quotes".
  :hooks (org-mode-hook 'my/org-echo-heading-mode)
         (org-mode-hook 'my/org-today-mode)
         (org-ctrl-c-ctrl-c-hook 'my/org-ctrl-c-ctrl-c-checkbox)
  :bindings (:after org) org-mode-map
            "M-a"        'org-backward-element
            "M-e"        'org-forward-element
            "M-p"        'org-previous-visible-heading
            "M-n"        'org-next-visible-heading
            ;; "M--" 'org-meta-return
            "M-j"        'org-meta-return
            "C-j"        'org-newline-and-indent
            "C-k"        'my/org-kill-line-dwim
            "|"          'my/key-pipe
            "C-o"        'my/open-line
            "M-<return>" 'duplicate-dwim
            "M-q"        'my/org-fill-paragraph
            "C-,"        'my/switch-to-other-buffer
            "C-c C-v"    'my/revert-buffer
            "C-M--"      'org-insert-todo-heading
            ;; "C-M-."      'my/org-table-mark-field
            "C-c C-o"    'my/org-open-at-point-dwim
            "C-c C-y"    'my/org-evaluate-time-range
            "C-C C-,"    'org-agenda
            "C-c C-."    (my/cmd (org-insert-timestamp (current-time)))  ;; Insert today's date, no prompt.
            "<f5>"       'org-html-export-to-html
            "C-x n n"    'my/org-narrow-dwim
            "M-o"        'my/outline-toggle-all
            "C-<left>"   'org-metaleft
            "C-<right>"  'org-metaright
            "C-c C-b"    'my/diff-buffer-with-file)


;; prog-mode is the base mode for all programming modes.
(my/setup prog-mode
  :hooks (prog-mode-hook (lambda ()
                           (electric-pair-mode 0)
                           (diff-hl-mode t)
                           (hs-minor-mode t)
                           (show-point-mode t))))


(my/setup sh-mode
  ;; Buffer-local map: give sh-mode sentence motion on M-a / M-e.
  :hooks (sh-mode-hook
          (lambda ()
            (setq-local my/sh-mode-map (make-sparse-keymap))
            (define-key my/sh-mode-map (kbd "M-a") 'backward-sentence)
            (define-key my/sh-mode-map (kbd "M-e") 'forward-sentence)
            (use-local-map my/sh-mode-map))))


(my/setup sql
  :init (setq sql-connection-alist '((wnmu-edu-db (sql-product 'mysql)
                                                  (sql-user "david")
                                                  (sql-password "")
                                                  (sql-server "localhost")
                                                  (sql-database "wnmu_edu_db")))))


(my/setup text-mode
  :bindings :now text-mode-map
            "M-/" 'dabbrev-expand)


(my/setup web-mode
  :hooks (web-mode-hook (lambda ()
                          (setq web-mode-enable-auto-indentation nil)
                          (setq web-mode-markup-indent-offset 2)
                          (setq web-mode-code-indent-offset 2)
                          (setq web-mode-css-indent-offset 2)))
  :bindings (:hook web-mode-hook) web-mode-map
            "M-/"     'hippie-expand
            "C-M-i"   'completion-at-point
            "M-q"     'my/indent-block
            "C-c /"   (kmacro "< > C-b / C-f")
            "C-c C-c" 'my/eval-php)
