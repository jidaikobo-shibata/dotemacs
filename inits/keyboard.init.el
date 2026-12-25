;;; keyboard.init.el --- init for keyboard
;;; Commentary:
;; provide keyboard.init.
;;; Code:
(require 'settings.init)

(require 'minibuffer-focus.init)

;;; ------------------------------------------------------------
;; UbuntuでSuperキーとCtrlキーを入れ替える
(defun my-set-ctrl-key ()
  "Set left Super key to act as Ctrl key in Emacs."
  (interactive)
  ;; PGTK resolves modifier-value properties; its symbol is `control'.
  (setq x-super-keysym (if (eq window-system 'pgtk) 'control 'ctrl))
  (setq x-ctrl-keysym 'super))
(when (and my/swap-control-super (memq window-system '(x pgtk)))
  (my-set-ctrl-key))

;;; ------------------------------------------------------------
;; 選択範囲内のundoをしない
(defun my-undo-ignore-region ()
  "Undo the entire buffer even if there is a selection."
  (interactive)
  (let ((mark-active nil))
    (undo)))

(with-eval-after-load 'multiple-cursors
  (add-to-list 'mc--default-cmds-to-run-once 'my-undo-ignore-region))

(defun my/revert-buffer-safe ()
  "Revert buffer safely.
Ask for confirmation only when current buffer has unsaved changes."
  (interactive)
  (if (buffer-modified-p)
      (when (y-or-n-p "Buffer modified. Revert and lose changes? ")
        (revert-buffer :ignore-auto :noconfirm)
        (message "Reverted buffer: %s" (buffer-name)))
    (revert-buffer :ignore-auto :noconfirm)
    (message "Reverted buffer: %s" (buffer-name))))

;;; ------------------------------------------------------------
;; mac-likeなキーボード設定
;; thx http://www.unixuser.org/~euske/doc/emacsref/#file
(global-set-key (kbd "s-a") 'mark-whole-buffer)
(global-set-key (kbd "s-c") 'kill-ring-save)
(global-set-key (kbd "s-x") 'kill-region)
(global-set-key (kbd "s-v") 'yank)
(global-set-key (kbd "s-s") 'save-buffer)
(global-set-key (kbd "s-S") 'write-file)
(global-set-key (kbd "s-o") 'find-file)
(global-set-key (kbd "s-z") 'my-undo-ignore-region)
(global-set-key (kbd "s-Z") 'undo-redo)
(global-set-key (kbd "s-+") 'text-scale-increase)
(global-set-key (kbd "<s-kp-add>") 'text-scale-increase)
(global-set-key (kbd "s--") 'text-scale-decrease)
(global-set-key (kbd "<s-kp-subtract>") 'text-scale-decrease)
(global-set-key (kbd "<s-kp-equal>") (lambda () (interactive) (text-scale-mode 0)))
(global-set-key (kbd "s-=") (lambda () (interactive) (text-scale-mode 0)))
(global-set-key (kbd "<s-kp-0>") (lambda () (interactive) (text-scale-mode 0)))
(global-set-key (kbd "<s-0>") (lambda () (interactive) (text-scale-mode 0)))
(global-set-key (kbd "s-q") 'save-buffers-kill-emacs)
(global-set-key (kbd "<backspace>") 'delete-backward-char)
(global-set-key (kbd "<f5>") #'my/revert-buffer-safe)
(global-set-key (kbd "<s-up>") (lambda () (interactive "^") (goto-char (point-min))))
(global-set-key (kbd "<s-down>") (lambda () (interactive "^") (goto-char (point-max))))
;; (global-set-key (kbd "<s-left>") 'beginning-of-line)
;; (global-set-key (kbd "<s-right>") 'end-of-line)
(global-set-key (kbd "<s-left>") 'skip-chars-backward-dwim)
(global-set-key (kbd "<s-right>") 'skip-chars-forward-dwim)
(global-set-key (kbd "<prior>") 'backward-page)
(global-set-key (kbd "<next>") 'forward-page)

;;; ------------------------------------------------------------
;; M-g or cmd+opt+j で指定行へジャンプ
(global-set-key (kbd "M-g") 'goto-line)

(defun my/goto-line-cancel-on-focus-out ()
  "Run `goto-line', cancelling its prompt when another window is selected."
  (interactive)
  (my/with-minibuffer-cancel-on-focus-out
    (call-interactively #'goto-line)))

(global-set-key (kbd "M-s-j") #'my/goto-line-cancel-on-focus-out)

;;; ------------------------------------------------------------
;; escでC-g
(setq-default normal-escape-enabled t)
(define-key minibuffer-local-map [escape] 'minibuffer-keyboard-quit)
(define-key minibuffer-local-ns-map [escape] 'minibuffer-keyboard-quit)
(define-key minibuffer-local-completion-map [escape] 'minibuffer-keyboard-quit)
(define-key minibuffer-local-must-match-map [escape] 'minibuffer-keyboard-quit)
(define-key minibuffer-local-isearch-map [escape] 'minibuffer-keyboard-quit)
(define-key minibuffer-inactive-mode-map [escape] 'minibuffer-keyboard-quit)
(define-key isearch-mode-map [escape] 'isearch-abort) ; isearch
(global-set-key (kbd "<escape>") 'keyboard-quit) ; everywhere else
(global-set-key (kbd "M-ESC ESC") 'keyboard-quit)

;;; ------------------------------------------------------------
;;; 次/前の空行
;; gist-description: Emacs(Elisp): forward/backward-paragraphだとparagraph判定がメジャーモードごとで異なり、字義通りの「次の空行」にならないので、別途用意。
;; gist-id: ad27b19dd3779ccc1ff2
;; gist-name: move-to-next(previous)-blank-line.el
;; gist-private: nil

(defun move-to-previous-blank-line ()
  "Go to previous empty lines."
  (interactive "^")
  (goto-char
   (or (save-excursion
         (unless (bobp)
           (backward-char)
           (re-search-backward "^$" nil t)))
       (point-min))))

(defun move-to-next-blank-line ()
  "Go to next empty lines."
  (interactive "^")
  (goto-char
   (or (save-excursion
         (unless (eobp)
           (forward-char)
           (re-search-forward "^$" nil t)))
       (point-max))))

(global-set-key (kbd "<M-up>") 'move-to-previous-blank-line)
(global-set-key (kbd "<M-down>") 'move-to-next-blank-line)
(global-set-key (kbd "<C-up>") 'move-to-previous-blank-line)
(global-set-key (kbd "<C-down>") 'move-to-next-blank-line)

;;; ------------------------------------------------------------
;;; 自分好みのカーソル移動
;; gist-description: Emacs(Elisp): forward/backward-wordだと、移動距離が微妙に大きい。単語境界も微妙だった。ので、カーソル移動をちょっとカスタマイズ。
;; gist-id: 467f4302c002049bfb95511bd21cdbe7
;; gist-name: skip-chars-(forward|backward)-dwim.el
;; gist-private: nil

(defun my-skip-chars (forward)
  "Skip characters based on the direction FORWARD."
  (let ((start (point))
        (char-sets '("a-zA-Z0-9"
                     " "
                     "()"
                     "<>"
                     "ぁ-んー"
                     "ァ-ヶー"
                     "亜-黑ー")))
    (dolist (char-set char-sets)
      (when (eq start (point))
        (if forward
            (skip-chars-forward char-set)
          (skip-chars-backward char-set))))
    ;; Move one character if still at the start point
    (when (eq start (point))
      (if forward
          (forward-char 1)
        (backward-char 1)))))

(defun skip-chars-forward-dwim ()
  "Skip characters forward in a DWIM manner."
  (interactive "^")
  (my-skip-chars t))

(defun skip-chars-backward-dwim ()
  "Skip characters backward in a DWIM manner."
  (interactive "^")
  (my-skip-chars nil))

(global-set-key (kbd "<M-left>") 'skip-chars-backward-dwim)
(global-set-key (kbd "<M-right>") 'skip-chars-forward-dwim)

;;; ------------------------------------------------------------
;;; タブキー

(defvar my-tab-dwim-last-time 0
  "The last time TAB key was pressed in seconds.")

(defun my-tab-dwim ()
  "Insert tab, jump to link, or handle consecutive TAB presses."
  (interactive)
  (let ((current-time (float-time)))
    (cond
     ;; read-onlyバッファだったら次のリンク
     (buffer-read-only
      (forward-button 1 t))
     ;; ミニバッファだったらミニバッファ補完
     ((minibufferp (current-buffer))
      (minibuffer-complete))
     ;; beginning-of-lineだったらモードに応じたインデント移動
     ;; 0.5秒以内の打鍵ならタブを入力
     ((bolp)
      (if (< (- current-time my-tab-dwim-last-time) 0.5)
          (insert-tab-context)
        (indent-according-to-mode)))
     (t
      ;; 選択範囲があったらタブ文字（\t）で上書き
      (when mark-active (delete-region (region-beginning) (region-end)))
      (insert "\t")))
    (setq my-tab-dwim-last-time current-time)))

(defun insert-tab-context ()
  "Insert tab or space."
  (if indent-tabs-mode
      (insert "\t")
    (insert (make-string tab-width ?\s))))

(global-set-key (kbd "<tab>") 'my-tab-dwim)

(add-hook 'php-mode-hook
          #'(lambda()
              (define-key php-mode-map (kbd "TAB") 'my-tab-dwim)
              (define-key php-mode-map (kbd "<tab>") 'my-tab-dwim)))

;;; ------------------------------------------------------------
;;; 対応する括弧を選択

(defconst my-selection-bracket-pairs
  '((?\( . ?\)) (?\[ . ?\]) (?\{ . ?\})
    (?（ . ?）) (?［ . ?］) (?｛ . ?｝) (?「 . ?」) (?『 . ?』)
    (?【 . ?】) (?〈 . ?〉) (?《 . ?》) (?〔 . ?〕) (?〖 . ?〗)
    (?〘 . ?〙) (?〚 . ?〛) (?＜ . ?＞) (?｟ . ?｠) (?｢ . ?｣))
  "Bracket pairs recognized by the selection command.")

(defun my-selection-delimiters-p (opening closing)
  "Return non-nil if OPENING and CLOSING form a supported pair."
  (and closing
       (or (eq (cdr (assq opening my-selection-bracket-pairs)) closing)
           (and (eq opening closing) (memq opening '(?\" ?\' ?\`))))))

(defun my-selection-bracket-region ()
  "Return the bracket region around or adjacent to point, or nil."
  (let ((table (copy-syntax-table (syntax-table)))
        (position (point))
        (parse-sexp-ignore-comments t))
    (dolist (pair my-selection-bracket-pairs)
      (modify-syntax-entry (car pair) (string ?\( (cdr pair)) table)
      (modify-syntax-entry (cdr pair) (string ?\) (car pair)) table))
    (with-syntax-table table
      (save-excursion
        (let* ((state (parse-partial-sexp (point-min) position))
               (outside-open (and (assq (char-after position)
                                        my-selection-bracket-pairs)
                                  position))
               (outside-close (and (rassq (char-before position)
                                          my-selection-bracket-pairs)
                                   position))
               (opening (unless (nth 8 state)
                          (or outside-open
                              (and outside-close
                                   (ignore-errors (scan-sexps position -1)))
                              (nth 1 state))))
               (closing (and opening (ignore-errors (scan-sexps opening 1))))
               (expected (and opening
                              (cdr (assq (char-after opening)
                                         my-selection-bracket-pairs)))))
          (when (and expected closing (eq expected (char-before closing))
                     (<= opening position closing))
            (if (or (= position opening) (= position closing))
                (cons opening closing)
              (cons (1+ opening) (1- closing)))))))))

(defun my-selection-quote-region ()
  "Return the bounds of the quoted string containing point."
  (let* ((position (point))
         (state (save-excursion (syntax-ppss position)))
         (opening (and (nth 3 state) (nth 8 state)))
         (quote-char (and opening (char-after opening)))
         (closing (and (memq quote-char '(?\" ?\' ?`))
                       (ignore-errors (scan-sexps opening 1)))))
    (when (and closing (< position closing)
               (eq quote-char (char-before closing)))
      (cons opening closing))))

(defun my-selection-text-quote-region ()
  "Return the bounds of the paired quotes around point on this line."
  (let ((position (point))
        (limit (line-end-position)))
    (save-excursion
      (beginning-of-line)
      (catch 'found
        (while (re-search-forward
                "\\(?:\"\\(?:[^\"\\\\\n]\\|\\\\.\\)*\"\\|'\\(?:[^'\\\\\n]\\|\\\\.\\)*'\\|`\\(?:[^`\\\\\n]\\|\\\\.\\)*`\\)"
                limit t)
          (when (<= (match-beginning 0) position (match-end 0))
            (throw 'found (cons (match-beginning 0) (match-end 0)))))))))

(defun adjust-selection-based-on-context ()
  "Select a bracket pair or its contents, or adjust the active region.
At the outside edge of a pair, include the brackets.  Inside a
pair, select its contents.  With a region active, toggle adjacent
delimiters.  Inside a quoted string, include its quotes."
  (interactive)
  (if (use-region-p)
      (let ((start (region-beginning))
            (end (region-end)))
        (cond
         ((and (<= (+ start 2) end)
               (my-selection-delimiters-p (char-after start) (char-before end)))
          (goto-char (1+ start))
          (set-mark (1- end)))
         ((and (< (point-min) start) (< end (point-max))
               (my-selection-delimiters-p (char-before start) (char-after end)))
          (goto-char (1- start))
          (set-mark (1+ end)))
         (t
          (message "Selection does not match enclosing brackets or quotes"))))
    (let ((region (or (my-selection-quote-region)
                      (unless (derived-mode-p 'prog-mode)
                        (my-selection-text-quote-region))
                      (my-selection-bracket-region))))
      (if region
          (progn
            (goto-char (car region))
            (push-mark (cdr region) t t))
        (message "No brackets or quotes found")))))

(global-set-key (kbd "C-s-a") 'adjust-selection-based-on-context)

;;; ------------------------------------------------------------
;;; provides

(provide 'keyboard.init)

;;; keyboard.init.el ends here
