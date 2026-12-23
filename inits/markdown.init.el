;;; markdown.init.el --- init for markdown
;;; Commentary:
;; provide markdown.init.
;;; Code:

(require 'cl-lib)
(require 'quote-colors)

(defvar md-mode-map (make-sparse-keymap)
  "Keymap for `md-mode`.")

(easy-mmode-define-minor-mode md-mode
  "This is a custom mode for enhanced Markdown display."
  :init-value nil
  :lighter "MD"
  :keymap md-mode-map)

;; キーバインドの設定

(defun my-insert-markdown-h1 ()
  "Insert a Markdown H1 heading."
  (interactive)
  (my-insert-markdown-heading 1))

(defun my-insert-markdown-h2 ()
  "Insert a Markdown H2 heading."
  (interactive)
  (my-insert-markdown-heading 2))

(defun my-insert-markdown-h3 ()
  "Insert a Markdown H3 heading."
  (interactive)
  (my-insert-markdown-heading 3))

(defun my-insert-markdown-h4 ()
  "Insert a Markdown H4 heading."
  (interactive)
  (my-insert-markdown-heading 4))

(defun my-insert-markdown-h5 ()
  "Insert a Markdown H5 heading."
  (interactive)
  (my-insert-markdown-heading 5))

(defun my-insert-markdown-h6 ()
  "Insert a Markdown H6 heading."
  (interactive)
  (my-insert-markdown-heading 6))

(defun my-insert-markdown-em ()
  "Insert a Markdown em."
  (interactive)
  (my-markdown-emphasis 1))

(defun my-insert-markdown-strong ()
  "Insert a Markdown strong."
  (interactive)
  (my-markdown-emphasis 2))

(defun my-insert-markdown-strong-em ()
  "Insert a Markdown strong em."
  (interactive)
  (my-markdown-emphasis 3))

(define-key md-mode-map (kbd "s-M-1") 'my-insert-markdown-h1)
(define-key md-mode-map (kbd "<s-M-kp-1>") 'my-insert-markdown-h1)
(define-key md-mode-map (kbd "s-M-2") 'my-insert-markdown-h2)
(define-key md-mode-map (kbd "<s-M-kp-2>") 'my-insert-markdown-h2)
(define-key md-mode-map (kbd "s-M-3") 'my-insert-markdown-h3)
(define-key md-mode-map (kbd "<s-M-kp-3>") 'my-insert-markdown-h3)
(define-key md-mode-map (kbd "s-M-4") 'my-insert-markdown-h4)
(define-key md-mode-map (kbd "<s-M-kp-4>") 'my-insert-markdown-h4)
(define-key md-mode-map (kbd "s-M-5") 'my-insert-markdown-h5)
(define-key md-mode-map (kbd "<s-M-kp-5>") 'my-insert-markdown-h5)
(define-key md-mode-map (kbd "s-M-6") 'my-insert-markdown-h6)
(define-key md-mode-map (kbd "<s-M-kp-6>") 'my-insert-markdown-h6)
(define-key md-mode-map (kbd "s-M-a") 'my-insert-markdown-link)
(define-key md-mode-map (kbd "s-M-i") 'my-insert-markdown-img)
(define-key md-mode-map (kbd "s-M-l") 'my-markdown-toggle-list)
(define-key md-mode-map (kbd "s-M-u") 'my-markdown-toggle-list)
(define-key md-mode-map (kbd "s-M-o") 'my-markdown-toggle-ordered-list)
(define-key md-mode-map (kbd "s-M-t") 'my-markdown-convert-table)
(define-key md-mode-map (kbd "s-M-e") 'my-insert-markdown-em)
(define-key md-mode-map (kbd "s-M-g") 'my-insert-markdown-strong)
(define-key md-mode-map (kbd "s-M-G") 'my-insert-markdown-strong-em)

;; my-insert-markdown-heading

(defun my-insert-markdown-heading (level)
  "Insert a Markdown heading of the specified LEVEL.
If a heading already exists, replace it with the specified level.
Move to the beginning of the line and adjust '#' characters.
If the line is empty, move the cursor to the end of the line."
  (interactive "p")  ; プレフィックス引数でレベルを指定
  (let ((is-empty-line (looking-at "^[[:space:]]*$")))  ; 空行かどうかを判定
    (save-excursion
      (beginning-of-line)  ; 行頭に移動
      ;; 行頭の`#+`を削除
      (when (looking-at "^#+\\s-*")  ; 行頭に`#`がある場合を確認
        (replace-match ""))          ; マッチ部分を削除
      ;; 指定レベルの`#`を挿入
      (insert (make-string level ?#))
      (insert " "))
    ;; 空行の場合は行末にカーソルを移動
    (when is-empty-line
      (end-of-line))))

;; my-markdown-toggle-list

(defun my-markdown-toggle-list ()
  "Insert `- ` at the beginning of the current line or selected lines in Markdown.
If no region is selected, move to the beginning of the line and insert `- `.
If multiple lines are selected, add `- ` at the beginning of each selected line."
  (interactive)
  (if (use-region-p)
      ;; 選択範囲がある場合
      (let ((start (region-beginning))
            (end (region-end)))
        (save-excursion
          (goto-char start)
          ;; 各行の先頭に`- `を追加
          (while (< (point) end)
            (beginning-of-line)
            (insert "- ")
            (forward-line 1))))
    ;; 選択範囲がない場合
    (progn
      (beginning-of-line) ; 行頭に移動
      (insert "- "))))    ; `- `を挿入

;; my-markdown-toggle-ordered-list

(defun my-markdown-toggle-ordered-list ()
  "Insert `1. ` at the beginning of the current line or numbered list for selected lines.
If no region is selected, move to the beginning of the line and insert `1. `.
If multiple lines are selected, number the selected lines sequentially."
  (interactive)
  (if (use-region-p)
      ;; 選択範囲がある場合
      (let ((start (region-beginning))
            (end (region-end))
            (counter 1)) ; 連番用カウンター
        (save-excursion
          (goto-char start)
          ;; 各行の先頭に連番を追加
          (while (< (point) end)
            (beginning-of-line)
            (if (not (looking-at "\\s-*$")) ; 空行でなければ
                (progn
                  (insert (format "%d. " counter)) ; 連番を挿入
                  (setq counter (1+ counter))))   ; カウンターをインクリメント
            (forward-line 1))))
    ;; 選択範囲がない場合
    (progn
      (beginning-of-line) ; 行頭に移動
      (insert "1. "))))   ; `1. `を挿入

;; my-insert-markdown-link

(defun my-insert-markdown-link ()
  "Insert a Markdown link or wrap selected text with one.
If there is a selected region, it wraps the text with a Markdown link.
If no region is selected, it inserts a default Markdown syntax."
  (interactive)
  (let ((url (read-string "Enter URL: "))) ; ミニバッファでURLを入力
    (if (use-region-p)
        ;; 選択範囲がある場合、選択範囲をアンカー記法でラップ
        (let* ((selected-text (buffer-substring-no-properties (region-beginning) (region-end))))
          (delete-region (region-beginning) (region-end))
          (insert (format "[%s](%s)" selected-text url)))
      ;; 選択範囲がない場合、デフォルトのアンカー記法を挿入
      (insert (format "[linkText](%s)" url)))))

;; my-insert-markdown-img

(defun my-insert-markdown-img ()
  "Insert a Markdown image link or wrap selected text with one.
If there is a selected region, it wraps the text with a Markdown image link.
If no region is selected, it inserts a default image Markdown syntax."
  (interactive)
  (let ((url (read-string "Enter Image URL: "))) ; ミニバッファでURLを入力
    (if (use-region-p)
        ;; 選択範囲がある場合、選択範囲を画像記法でラップ
        (let* ((selected-text (buffer-substring-no-properties (region-beginning) (region-end))))
          (delete-region (region-beginning) (region-end))
          (insert (format "![%s](%s)" selected-text url)))
      ;; 選択範囲がない場合、デフォルトの画像記法を挿入
      (insert (format "![alt](%s)" url)))))

;; my-markdown-convert-table

(defun my-markdown-convert-table ()
  "Convert tab-separated text into a Markdown table."
  (interactive)
  (if (use-region-p)
      (let* ((start (region-beginning))
             (end (region-end))
             ;; 選択範囲の最後が改行なら取り除く
             (selection (buffer-substring-no-properties start end))
             (selection (if (string-suffix-p "\n" selection)
                            (substring selection 0 -1)
                          selection))
             ;; 選択範囲を行ごとに分割
             (table-lines (split-string selection "\n"))
             ;; 各行をタブで分割して2次元リスト化
             (markdown-table (mapcar (lambda (line) (split-string line "\t")) table-lines))
             ;; 各列の最大幅を計算
             (max-column-widths
              (mapcar
               (lambda (col-index)
                 (apply #'max (mapcar
                               (lambda (row)
                                 (length (or (nth col-index row) "")))
                               markdown-table)))
               (number-sequence 0 (1- (length (car markdown-table)))))))
        (save-excursion
          ;; 選択範囲を置換
          (delete-region start end)
          ;; Markdownテーブルを生成
          (dolist (line markdown-table)
            (insert
             (concat "| "
                     (mapconcat
                      #'identity
                      (cl-mapcar
                       (lambda (col col-width)
                         (format (format "%%-%ds" col-width) (or col "")))
                       line max-column-widths)
                      " | ")
                     " |\n")))
          ;; ヘッダー用のセパレーターを挿入
          (goto-char start)
          (forward-line 1)
          (insert
           (concat "|-"
                   (mapconcat
                    (lambda (width) (make-string width ?-))
                    max-column-widths
                    "-|-")
                   "-|\n")))))
    (message "No region selected."))

;; my-markdown-emphasis

(defun my-markdown-emphasis (level)
  "Surround the active region with LEVEL asterisks (*).
If no region is active, insert the asterisks at the cursor position and place the cursor in between."
  (interactive "p") ; プレフィックス引数でLEVELを指定
  (let ((asterisks (make-string level ?*))) ; LEVELに基づいてアスタリスクを生成
    (if (use-region-p)
        (let ((start (region-beginning))
              (end (region-end)))
          (save-excursion
            (goto-char end)
            (insert asterisks)
            (goto-char start)
            (insert asterisks)))
      ;; If no region is selected
      (insert asterisks asterisks)
      (backward-char level))))

(defface my-md-inline-code-face '((t :inherit font-lock-constant-face))
  "Inline code in Markdown.")
(defface my-md-code-block-face '((t :inherit font-lock-constant-face))
  "Block code in Markdown.")

(defconst my-md-fence-regexp "^ \\{0,3\\}\\(`\\{3,\\}\\|~\\{3,\\}\\)\\(.*\\)$")

(defun my-md-opening-fence ()
  "Return the opening fence at point, if valid."
  (when (looking-at my-md-fence-regexp)
    (let ((run (match-string-no-properties 1))
          (info (match-string-no-properties 2)))
      (unless (and (eq (aref run 0) ?`) (string-match-p "`" info)) run))))

(defun my-md-inline-ranges (start end)
  "Find code spans in one paragraph, pairing equal-length delimiter runs."
  (save-excursion
    (goto-char start)
    (let ((closers (make-hash-table :test 'eql)) runs ranges)
      ;; Index runs backwards so an unmatched opener costs no extra scan.
      (while (re-search-forward "`+" end t)
        (push (cons (match-beginning 0) (point)) runs))
      (let (pairs)
        (dolist (run runs)
          (goto-char (car run))
          (let* ((width (- (cdr run) (car run)))
                 (escaped (cl-oddp (- (skip-chars-backward "\\\\" start))))
                 (open (+ (car run) (if escaped 1 0)))
                 (close (gethash (- (cdr run) open) closers)))
            (when close (push (list open close 'my-md-inline-code-face) pairs))
            (puthash width (cdr run) closers)))
        (dolist (pair pairs)
          (when (>= (car pair) start)
            (push pair ranges)
            (setq start (cadr pair)))))
      (nreverse ranges))))

(defun my-md-code-ranges ()
  "Collect ordered code ranges in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (let (ranges paragraph fence)
      (cl-labels ((finish-paragraph ()
                    (when paragraph
                      (dolist (span (my-md-inline-ranges paragraph (point)))
                        (push span ranges))
                      (setq paragraph nil))))
        (while (not (eobp))
          (cond
           ((setq fence (my-md-opening-fence))
            (finish-paragraph)
            (let ((start (point)))
              (forward-line 1)
              (unless (re-search-forward
                       (format "^ \\{0,3\\}%c\\{%d,\\}[ \t]*$"
                               (aref fence 0) (length fence)) nil t)
                (goto-char (point-max)))
              (push (list start (point) 'my-md-code-block-face) ranges)
              (forward-line 1)))
           ((looking-at "[ \t]*$") (finish-paragraph) (forward-line 1))
           ((and (null paragraph) (looking-at " \\{4\\}\\| \\{0,3\\}\t"))
            (push (list (point) (line-end-position) 'my-md-code-block-face) ranges)
            (forward-line 1))
           ((looking-at " \\{0,3\\}#\\{1,6\\}\\(?:[ \t]\\|$\\)")
            (finish-paragraph)
            (dolist (span (my-md-inline-ranges (point) (line-end-position)))
              (push span ranges))
            (forward-line 1))
           (t (unless paragraph (setq paragraph (point))) (forward-line 1))))
        (finish-paragraph))
      (vconcat (nreverse ranges)))))

(defvar-local my-md-code-cache nil)
(defvar-local my-md-code-face nil)

(defun my-md-match-code (limit)
  "Match the next code range, clipped to the current fontification region."
  (let ((tick (buffer-chars-modified-tick)))
    (unless (eq tick (car my-md-code-cache))
      (setq my-md-code-cache
            (cons tick (save-restriction (widen) (my-md-code-ranges))))))
  (let* ((ranges (cdr my-md-code-cache)) (low 0) (high (length ranges)))
    (while (< low high)
      (let ((mid (/ (+ low high) 2)))
        (if (<= (cadr (aref ranges mid)) (point))
            (setq low (1+ mid))
          (setq high mid))))
    (when (< low (length ranges))
      (pcase-let ((`(,start ,end ,face) (aref ranges low)))
        (when (< (max start (point)) limit)
          (set-match-data (list (max start (point)) (min limit end)))
          (setq my-md-code-face face)
          (goto-char (match-end 0))
          t)))))

(defun my-md-refontify-region (_beg _end _old-length)
  "A changed delimiter can affect either end of the document."
  (cons (point-min) (point-max)))

;; カラーリング

(defface my-md-strong-face
  '((t :foreground "#e65a9b" :weight bold))
  "Strong inline emphasis in Markdown.")

(defface my-strong-heading-face
  '((t :foreground "#ff6840" :weight bold))
  "Face for strong headings in md-mode.")

(defconst my-md-font-lock-keywords
  '(("^[ \t]*[-=]\\{3,\\}$" . 'font-lock-comment-face)
    ("\\[\\([^]]+\\)\\](\\([^)]*\\))" . 'font-lock-type-face)
    ("\\*\\*\\*\\(.*?\\)\\*\\*\\*" . 'my-md-strong-face)
    ("\\*\\*\\(.*?\\)\\*\\*" . 'my-md-strong-face)
    ("\\*\\(.*?\\)\\*" . 'font-lock-variable-name-face)
    ("^[ \t]*[-+*] " . 'font-lock-builtin-face)
    ("^# .+" . 'font-lock-function-name-face)
    ("^## .+" . 'my-strong-heading-face)
    ("^### .+" . 'font-lock-keyword-face)
    ("^#### .+" . 'font-lock-variable-name-face)
    ("^##### .+" . 'font-lock-string-face)
    ("^###### .+" . 'font-lock-constant-face))
  "Markdown styling rules applied before quotation colors.")

(defconst my-md-code-keywords '((my-md-match-code (0 my-md-code-face t))))

(defun my-md-configure-font-lock ()
  (if md-mode
      (progn
        (font-lock-add-keywords nil my-md-font-lock-keywords)
        (unless (derived-mode-p 'text-mode 'mail-mode)
          (my-enable-quote-colors))
        (font-lock-add-keywords nil my-md-code-keywords 'append)
        (add-function :override (local 'font-lock-extend-after-change-region-function)
                      #'my-md-refontify-region))
    (font-lock-remove-keywords nil my-md-font-lock-keywords)
    (font-lock-remove-keywords nil my-md-code-keywords)
    (unless (derived-mode-p 'text-mode 'mail-mode)
      (font-lock-remove-keywords nil my-quote-keywords))
    (remove-function (local 'font-lock-extend-after-change-region-function)
                     #'my-md-refontify-region)
    (setq my-md-code-cache nil))
  (font-lock-flush))

(add-hook 'md-mode-hook #'my-md-configure-font-lock)

(setq auto-mode-alist (cons '("\\.md\\'" . md-mode) auto-mode-alist))

;; Use the initial scratch buffer as a throwaway Markdown note.
(setq initial-major-mode 'text-mode)

(defun my-md-enable-for-note (&optional buffer)
  "Enable Markdown editing for ordinary notes after major mode selection."
  (with-current-buffer (or buffer (current-buffer))
    (when (and (not md-mode)
               (memq major-mode '(fundamental-mode text-mode default-generic-mode))
               (not (minibufferp))
               (if buffer-file-name
                   (and (member (downcase (or (file-name-extension buffer-file-name) ""))
                                '("" "txt" "md"))
                        (save-excursion
                          (goto-char (point-min))
                          (not (search-forward "\0" nil t))))
                 (or (equal (buffer-name) "*scratch*")
                     (not (string-match-p "\\`[ *]" (buffer-name))))))
      ;; generic-x treats a leading Markdown heading as a comment.
      (when (eq major-mode 'default-generic-mode) (fundamental-mode))
      (md-mode 1))))

;; File visitors have selected the language by this point.  New editor tabs
;; explicitly call text-mode; C-x b initializes its new buffer separately.
(add-hook 'find-file-hook #'my-md-enable-for-note 90)
(add-hook 'text-mode-hook #'my-md-enable-for-note 90)
(advice-add 'set-buffer-major-mode :after #'my-md-enable-for-note)

;;; ------------------------------------------------------------
;;; provides

(provide 'markdown.init)

;;; markdown.init.el ends here
