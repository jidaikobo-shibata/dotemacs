;;; mozc.init.el --- init for mozc-mode
;;; Commentary:
;; provide mozc.init.
;;; Code:

(add-to-list 'load-path "/usr/share/emacs/site-lisp/emacs-mozc")
(set-language-environment "Japanese")
(setq default-input-method "japanese-mozc")
(prefer-coding-system 'utf-8)

;;; ------------------------------------------------------------
;; search-center 側で `C-s <henkan>' 系の橋渡しを持つため、
;; ここでは通常の Mozc ON/OFF のみを扱う。

;;; ------------------------------------------------------------
;; ミニバッファやプロンプトでは <muhenkan> 系キーを無害化する
;;
;; この環境では、英数に切り替えたい気持ちで <muhenkan> を押すことが多い。
;; しかし Emacs の問い合わせ系プロンプトは、そのキーを「未知の入力」や
;; `Quit' として解釈することがあり、かなりストレスになる。
;;
;; ここでは以下の方針に統一する。
;; - 通常バッファでは従来どおり <muhenkan> で Mozc を抜ける
;; - ミニバッファや問い合わせプロンプトでは副作用を起こさず無視する
;; - isearch では完全な `ignore' ではなく `isearch-update' を呼んで
;;   プロンプト表示を保つ
;;
;; 実機ではキーイベント名が環境依存で揺れるため、候補をまとめて扱う。
(defconst my/muhenkan-keys
  '("<muhenkan>" [muhenkan] "<zenkaku-hankaku>" [zenkaku-hankaku] "<eisu-toggle>" [eisu-toggle]))

(defconst my/henkan-keys
  '("<henkan>" [henkan]
    "<hiragana>" [hiragana]
    "<hiragana-katakana>" [hiragana-katakana]
    "<kana>" [kana]
    "<higagana>" [higagana]))

(defun my/key->kbd (key)
  "Return KEY as a value acceptable to `define-key'.
KEY may be a key description string or a vector event."
  (if (stringp key) (kbd key) key))

(defun my/muhenkan-key->kbd (key)
  "Return KEY as a value acceptable to `define-key'."
  (my/key->kbd key))

(defun my/define-keys (keymap keys command)
  "Bind every key in KEYS in KEYMAP to COMMAND."
  (dolist (key keys)
    (define-key keymap (my/key->kbd key) command)))

(defun my/define-muhenkan-keys (keymap command)
  "Bind every muhenkan-like key in KEYMAP to COMMAND.
This helper keeps all event-name variants in one place so prompt maps,
minibuffer maps, and isearch can be updated consistently."
  (my/define-keys keymap my/muhenkan-keys command))

(defun my/define-henkan-keys (keymap command)
  "Bind every henkan-like key in KEYMAP to COMMAND."
  (my/define-keys keymap my/henkan-keys command))

(defun my/ensure-mozc-loaded ()
  "Load Mozc if it is not already loaded."
  (or (featurep 'mozc)
      (condition-case err
          (require 'mozc nil t)
        (error
         (message "Mozc load failed: %s" (error-message-string err))
         nil))))

(defun my/isearch-ignore-muhenkan ()
  "Ignore muhenkan-like keys during isearch, but keep the prompt visible."
  (interactive)
  (when (bound-and-true-p isearch-mode)
    (isearch-update)))

;; These minibuffer-local maps cover normal prompts, completion prompts,
;; and inactive minibuffer states.  We explicitly bind muhenkan-like keys
;; to `ignore' here so they do not trigger accidental quit/help behavior.
(dolist (map-symbol '(minibuffer-local-map
                      minibuffer-local-ns-map
                      minibuffer-local-completion-map
                      minibuffer-local-must-match-map
                      minibuffer-local-isearch-map
                      minibuffer-inactive-mode-map))
  (when (boundp map-symbol)
    (my/define-muhenkan-keys (symbol-value map-symbol) #'ignore)))

;; isearch is special: a raw `ignore' can make the echo-area prompt disappear
;; while the search session itself is still alive.  Update the prompt instead.
(with-eval-after-load 'isearch
  (my/define-muhenkan-keys isearch-mode-map #'my/isearch-ignore-muhenkan))

;; `save-some-buffers' などの問い合わせは `map-y-or-n-p' / `query-replace-map'
;; を使ってキーを直接読むため、ミニバッファ map の `ignore' は効かない。
;; ここでも <muhenkan> 系キーを無害化して、`Type C-h for help.' ノイズを防ぐ。
(when (boundp 'query-replace-map)
  (my/define-muhenkan-keys query-replace-map #'ignore))

;; `y-or-n-p' 系の確認でも <muhenkan> を無害化する。
(when (boundp 'y-or-n-p-map)
  (my/define-muhenkan-keys y-or-n-p-map #'ignore))

;; `y-or-n-p-use-read-key' が non-nil の場合、`y-or-n-p' は
;; `query-replace-map' から得た `ignore' を実行せず、不正回答として扱う。
;; `y-or-n-p' が `read-key' を呼んでいる間だけ <muhenkan> 系イベントを
;; 手前で読み捨て、元の質問をそのまま表示して次の入力を待つ。
(defvar my/y-or-n-p-reading-via-read-key nil
  "Non-nil while `y-or-n-p' is reading its answer with `read-key'.")

(defun my/muhenkan-event-p (event)
  "Return non-nil when EVENT is one of `my/muhenkan-keys'."
  (let ((event-type (event-basic-type event))
        matched)
    (dolist (key my/muhenkan-keys matched)
      (let ((key-vector (my/key->kbd key)))
        (when (eq event-type (event-basic-type (aref key-vector 0)))
          (setq matched t))))))

(defun my/y-or-n-p-mark-read-key (original-function &rest args)
  "Call ORIGINAL-FUNCTION with ARGS while marking its `read-key' input."
  (let ((my/y-or-n-p-reading-via-read-key y-or-n-p-use-read-key))
    (apply original-function args)))

(defun my/read-key-ignore-muhenkan-for-y-or-n-p
    (original-function &rest args)
  "Call ORIGINAL-FUNCTION with ARGS, silently skipping muhenkan events.
The filtering is active only while `y-or-n-p' uses `read-key'."
  (let (event)
    (while (progn
             (setq event (apply original-function args))
             (and my/y-or-n-p-reading-via-read-key
                  (my/muhenkan-event-p event))))
    event))

(advice-add 'y-or-n-p :around #'my/y-or-n-p-mark-read-key)
(advice-add 'read-key :around #'my/read-key-ignore-muhenkan-for-y-or-n-p)

;;; ------------------------------------------------------------
;; muhenkanキーでMozcを抜ける際に、現在の入力を確定する
(defun my-confirm-and-deactivate-input-method ()
  "Confirm the current input and deactivate the input method."
  (interactive)
  ;; Mozcがアクティブだったら入力中の文字を確定
  (when (and (boundp 'mozc-mode) mozc-mode (mozc-input-pending-p))
    (let ((enter-key-event 13))
      (mozc-handle-event enter-key-event)))
  ;; 入力メソッドを無効化
  (deactivate-input-method))

(defun my/deactivate-input-method-command ()
  "Confirm mozc preedit first, then force turn off input method and mozc-mode."
  (interactive)
  ;; 未確定文字があれば、まず確定してから OFF にする。
  (when (and (bound-and-true-p mozc-mode)
             (mozc-input-pending-p))
    (ignore-errors (mozc-handle-event 13)))
  (ignore-errors (deactivate-input-method))
  (when (bound-and-true-p mozc-mode)
    (ignore-errors (mozc-mode -1)))
  ;; Fallback: keep state consistent even if deactivate path failed.
  (when current-input-method
    (setq current-input-method nil
          current-input-method-title nil
          input-method-function nil
          describe-current-input-method-function nil)
    (force-mode-line-update)))

(defun my/muhenkan-command ()
  "Handle muhenkan key safely for normal buffers and minibuffer prompts."
  (interactive)
  (unless (or (minibufferp)
              (active-minibuffer-window))
    (my/deactivate-input-method-command)))

(defun my/activate-mozc-input-method-command ()
  "Enable Mozc input method reliably."
  (interactive)
  (if (not (my/ensure-mozc-loaded))
      (message "Mozc is not available: cannot load `mozc'")
    (when default-input-method
      (activate-input-method default-input-method)
      ;; `activate-input-method' alone sometimes leaves Mozc half-enabled.
      (when (and (equal current-input-method default-input-method)
                 (null input-method-function))
        (setq current-input-method nil
              current-input-method-title nil
              describe-current-input-method-function nil)
        (activate-input-method default-input-method))
      (when (and (equal current-input-method default-input-method)
                 (boundp 'mozc-mode)
                 (not mozc-mode))
        (ignore-errors (mozc-mode 1))))))

;; 未変換の入力文字があるかどうか確認
(defun mozc-input-pending-p ()
  "Check if Mozc has pending input in the preedit session."
  (and (boundp 'mozc-preedit-in-session-flag) mozc-preedit-in-session-flag))

;; Mozcロード後にキーバインドを設定
(with-eval-after-load 'mozc
  ;; Avoid candidate overlays overlapping the buffer text on PGTK frames.
  (setq mozc-candidate-style 'echo-area)
  (my/define-muhenkan-keys mozc-mode-map #'my/muhenkan-command)
  ;; Keep default mouse selection behavior even when mozc-mode keymap is active.
  (define-key mozc-mode-map [down-mouse-1] #'mouse-drag-region)
  (define-key mozc-mode-map [drag-mouse-1] #'mouse-set-region)
  (define-key mozc-mode-map [mouse-1] #'mouse-set-point)
  (define-key mozc-mode-map [double-down-mouse-1] #'mouse-drag-region)
  (define-key mozc-mode-map [double-mouse-1] #'mouse-set-point)
  (define-key mozc-mode-map [triple-down-mouse-1] #'mouse-drag-region)
  (define-key mozc-mode-map [triple-mouse-1] #'mouse-set-point))
(with-eval-after-load 'anything
  (my/define-muhenkan-keys anything-map #'my/muhenkan-command))

;; グローバルキーバインドも設定
(my/define-muhenkan-keys global-map #'my/muhenkan-command)

;; ミニバッファではmozcをオフに
;; (defun my-confirm-and-deactivate-input-method-on-minibuffer ()
;;   "Automatically confirm and deactivate Mozc when entering the minibuffer."
;;   (when (and (boundp 'mozc-mode) mozc-mode)
;;     (my-confirm-and-deactivate-input-method)))
;; (add-hook 'minibuffer-setup-hook 'my-confirm-and-deactivate-input-method-on-minibuffer)

;;; ------------------------------------------------------------
;; henkan系キーでMozcを起こす
(my/define-henkan-keys global-map #'my/activate-mozc-input-method-command)

;;; ------------------------------------------------------------
;; mozc-modeでもdelete-selection-modeを機能させる
(defun my-mozc-handle-event (orig-fun &rest args)
  "Make `delete-selection-mode` work in mozc-mode.  ORIG-FUN, ARGS."
  (let* ((event (nth 0 args))
         (event-type (and event (event-basic-type event))))
    (if (and (not (bound-and-true-p multiple-cursors-mode))
             (use-region-p)
             event
             (not (or (member event-type '(left right up down henkan hiragana hiragana-katakana
                                                 kana higagana
                                                 muhenkan wheel-up wheel-down escape))
                      (member 'shift (event-modifiers event))
                      (member 'super (event-modifiers event))
                      (member 'meta (event-modifiers event))
                      (member 'control (event-modifiers event))
                      (mouse-event-p event))))
        (delete-region (region-beginning) (region-end)))
    (apply orig-fun args)))

(with-eval-after-load 'mozc
  (advice-add 'mozc-handle-event :around #'my-mozc-handle-event))

(defun my-delete-selection-before-yank (&rest _args)
  "Deactivate the selection before yank."
  (if (use-region-p)
      (delete-region (region-beginning) (region-end))))

(advice-add 'yank :before #'my-delete-selection-before-yank)

(defun my/mozc-use-emacs-input-method (&optional frame)
  "Use Emacs Mozc instead of GTK input handling on PGTK FRAME.
GTK sees keys before Emacs remaps Control/Super, so its Mozc cannot interpret
the same control keys as Emacs.  Leave other display backends untouched."
  (when (featurep 'mozc)
    (with-selected-frame (or frame (selected-frame))
      (when (and (eq window-system 'pgtk)
                 (fboundp 'pgtk-use-im-context))
        (setq pgtk-use-im-context-on-new-connection nil)
        (pgtk-use-im-context nil)))))

;; Startup should not abort before the key bindings above are installed.
;; Also handle PGTK frames created later by an Emacs daemon.
(when (my/ensure-mozc-loaded)
  (add-hook 'after-make-frame-functions #'my/mozc-use-emacs-input-method)
  (my/mozc-use-emacs-input-method))

;;; ------------------------------------------------------------
;;; provides

(with-eval-after-load 'multiple-cursors
  (with-eval-after-load 'mozc
    (require 'mozc-multiple-cursors)))

(provide 'mozc.init)

;;; mozc.init.el ends here
