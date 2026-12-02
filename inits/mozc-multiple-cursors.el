;;; mozc-multiple-cursors.el --- Share committed Mozc text -*- lexical-binding: t; -*-

(require 'mozc)
(require 'multiple-cursors)

(defvar my/mozc-mc--handling-event nil)
(defvar my/mozc-mc--committed-text nil)
(defvar my/mozc-mc--preserve-selection nil)
(defvar my/mozc-mc--commit-error nil)

(defun my/mozc-mc--replace-selection ()
  "Insert the committed text at the current cursor, replacing its selection."
  (interactive)
  (condition-case err
      (progn
        (when (use-region-p)
          (delete-region (region-beginning) (region-end)))
        (deactivate-mark)
        (insert my/mozc-mc--committed-text))
    (error
     ;; MC normally swallows fake-cursor errors.  Let the outer transaction
     ;; detect them and roll back the entire commit.
     (setq my/mozc-mc--commit-error err)
     (signal (car err) (cdr err)))))

(defun my/mozc-mc--send-key (original &rest args)
  "Distribute a Mozc result once, before rendering any new preedit."
  (let* ((output (apply original args))
         (result (mozc-protobuf-get output 'result)))
    (when (and my/mozc-mc--handling-event
               (mozc-protobuf-get output 'consumed)
               (not result))
      (setq my/mozc-mc--preserve-selection t))
    (if (and my/mozc-mc--handling-event
             (mozc-protobuf-get output 'consumed)
             (eq (mozc-protobuf-get result 'type) 'string)
             (stringp (mozc-protobuf-get result 'value)))
        (progn
          ;; Remove temporary (non-undoable) text before recording edits.
          (mozc-clean-up-changes-on-buffer)
          (let ((my/mozc-mc--committed-text (mozc-protobuf-get result 'value))
                (my/mozc-mc--commit-error nil))
            (undo-boundary)
            (condition-case err
                (atomic-change-group
                  (mc/execute-command-for-all-cursors #'my/mozc-mc--replace-selection)
                  (when my/mozc-mc--commit-error
                    (signal (car my/mozc-mc--commit-error)
                            (cdr my/mozc-mc--commit-error))))
              (error
               ;; Cursor overlays may have been updated before rollback.
               (multiple-cursors-mode -1)
               (mozc-clean-up-session)
               (signal (car err) (cdr err))))
            (undo-boundary))
          ;; Mozc must not insert the same result again at the real cursor.
          (assq-delete-all 'result (copy-sequence output)))
      output)))

(defun my/mozc-mc--handle-event (original &rest args)
  "Run the conversion session only at the real cursor."
  (cond
   ((not multiple-cursors-mode) (apply original args))
   (mc--executing-command-for-fake-cursor nil)
   (t
    (let ((my/mozc-mc--handling-event t)
          (my/mozc-mc--preserve-selection nil))
      (prog1 (apply original args)
        ;; The temporary preedit placeholder must not deactivate the selection.
        (when my/mozc-mc--preserve-selection
          (setq deactivate-mark nil)))))))

(defun my/mozc-mc--fallback (original &rest args)
  "Let the ordinary command, rather than Mozc, be replayed at fake cursors."
  (when (and my/mozc-mc--handling-event
             (use-region-p)
             (characterp (car args))
             (let ((mozc-mode nil))
               (eq (key-binding (vector (car args))) 'self-insert-command)))
    (delete-region (region-beginning) (region-end))
    (deactivate-mark))
  (prog1 (apply original args)
    (when my/mozc-mc--handling-event
      (setq mc--this-command this-command))))

;; The default once-list takes precedence even over saved run-for-all choices.
(dolist (command '(mozc-handle-event
                   my-confirm-and-deactivate-input-method
                   my/activate-mozc-input-method-command
                   my/deactivate-input-method-command
                   my/muhenkan-command
                   activate-input-method deactivate-input-method toggle-input-method))
  (add-to-list 'mc--default-cmds-to-run-once command))

(advice-add 'mozc-handle-event :around #'my/mozc-mc--handle-event)
(advice-add 'mozc-send-key-event :around #'my/mozc-mc--send-key)
(advice-add 'mozc-fall-back-on-default-binding :around #'my/mozc-mc--fallback)

(provide 'mozc-multiple-cursors)
;;; mozc-multiple-cursors.el ends here
