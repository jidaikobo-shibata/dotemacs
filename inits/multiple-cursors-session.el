;;; multiple-cursors-session.el --- Safe multiple-cursors session lifecycle -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'multiple-cursors)

(defun my/mc--cursor-has-selection-p (cursor)
  "Return non-nil if fake CURSOR has a nonempty active selection."
  (let ((point (overlay-get cursor 'point))
        (mark (overlay-get cursor 'mark)))
    (and (overlay-get cursor 'mark-active)
         (markerp point) (marker-position point)
         (markerp mark) (marker-position mark)
         (/= (marker-position point) (marker-position mark)))))

(defun my/mc--clear-selection ()
  "Deactivate the current cursor's selection without ending the session."
  (interactive)
  (deactivate-mark t)
  (setq mark-active nil))

(defun my/mc--keyboard-quit (original &rest args)
  "Decide whether to clear selections or quit once for the entire session."
  (cond
   ;; Do not allow an individual fake cursor to end the whole session.
   (mc--executing-command-for-fake-cursor
    (my/mc--clear-selection))
   ((not multiple-cursors-mode)
    (apply original args))
   ((or (use-region-p)
        (cl-some #'my/mc--cursor-has-selection-p (mc/all-fake-cursors)))
    (mc/execute-command-for-all-cursors #'my/mc--clear-selection))
   (t
    (mc/disable-multiple-cursors-mode))))

(defun my/mc--remove-orphans ()
  "Remove only multiple-cursors overlays when no session is active."
  (unless (or multiple-cursors-mode mc--executing-command-for-fake-cursor)
    (save-restriction
      (widen)
      (dolist (overlay (overlays-in (point-min) (point-max)))
        (when (memq (overlay-get overlay 'type)
                    '(fake-cursor original-cursor additional-region))
          (when (eq overlay mc--stored-state-for-undo)
            (setq mc--stored-state-for-undo nil))
          (let ((region (overlay-get overlay 'region-overlay)))
            (when (overlayp region)
              (delete-overlay region)))
          (dolist (property '(point mark))
            (let ((marker (overlay-get overlay property)))
              (when (markerp marker)
                (set-marker marker nil))))
          (delete-overlay overlay))))))

(defun my/mc--cleanup-after-replay (original &rest args)
  "Clean up residual overlays if replay unexpectedly ends the session."
  (let ((was-active multiple-cursors-mode))
    (unwind-protect
        (apply original args)
      (when was-active
        (my/mc--remove-orphans)))))

(defun my/mc--clean-session-entry (original &rest args)
  "Remove stale overlays before starting a new cursor selection.
Also clean up an interrupted initial selection that never enabled the mode."
  (if multiple-cursors-mode
      (apply original args)
    (my/mc--remove-orphans)
    (unwind-protect
        (apply original args)
      (my/mc--remove-orphans))))

;; Override even an old saved preference to repeat this command at every cursor.
(add-to-list 'mc--default-cmds-to-run-once 'mc/keyboard-quit)
(advice-add 'mc/keyboard-quit :around #'my/mc--keyboard-quit)
(advice-add 'mc/execute-command-for-all-fake-cursors :around #'my/mc--cleanup-after-replay)
(add-hook 'multiple-cursors-mode-disabled-hook #'my/mc--remove-orphans)

(dolist (command '(mc/mark-next-like-this
                   mc/mark-previous-like-this
                   mc/mark-all-like-this
                   mc/mark-next-lines
                   mc/mark-previous-lines
                   mc/mark-all-in-region
                   mc/mark-all-in-region-regexp
                   mc/edit-lines))
  (advice-add command :around #'my/mc--clean-session-entry))

(provide 'multiple-cursors-session)
;;; multiple-cursors-session.el ends here
