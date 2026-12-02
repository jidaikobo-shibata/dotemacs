;;; multiple-cursors-display.el --- Non-shifting fake cursors -*- lexical-binding: t; -*-

(require 'multiple-cursors)

(defcustom my/mc-compact-bar-cursors t
  "Display graphical fake bar cursors without a full character of padding."
  :type 'boolean
  :group 'multiple-cursors)

(defun my/mc--thin-bar ()
  "Return a one-pixel bar for positions that cannot be composed."
  (propertize " "
              'display '(space :width (1))
              'face (list :box (list :line-width '(-1 . 0)
                                     :color (face-background 'cursor nil t)))))

(defun my/mc--composed-bar (pos)
  "Return a same-width composition of the character at POS and a left bar.
Return nil if replacing the display would interfere with special text."
  (let ((char (char-after pos)))
    (when (and char
               (> (char-width char) 0)
               (not (memq char '(?\t ?\n ?\r)))
               (not (get-char-property pos 'display))
               (not (find-composition pos))
               (char-displayable-p char)
               (not (invisible-p pos))
               (char-displayable-p #x258f))
      (let* ((original (buffer-substring pos (1+ pos)))
             ;; Left-edge block, aligned to the original glyph's baseline.
             (composed (compose-string (copy-sequence original)
                                       nil nil (vector char '(Bl . Bl) #x258f)))
             (width (string-pixel-width original)))
        (when (and (> width 0)
                   (= width (string-pixel-width composed)))
          composed)))))

(defun my/mc--invalidate-composed-bar (overlay after &rest _)
  "Drop cached glyph display before text covered by OVERLAY changes."
  (unless after
    (overlay-put overlay 'display nil)
    (overlay-put overlay 'before-string (my/mc--thin-bar))))

(defun my/mc--compact-bar-overlay (original pos)
  "Use a compact graphical bar instead of ORIGINAL's full-width vertical bar."
  (let ((overlay (funcall original pos)))
    (when (and my/mc-compact-bar-cursors
               (display-graphic-p)
               mc/match-cursor-style
               (mc/cursor-is-bar))
      (let ((composed (my/mc--composed-bar pos)))
        (if composed
            (progn
              (overlay-put overlay 'before-string nil)
              (overlay-put overlay 'display composed)
              (overlay-put overlay 'modification-hooks '(my/mc--invalidate-composed-bar))
              (overlay-put overlay 'insert-in-front-hooks '(my/mc--invalidate-composed-bar))
              (overlay-put overlay 'insert-behind-hooks '(my/mc--invalidate-composed-bar)))
          (overlay-put overlay 'before-string (my/mc--thin-bar)))))
    overlay))

(advice-add 'mc/make-cursor-overlay-inline :around #'my/mc--compact-bar-overlay)
(advice-add 'mc/make-cursor-overlay-at-eol :around #'my/mc--compact-bar-overlay)

(provide 'multiple-cursors-display)
;;; multiple-cursors-display.el ends here
