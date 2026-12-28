;;; anything-startup-test.el --- Package activation and launcher tests -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(defconst my/anything-startup-root
  (file-name-directory (directory-file-name
                        (file-name-directory (or load-file-name buffer-file-name)))))
(setq user-emacs-directory my/anything-startup-root
      load-prefer-newer t)
(defun my/anything-startup-require (original feature &rest args)
  (cond ((memq feature '(cl cl-compat))
         (error "Unexpected obsolete dependency: %s" feature))
        (t (apply original feature args))))
(advice-add 'require :around #'my/anything-startup-require)
(require 'package)
(package-initialize)
(add-to-list 'load-path "/usr/share/emacs/site-lisp/global")
(add-to-list 'load-path (expand-file-name "inits" my/anything-startup-root))
(require 'search-center)
(require 'anything.init)
;; Never save history into the regular profile from tests.
(remove-hook 'kill-emacs-hook #'anything-c-adaptive-save-history)

(ert-deftest anything-startup-vendor-overrides-elpa ()
  (should (string-prefix-p (expand-file-name "vendor/anything/" my/anything-startup-root)
                           (symbol-file 'anything)))
  (should my/anything-available)
  (should my/foeb-available)
  (should (featurep 'anything-gtags))
  (should-not (featurep 'cl)))

(ert-deftest anything-startup-launcher-and-keybindings ()
  (should (equal my/anything-sources
                 '(anything-c-source-my-connected-tramp-dired-buffer
                   foeb/anything-c-source-buffers
                   anything-c-source-my-dired-buffer
                   anything-c-source-bookmarks
                   anything-c-source-my-hosts
                   anything-c-source-my-ftp-hosts
                   anything-c-source-recentf
                   anything-c-source-search-center-presets
                   anything-c-source-coding-system)))
  (dolist (key '("C-;" "M-s-<left>" "M-s-<right>"))
    (should (eq (key-binding (kbd key)) 'my-anything-launcher)))
  (dolist (binding '(("<tab>" . anything-select-action)
                     ("C-;" . anything-keyboard-quit)
                     ("C-d" . foeb/anything-execute-persistent-kill)
                     ("s-w" . foeb/anything-execute-persistent-kill)))
    (should (eq (lookup-key anything-map (kbd (car binding))) (cdr binding))))
  (cl-letf (((symbol-function 'anything-other-buffer)
             (lambda (sources buffer)
               (should (equal sources my/anything-sources))
               (should (equal buffer "*my-anything-launcher*"))
               'opened)))
    (should (eq (my-anything-launcher) 'opened))))

(ert-deftest anything-startup-connected-tramp-dired-candidates ()
  (require 'tramp)
  (let* ((paths '("/ssh:example:/new/" "/ssh:offline:/dir/"
                  "/ssh:example:/old/" "/tmp/"))
         (buffers (mapcar (lambda (_) (generate-new-buffer "dired-test")) paths))
         (process (make-pipe-process :name "anything-tramp-test" :noquery t)))
    (unwind-protect
        (progn
          (cl-mapc (lambda (buffer path)
                     (with-current-buffer buffer
                       (setq major-mode 'dired-mode
                             default-directory path)))
                   buffers paths)
          (cl-letf (((symbol-function 'buffer-list) (lambda (&rest _) buffers))
                    ((symbol-function 'tramp-get-connection-process)
                     (lambda (connection)
                       (when (equal (tramp-file-name-host connection) "example")
                         process)))
                    ((symbol-function 'tramp-get-connection-property)
                     (lambda (key property &optional _)
                       (and (eq key process) (equal property "connected")))))
            (should (equal (my/anything-dired-candidates t)
                           (list (cons (nth 0 paths) (nth 0 buffers))
                                 (cons (nth 2 paths) (nth 2 buffers)))))
            (should (equal (my/anything-dired-candidates)
                           (list (cons (nth 1 paths) (nth 1 buffers))
                                 (cons (nth 3 paths) (nth 3 buffers)))))
            (delete-process process)
            (should-not (my/anything-dired-candidates t))
            (should (equal (my/anything-dired-candidates)
                           (cl-mapcar #'cons paths buffers)))))
      (when (process-live-p process)
        (delete-process process))
      (mapc #'kill-buffer buffers))))

(ert-deftest anything-startup-connected-tramp-home-candidates ()
  (require 'tramp)
  (let* ((directory "/ssh:example:/work/")
         (home "/scp:user@other:~/")
         (buffer (generate-new-buffer "dired-test"))
         (connections (mapcar #'tramp-dissect-file-name
                              '("/ssh:example:" "/scp:user@other:" "/ssh:offline:"))))
    (unwind-protect
        (cl-letf (((symbol-function 'my/anything-dired-candidates)
                   (lambda (_) (list (cons directory buffer))))
                  ((symbol-function 'tramp-list-connections)
                   (lambda () connections))
                  ((symbol-function 'my/anything-tramp-connected-p)
                   (lambda (connection) (memq connection (butlast connections))))
                  ((symbol-function 'dired) #'identity)
                  ((symbol-function 'switch-to-buffer) #'identity))
          (should (equal (my/anything-connected-tramp-dired-candidates)
                         (list (cons directory buffer)
                               (cons (concat home "  [Open Dired]") home))))
          (should (equal (my/anything-open-connected-tramp-dired home) home))
          (should (eq (my/anything-open-connected-tramp-dired buffer) buffer)))
      (kill-buffer buffer))))

(ert-deftest anything-startup-local-candidate-sources ()
  ;; Exercise local sources without reading real SSH/FTP files or connecting.
  (cl-letf (((symbol-function 'insert-file-contents)
             (lambda (file &rest _)
               (insert (if (string-match-p "ssh" file)
                           "Host example\n  HostName example.invalid\nHost *\n"
                         "Alias Example\nPath /ftp:example.invalid:/\nPassword dummy\n")))))
    (let ((tramp-default-method "ssh"))
      (should (equal (anything-c-source-my-hosts-candidates) '("/ssh:example:"))))
    (should (equal (anything-c-source-my-ftp-hosts-candidates)
                   '("Example  /ftp:example.invalid:/  dummy"))))
  (should (equal (funcall (cdr (assq 'candidates anything-c-source-coding-system)))
                 '("set UTF-8" "set EUC-JP" "set Shift-JIS" "set ISO-2022-JP"
                   "set LF" "set CR" "set CR+LF")))
  (should (equal (funcall (cdr (assq 'candidates anything-c-source-search-center-presets)))
                 (sc/preset-names))))
