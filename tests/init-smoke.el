;;; init-smoke.el --- Check startup configuration -*- lexical-binding: t; -*-

;; Run from the repository with:
;;   emacs --batch --debug-init -l early-init.el -l init.el -l tests/init-smoke.el
;; For the OSC 52 check, start Emacs from a foot or xterm terminal with:
;;   emacs -nw --debug-init -l tests/init-smoke.el

(when init-file-had-error
  (error "Emacs reported an init error"))

(unless (and (equal (expand-file-name package-user-dir)
                    (expand-file-name (concat "elpa-" emacs-version)
                                      user-emacs-directory))
             (equal package-quickstart-file
                    (expand-file-name "package-quickstart.el" package-user-dir)))
  (error "Package and Quickstart data are not isolated by Emacs version"))

(unless (bound-and-true-p projectile-mode)
  (error "Projectile mode is not enabled"))

(dolist (key '("s-p" "C-c p"))
  (unless (eq (lookup-key projectile-mode-map (kbd key)) 'projectile-command-map)
    (error "Projectile command map is not bound to %s" key)))

(dolist (package '(ai-code ai-code-interface claude-code))
  (when (memq package package-selected-packages)
    (error "Removed package %s is still selected" package)))

(when (featurep 'ai-code)
  (error "AI Code was loaded at startup"))

(when (and (not noninteractive)
           (string-match-p "\\`\\(?:foot\\|xterm\\)\\(?:-\\|\\'\\)"
                           (or (tty-type) "")))
  (unless (terminal-parameter nil 'xterm--set-selection)
    (error "OSC 52 clipboard writes are not enabled")))

(message "Init smoke check passed")
