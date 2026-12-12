;;; early-init.el --- Isolate installed packages by Emacs version -*- lexical-binding: t; -*-

;; Set these before Emacs activates packages or loads Quickstart data.
(setq package-user-dir
      (expand-file-name (concat "elpa-" emacs-version) user-emacs-directory)
      package-quickstart-file
      (expand-file-name "package-quickstart.el" package-user-dir))
