;;; early-init.el -*- lexical-binding: t; -*-
(eval-and-compile
  (setq package-enable-at-startup nil
        ;; package-install-upgrade-built-in t
    package-user-dir (locate-user-emacs-file (format "elpa.%d" emacs-major-version))))

(setq native-comp-jit-compilation nil
      native-comp-enable-subr-trampolines nil
      package-native-compile nil
      native-comp-async-report-warnings-errors nil)

(setq tool-bar-mode nil
      menu-bar-mode nil
      scroll-bar-mode nil
      frame-inhibit-implied-resize t
      default-frame-alist '((vertical-scroll-bars . nil)
                            (tool-bar-lines . 0)
                            (menu-bar-lines . 0)
                            (fullscreen . nil)))
(setenv "LSP_USE_PLISTS" "true")

;; Compatibility shim for packages (e.g. age) using Emacs 31's
;; `custom-initialize-after-file-load' on Emacs < 31.
(unless (fboundp 'custom-initialize-after-file-load)
  (defun custom-initialize-after-file-load (symbol value)
    "Delay initialization of SYMBOL to VALUE until after the current file loads."
    (if (not load-file-name)
        (custom-initialize-set symbol value)
      (let ((thisfile load-file-name)
            f)
        (setq f (lambda (file)
                  (when (equal file thisfile)
                    (remove-hook 'after-load-functions f)
                    (custom-initialize-set symbol value))))
        (add-hook 'after-load-functions f)))))
