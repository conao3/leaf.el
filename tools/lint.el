;;; lint.el --- Batch lint for leaf -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Check leaf.el with package-lint and checkdoc.

;;; Code:

(require 'checkdoc)
(require 'cl-lib)
(require 'package-lint)

(defconst leaf-lint--known-package-diagnostics
  '(;; The macro emits these calls only when a config uses the keyword.
    "You should depend on (emacs \"24.4\") or the nadvice package if you need `advice-add'."
    "You should depend on (emacs \"24.4\") or the nadvice package if you need `advice-remove'."
    "You should depend on (emacs \"29.1\") if you need `package-vc-install'."
    ;; The generalized variable expander already checks the Emacs version.
    "You should depend on (emacs \"24.3\") if you need `gv-define-expander'."
    "You should depend on (emacs \"24.3\") if you need `gv-letplace'."
    "You should depend on (emacs \"24.3\") if you need `macroexp-let2'."
    "You should depend on (emacs \"24.3\") if you need `macroexp-let2'."
    ;; This compatibility alias is installed only where mapcan is absent.
    "Aliases should start with the package's prefix \"leaf\"."))

(let ((known (copy-sequence leaf-lint--known-package-diagnostics))
      (text-quoting-style 'grave)
      (failed nil))
  (with-temp-buffer
    (insert-file-contents "leaf.el" t)
    (emacs-lisp-mode)
    (pcase-dolist (`(,line ,column ,level ,diagnostic) (package-lint-buffer))
      (let ((expected (member diagnostic known)))
        (message "leaf.el:%d:%d: %s: %s" line column
                 (if expected "compatibility note" level) diagnostic)
        (if expected
            (setq known (cl-delete diagnostic known :test #'equal :count 1))
          (when (eq level 'error)
            (setq failed t))))))
  (let ((report (symbol-function 'checkdoc-error)))
    (cl-letf (((symbol-function 'checkdoc-error)
               (lambda (point diagnostic)
                 (setq failed t)
                 (funcall report point diagnostic))))
      (checkdoc-file "leaf.el")))
  (kill-emacs (if failed 1 0)))

;;; lint.el ends here
