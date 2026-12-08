;;; ob-async-child-init.el --- environment for bare ob-async children -*- lexical-binding: t; -*-
;;; Commentary:
;; Loaded by every ob-async child via `async-child-init' (see
;; `async--emacs-program-args') BEFORE the block lambda runs.  The child is
;; a plain -Q emacs: no doom runtime, and its copied load-path cannot
;; reliably resolve every straight package directory.  ob-async re-runs
;; `org-babel-do-load-languages' with the full injected alist there, and
;; upstream aborts the whole loop on the first missing ob-<lang> backend,
;; killing the block before any later language loads.  Live sessions also
;; accumulate junk alist entries: on 2026-12-08 every async block died in
;; the async-when-done sentinel because the child tried to require
;; `ob-prolo' from a literal (prolo . t) entry.  Give the child the shell
;; backend immediately, then make the bulk load per-language best-effort
;; in children only: one dead entry must not starve the languages after
;; it.  The parent keeps strict loading.
;;; Code:
(require 'cl-lib)
(require 'ob-shell)

(defvar org-babel-load-languages)

(defun ob-async-child-init--do-load-languages (sym value)
  "Child-tolerant replacement for `org-babel-do-load-languages'.
Mirror the upstream loader, but require every requested ob-<lang>
backend independently so that a missing or misspelled entry can
neither abort the remaining languages nor kill the block."
  (set-default-toplevel-value sym value)
  (dolist (pair org-babel-load-languages)
    (condition-case err
        (let ((active (cdr pair)) (lang (symbol-name (car pair))))
          (if active
              (require (intern (concat "ob-" lang)))
            (fmakunbound (intern (concat "org-babel-execute:" lang)))
            (fmakunbound (intern (concat "org-babel-expand-body:" lang)))))
      (error
       (lwarn 'ob-async-child-init :warning
              "skipping babel language entry %S: %s" pair
              (error-message-string err))))))

(advice-add 'org-babel-do-load-languages :override
            #'ob-async-child-init--do-load-languages)

(provide 'ob-async-child-init)
;;; ob-async-child-init.el ends here
