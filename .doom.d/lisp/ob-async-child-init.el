;;; ob-async-child-init.el --- environment for bare ob-async children -*- lexical-binding: t; -*-
;;; Commentary:
;; Loaded by every ob-async child via `async-child-init' (see
;; `async--emacs-program-args') BEFORE the block lambda runs.  The child is
;; a plain -Q emacs: no doom runtime, and its copied load-path cannot
;; reliably resolve every straight package directory.  Re-running
;; `org-babel-do-load-languages' with the full injected alist there aborts
;; on the first missing ob-<lang> package (ob-graphql, ob-ffuf are
;; referenced in the babel alist but not installed) and kills the whole
;; block before any backend loads.  The async blocks in tasks.org are sh;
;; give the child the shell backend and make the bulk load best-effort in
;; children only -- the parent keeps strict loading.
;;; Code:
(require 'ob-shell)

(advice-add 'org-babel-do-load-languages :around
            (lambda (orig sym val)
              (ignore-errors (funcall orig sym val))))

(provide 'ob-async-child-init)
;;; ob-async-child-init.el ends here
