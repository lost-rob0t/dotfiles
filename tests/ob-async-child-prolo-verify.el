;;; ob-async-child-prolo-verify.el --- polluted-alist child regression -*- lexical-binding: t; -*-
;;; Commentary:
;; Regression harness for the 2026-12-08 incident: the live session's
;; org-babel-load-languages accumulated junk entries (a literal `prolo',
;; plus p/pr/pro/prol/text), and ob-async serializes the parent alist
;; into the bare -Q child verbatim.  The child then tried
;; (require 'ob-prolo), the do-load-languages loop aborted, and the block
;; died as "Cannot open load file: ob-prolo" in the async-when-done
;; sentinel.  Languages listed after a dead entry must not starve either.
;;
;; Leg A runs a REAL ob-async child for the tasks.org case (sh block).
;; Leg B simulates the bare -Q child environment directly and requires
;; that every language in the polluted alist whose backend exists keeps a
;; callable org-babel-execute:<lang>, whatever junk precedes it.
;;; Code:
(let ((build "~/.config/emacs/.local/straight/build-31.1"))
  (setq load-path
        (append (directory-files (expand-file-name build) t directory-files-no-dot-files-regexp)
                load-path)))
(require 'ob-async)
(require 'ob-shell)
(setq org-confirm-babel-evaluate nil)
(setq async-child-init
      (expand-file-name ".doom.d/lisp/ob-async-child-init.el"
                        (file-name-as-directory
                         (locate-dominating-file default-directory ".git"))))
(setq org-babel-python-command "python3")
;; a fresh doom session starts clean; every backend loads
(setq org-babel-load-languages '((emacs-lisp . t) (shell . t) (python . t)))
(org-babel-do-load-languages 'org-babel-load-languages org-babel-load-languages)
;; then the session accumulates junk exactly like the live session
;; reported on 2026-12-08.  ob-async serializes THIS alist into every
;; child, while the parent keeps its already-loaded backends.
(setq org-babel-load-languages
      (list '(shell . t) '(prolo . t) '(prol . t) '(pro . t) '(pr . t) '(p . t)
            '(text . t) '(python . t) '(prolog . t) '(emacs-lisp . t)
            '(http . t) '(nim . t) '(makefile . t) '(c . t) '(lisp . t)))
;; ---- Leg A: real ob-async child, the exact tasks.org sh case ----
(find-file "/tmp/opencode/ob-async-prolo-verify.org")
(insert "#+Name: verify-shell\n#+begin_src sh :async :results output\necho hi-from-async-child\n#+end_src\n")
(org-mode)
(goto-char (point-min))
(re-search-forward "verify-shell")
(beginning-of-line)
(org-babel-execute-src-block)
(sleep-for 15)
(princ (if (string-match-p "hi-from-async-child" (buffer-string))
           "leg-a-real-sh-child: OK\n" "leg-a-real-sh-child: FAILED\n"))
;; ---- Leg B: bare -Q child simulation with the polluted alist ----
(let* ((child-init async-child-init)
       (alist-expression
        (prin1-to-string
         (list 'quote (append (copy-sequence org-babel-load-languages)
                              '((C . t))))))
       (child-command
        (list "emacs" "-Q" "-batch"
              "--eval" (prin1-to-string
                        (list 'setq 'load-path
                              (list 'quote (seq-filter #'stringp load-path))))
              "-l" child-init
              "--eval" (concat "(org-babel-do-load-languages "
                               "'org-babel-load-languages "
                               alist-expression ")")
              "--eval" (concat "(princ (format \"child-advice: %s\\n\" "
                               "(if (ignore-errors (advice-member-p "
                               "#'ob-async-child-init--do-load-languages "
                               "'org-babel-do-load-languages)) \"OK\" \"MISSING\")))")
              "--eval" (concat "(let ((langs '(shell python prolog http nim "
                               "makefile C lisp)) (starved 0)) "
                               "(dolist (lang langs) "
                               "(let ((ok (fboundp (intern "
                               "(concat \"org-babel-execute:\" "
                               "(symbol-name lang)))))) "
                               "(unless ok (setq starved (1+ starved))) "
                               "(princ (format \"child-execute-%s: %s\\n\" lang "
                               "(if ok \"OK\" \"STARVED\"))))) "
                               "(kill-emacs (if (= starved 0) 0 1)))")))
       (child-output (with-output-to-string
                       (with-current-buffer standard-output
                         (apply #'call-process (car child-command) nil t nil
                                (cdr child-command))))))
  (princ child-output)
  (let ((sh-ok (string-match-p "hi-from-async-child" (buffer-string)))
        (child-ok (and (string-match-p "child-advice: OK\n" child-output)
                       (not (string-match-p "STARVED" child-output)))))
    (princ (if (and sh-ok child-ok)
               "FIX VERIFIED: real sh child ran; simulated child kept every backend\n"
             "FIX FAILED\n"))
    (kill-emacs (if (and sh-ok child-ok) 0 1))))
