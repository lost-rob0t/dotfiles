;;; doom-emacs-config-test.el --- Doom config regression tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)

(defconst doom-emacs-config-test--root
  (expand-file-name "../.."
                    (file-name-directory (or load-file-name buffer-file-name))))

(defvar writeroom-mode-enable-hook)
(defvar writeroom-mode-disable-hook)

(unless (fboundp 'after!)
  (defmacro after! (_feature &rest body)
    (declare (indent 1))
    `(progn ,@body)))

(defun doom-emacs-config-test--read (path)
  (with-temp-buffer
    (insert-file-contents (expand-file-name path doom-emacs-config-test--root))
    (buffer-string)))

(defun doom-emacs-config-test--config-forms ()
  "Read all top-level forms from the generated Doom config."
  (with-temp-buffer
    (insert-file-contents (expand-file-name ".doom.d/config.el"
                                            doom-emacs-config-test--root))
    (goto-char (point-min))
    (let (forms done)
      (while (not done)
        (condition-case nil
            (push (read (current-buffer)) forms)
          (end-of-file (setq done t))))
      (nreverse forms))))

(defun doom-emacs-config-test--load-writeroom ()
  (let ((forms (doom-emacs-config-test--config-forms)))
    (dolist (name '(ivan/writeroom-disabled-line-numbers
                    ivan/writeroom-disable-line-numbers
                    ivan/writeroom-restore-line-numbers))
      (let ((form (cl-find-if
                   (lambda (candidate)
                     (and (consp candidate)
                          (memq (car candidate) '(defvar-local defun))
                          (eq (cadr candidate) name)))
                   forms)))
        (should form)
        (eval form t)))
    (let ((form (cl-find-if
                 (lambda (candidate)
                   (and (consp candidate)
                        (eq (car candidate) 'after!)
                        (eq (cadr candidate) 'writeroom-mode)))
                 forms)))
      (should form)
      (eval form t))))

(defun doom-emacs-config-test--load-ispell ()
  (require 'ispell)
  (let ((form (cl-find-if
               (lambda (candidate)
                 (and (consp candidate)
                      (eq (car candidate) 'after!)
                      (eq (cadr candidate) 'ispell)))
               (doom-emacs-config-test--config-forms))))
    (should form)
    (eval form t)))

(ert-deftest doom-emacs-writeroom-hooks-disable-line-numbers ()
  (doom-emacs-config-test--load-writeroom)
  (should (equal writeroom-added-width-left 0))
  (should (memq 'ivan/writeroom-disable-line-numbers
                writeroom-mode-enable-hook))
  (should (memq 'ivan/writeroom-restore-line-numbers
                writeroom-mode-disable-hook)))

(ert-deftest doom-emacs-writeroom-preserves-enabled-line-numbers ()
  (doom-emacs-config-test--load-writeroom)
  (with-temp-buffer
    (display-line-numbers-mode 1)
    (should (bound-and-true-p display-line-numbers-mode))
    (ivan/writeroom-disable-line-numbers)
    (should-not (bound-and-true-p display-line-numbers-mode))
    (ivan/writeroom-restore-line-numbers)
    (should (bound-and-true-p display-line-numbers-mode))))

(ert-deftest doom-emacs-writeroom-keeps-disabled-line-numbers-off ()
  (doom-emacs-config-test--load-writeroom)
  (with-temp-buffer
    (should-not (bound-and-true-p display-line-numbers-mode))
    (ivan/writeroom-disable-line-numbers)
    (should-not (bound-and-true-p display-line-numbers-mode))
    (ivan/writeroom-restore-line-numbers)
    (should-not (bound-and-true-p display-line-numbers-mode))))

(ert-deftest doom-emacs-writeroom-preserves-manual-reenable ()
  (doom-emacs-config-test--load-writeroom)
  (with-temp-buffer
    (display-line-numbers-mode 1)
    (ivan/writeroom-disable-line-numbers)
    (should-not (bound-and-true-p display-line-numbers-mode))
    (display-line-numbers-mode 1)
    (ivan/writeroom-restore-line-numbers)
    (should (bound-and-true-p display-line-numbers-mode))))

(ert-deftest doom-emacs-ispell-configuration-uses-aspell-en-us ()
  (doom-emacs-config-test--load-ispell)
  (should (equal ispell-program-name "aspell"))
  (should (equal ispell-dictionary "en_US"))
  (should (member "--sug-mode=ultra" ispell-extra-args)))

(ert-deftest doom-emacs-aspell-conf-does-not-override-dictionary-dirs ()
  (let ((conf (doom-emacs-config-test--read ".aspell.conf")))
    (should-not
     (cl-some (lambda (line)
                (string-match-p "^[ \t]*\\(data-dir\\|dict-dir\\)\\>" line))
              (split-string conf "\n")))))

(ert-deftest doom-emacs-home-manager-provisions-aspell-dictionaries ()
  (dolist (path '("nix/home-manager/mods/emacs.nix"
                  "nix/nixos/mods/desktop.nix"))
    (let ((nix (doom-emacs-config-test--read path)))
      (should (string-match-p "aspellWithDicts" nix))
      (should (string-match-p "(ds: with ds; \\[ en \\])" nix)))))

(ert-deftest doom-emacs-ispell-initializes-en-us-with-aspell ()
  (doom-emacs-config-test--load-ispell)
  (skip-unless (executable-find "aspell"))
  (let ((temp-home (make-temp-file "doom-emacs-aspell-home-" t))
        (process-environment (copy-sequence process-environment)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name ".aspell.conf" temp-home)
            (insert (doom-emacs-config-test--read ".aspell.conf")))
          (setenv "HOME" temp-home)
          (with-temp-buffer
            (unwind-protect
                (progn
                  (ispell-set-spellchecker-params)
                  (ispell-init-process)
                  (should (and (boundp 'ispell-process)
                               (process-live-p ispell-process))))
              (when (and (boundp 'ispell-process)
                         (process-live-p ispell-process))
                (ispell-kill-ispell t)))))
      (delete-directory temp-home t))))

(provide 'doom-emacs-config-test)
;;; doom-emacs-config-test.el ends here
