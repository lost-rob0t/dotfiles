;;; org-roam-dailies-warning-test.el --- Daily autosave warning tests -*- lexical-binding: t; -*-

(require 'ert)

(defun org-roam-dailies-warning-test--load-config-function ()
  "Load the dailies warning function from the generated Doom config."
  (let ((config (expand-file-name "../config.el"
                                  (file-name-directory load-file-name))))
    (with-temp-buffer
      (insert-file-contents config)
      (unless (search-forward
               "(defun org-roam-dailies-silence-auto-save-banner" nil t)
        (error "Dailies warning advice is missing from %s" config))
      (backward-char (length "(defun org-roam-dailies-silence-auto-save-banner"))
      (eval (read (current-buffer))))))

(org-roam-dailies-warning-test--load-config-function)

(defconst org-roam-dailies-warning-test--root
  (file-name-as-directory (make-temp-file "org-roam-dailies-test-" t)))

(defun org-roam-dailies-warning-test--capture (file args)
  "Call the advice in a buffer visiting FILE and return forwarded arguments."
  (with-temp-buffer
    (setq buffer-file-name file
          org-roam-directory (expand-file-name "notes" org-roam-dailies-warning-test--root)
          org-roam-dailies-directory "daily")
    (apply #'org-roam-dailies-silence-auto-save-banner
           (lambda (&rest forwarded) forwarded)
           args)))

(ert-deftest org-roam-dailies-warning-test-silences-only-daily-warn-argument ()
  (let* ((file (expand-file-name "notes/daily/2026-12-29.org"
                                 org-roam-dailies-warning-test--root))
         (args '(file-error t noauto t nil)))
    (make-directory (file-name-directory file) t)
    (write-region "" nil file nil 'silent)
    (should (equal (org-roam-dailies-warning-test--capture file args)
                   '(file-error nil noauto t nil)))))

(ert-deftest org-roam-dailies-warning-test-preserves-warn-outside-dailies ()
  (let* ((file (expand-file-name "notes/2026-12-29.org"
                                 org-roam-dailies-warning-test--root))
         (args '(file-error t noauto t nil)))
    (make-directory (file-name-directory file) t)
    (write-region "" nil file nil 'silent)
    (should (equal (org-roam-dailies-warning-test--capture file args)
                   args))))

(ert-deftest org-roam-dailies-warning-test-does-not-match-similar-prefix ()
  (let* ((file (expand-file-name "notes/daily-archive/2026-12-29.org"
                                 org-roam-dailies-warning-test--root))
         (args '(file-error t noauto t nil)))
    (make-directory (file-name-directory file) t)
    (write-region "" nil file nil 'silent)
    (should (equal (org-roam-dailies-warning-test--capture file args)
                   args))))

(provide 'org-roam-dailies-warning-test)
;;; org-roam-dailies-warning-test.el ends here
