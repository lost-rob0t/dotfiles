;;; org-roam-dailies-warning-test.el --- Daily autosave warning tests -*- lexical-binding: t; -*-

(require 'ert)

(defun org-roam-dailies-warning-test--load-config-function ()
  "Load the dailies warning function from the generated Doom config."
  (let ((config (expand-file-name "../config.el"
                                  (file-name-directory load-file-name))))
    (with-temp-buffer
      (insert-file-contents config)
      (unless (search-forward
               "(defun org-dailies-silence-auto-save-banner" nil t)
        (error "Dailies warning advice is missing from %s" config))
      (backward-char (length "(defun org-dailies-silence-auto-save-banner"))
      (eval (read (current-buffer))))))

(org-roam-dailies-warning-test--load-config-function)

(defconst org-roam-dailies-warning-test--root
  (file-name-as-directory (make-temp-file "org-roam-dailies-test-" t)))

(defun org-roam-dailies-warning-test--run (file args callback)
  "Run advice in a buffer visiting FILE, calling CALLBACK inside the advice."
  (with-temp-buffer
    (setq buffer-file-name file
          org-roam-directory (expand-file-name "notes" org-roam-dailies-warning-test--root)
          org-roam-dailies-directory "daily")
    (apply #'org-dailies-silence-auto-save-banner
           (lambda (&rest forwarded)
             (funcall callback)
             forwarded)
           args)))

(ert-deftest org-roam-dailies-warning-test-silences-only-daily-warn-argument ()
  (let* ((file (expand-file-name "notes/daily/2026-12-29.org"
                                 org-roam-dailies-warning-test--root))
         (args '(file-error t noauto t nil)))
    (make-directory (file-name-directory file) t)
    (write-region "" nil file nil 'silent)
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format-string &rest message-args)
                   (push (apply #'format-message format-string message-args)
                         messages))))
        (should (equal (org-roam-dailies-warning-test--run
                        file args
                        (lambda ()
                          (message "%s" "2026-12-29.org has auto save data; consider M-x recover-this-file")
                          (message "%s" "keep this informational message")))
                       args))
        (should (equal (nreverse messages)
                       '("keep this informational message")))))))

(ert-deftest org-roam-dailies-warning-test-preserves-warn-outside-dailies ()
  (let* ((file (expand-file-name "notes/2026-12-29.org"
                                 org-roam-dailies-warning-test--root))
         (args '(file-error t noauto t nil)))
    (make-directory (file-name-directory file) t)
    (write-region "" nil file nil 'silent)
    (should (equal (org-roam-dailies-warning-test--run file args #'ignore)
                   args))))

(ert-deftest org-roam-dailies-warning-test-does-not-match-similar-prefix ()
  (let* ((file (expand-file-name "notes/daily-archive/2026-12-29.org"
                                 org-roam-dailies-warning-test--root))
         (args '(file-error t noauto t nil)))
    (make-directory (file-name-directory file) t)
    (write-region "" nil file nil 'silent)
    (should (equal (org-roam-dailies-warning-test--run file args #'ignore)
                   args))))

(ert-deftest org-roam-dailies-warning-test-preserves-args-for-anonymous-buffer ()
  (let ((args '(nil t nil nil nil)))
    (with-temp-buffer
      (setq buffer-file-name nil)
      (should (equal (apply #'org-dailies-silence-auto-save-banner
                            (lambda (&rest forwarded) forwarded)
                            args)
                     args)))))

(provide 'org-roam-dailies-warning-test)
;;; org-roam-dailies-warning-test.el ends here
