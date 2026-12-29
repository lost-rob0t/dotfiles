;;; starintel-ide-init.el --- starintel-ide in live Doom -*- lexical-binding: t; -*-

;; Human-first StarIntel IDE. All AI flows through Consortium END TO END
;; (ui -> session -> process -> daemon -> Prolog-RLM -> provider); the
;; z.ai GLM Coding Plan is the provider. Fail-open: if anything below is
;; missing, editing still works (I4).

;;; Code:

;; Consortium owns the StarIntel Emacs surface.  Keep this loader
;; fail-open so a missing checkout never blocks Doom startup.
(defvar starintel-ide-consortium-dir
  (expand-file-name "~/starintel/consortium/emacs")
  "Location of the Consortium Emacs client.  Override before loading
the loader to point at a worktree or alternate checkout.")

(let ((consortium-emacs-dir starintel-ide-consortium-dir))
  (when (file-directory-p consortium-emacs-dir)
    (add-to-list 'load-path consortium-emacs-dir)
    (require 'consortium-rlm-menu nil t)
    (require 'consortium-rlm-starintel nil t)
    (when (require 'consortium-rlm-config nil t)
      (setq consortium-rlm-config-provider 'nanogpt
            consortium-rlm-config-models "thinkingmachines/inkling-2-mini"))))

;; C-c c activates the Consortium ADE; C-c c i is the StarIntel sub-menu.
(with-eval-after-load 'consortium-rlm-menu
  (consortium-ade-mode 1))

(provide 'starintel-ide-init)
;;; starintel-ide-init.el ends here
