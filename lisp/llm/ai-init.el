;;; ai-init.el --- Load the Emacs LLM stack -*- lexical-binding: t; -*-

(require 'ai)
(require 'ai-prompts)
(require 'prompt-lib)
(require 'ai-image)
(require 'meme)
(require 'ai-agent)
(require 'ai-image-tools)
(require 'ai-project-kb)
(require 'ai-mcp)
(require 'chat)
(require 'ai-dashboard)
(require 'fren-loader)

(defconst ai/default-openrouter-image-model
  (or (getenv "OPENROUTER_IMAGE_MODEL")
      "bytedance-seed/seedream-4.5")
  "OpenRouter image model used by image and meme generation.")

(setq ai/image-model ai/default-openrouter-image-model
      ai/meme-model ai/default-openrouter-image-model)

(unless (assq 'openrouter/auto ai/llm-openrouter-models)
  (push '(openrouter/auto
          :description "OpenRouter Auto Router in pure-quality mode"
          :capabilities (reasoning media tool-use json url)
          :context-window 2000
          :request-params (:plugins [(:id "auto-router"
                                      :cost_quality_tradeoff 0)]))
        ai/llm-openrouter-models))

(unless (assq 'anthropic/claude-opus-5:exacto ai/llm-openrouter-models)
  (push '(anthropic/claude-opus-5:exacto
          :description "Claude Opus 5 through OpenRouter Exacto"
          :capabilities (reasoning media tool-use json)
          :context-window 1000
          :request-params (:reasoning (:effort "max")))
        ai/llm-openrouter-models))

(setq ai/llm-provider 'openrouter
      ai/llm-model 'openai/gpt-5.6-luna)
(ai/llm-backend 'openrouter t)
(ai/llm-apply-defaults)

(defun ai/llm-configure-mara ()
  "Bind Mara's provider settings to the active `ai/llm' defaults."
  (let ((backend (ai/llm-backend ai/llm-provider))
        (model (ai/llm-resolve-model)))
    ;; Keep gptel's defaults usable outside dedicated ai/chat buffers too.
    (set-default-toplevel-value 'gptel-backend backend)
    (set-default-toplevel-value 'gptel-model model)
    (when (boundp 'mara-gptel-backend)
      (setq mara-gptel-backend backend))
    (when (boundp 'mara-gptel-model)
      (setq mara-gptel-model model))))

(defun ai/llm-configure-mara-buffer ()
  "Give the current Mara buffer the active `ai/llm' backend and model."
  (setq-local gptel-backend (ai/llm-backend ai/llm-provider)
              gptel-model (ai/llm-resolve-model)))

(with-eval-after-load 'mara-provider-gptel
  (ai/llm-configure-mara))

(with-eval-after-load 'mara-ui
  (add-hook 'mara-mode-hook #'ai/llm-configure-mara-buffer))

(when (featurep 'mara-provider-gptel)
  (ai/llm-configure-mara))

(when (and (featurep 'mara-ui)
           (boundp 'mara-mode-hook))
  (add-hook 'mara-mode-hook #'ai/llm-configure-mara-buffer))

(ai/image-register-gptel-tools)
(ai/project-kb-register-gptel-tools)
(ai/dashboard-register-gptel-tools)
(when (require 'zara nil t)
  (zara-gptel-register-tool))
(unless (string-match-p "Image and prompt-template rules:" ai/agent-system-prompt)
  (setq ai/agent-system-prompt
        (concat ai/agent-system-prompt ai/image-agent-instructions)))
(unless (string-match-p "Project knowledge and reasoning rules:" ai/agent-system-prompt)
  (setq ai/agent-system-prompt
        (concat ai/agent-system-prompt
                "\n\nProject knowledge and reasoning rules:\n"
                "- Before diagnosing a covered domain, inspect the project's durable .prolog/kb with ProjectKBSummary and ProjectKBQuery.\n"
                "- ProjectKBQuery runs only fixed, read-only fact-family queries; its text argument filters results and is not executable Prolog.\n"
                "- Use ReasoningTemplate for a structured hard-problem, debugging, design, decision, or adversarial-review workflow.\n"
                "- Use ProjectKBWriteFact only for verified reusable non-secret facts; provide concrete source and verification fields and never store transient guesses or credentials.\n"
                "- Report concise conclusions, evidence, tests, and uncertainty; do not reveal private chain-of-thought.\n"
                "- Treat an absent project KB as unknown; do not fabricate project facts.")))
(setq ai/chat-system-prompt ai/agent-system-prompt)

(gptel-make-preset 'best
  :description "OpenRouter Auto Router with cost-quality tradeoff pinned to pure quality."
  :backend (ai/llm-backend 'openrouter)
  :model 'openrouter/auto
  :stream t
  :request-params '(:plugins [(:id "auto-router"
                               :cost_quality_tradeoff 0)])
  :include-reasoning 'ignore)

(gptel-make-preset 'claude-opus-5
  :description "Claude Opus 5 through OpenRouter Exacto at max reasoning effort."
  :backend (ai/llm-backend 'openrouter)
  :model 'anthropic/claude-opus-5:exacto
  :stream t
  :request-params '(:reasoning (:effort "max"))
  :include-reasoning 'ignore)

(gptel-make-preset 'agent
  :description "Pure-quality OpenRouter Auto Router project agent."
  :backend (ai/llm-backend 'openrouter)
  :model 'openrouter/auto
  :system ai/agent-system-prompt
  :tools ai/agent-tools
  :stream t
  :temperature nil
  :request-params '(:plugins [(:id "auto-router"
                               :cost_quality_tradeoff 0)])
  :use-context 'system
  :track-media t
  :include-reasoning t)

(gptel-make-preset 'agent-claude-opus-5
  :parents '(agent)
  :description "Claude Opus 5 project agent through OpenRouter Exacto."
  :model 'anthropic/claude-opus-5:exacto
  :request-params '(:reasoning (:effort "max")))

(gptel-make-preset 'agent-gpt-5.6-sol
  :parents '(agent)
  :description "GPT-5.6 Sol project agent through OpenRouter."
  :model 'openai/gpt-5.6-sol
  :request-params nil)

(with-eval-after-load 'org-ql
  (require 'ai-todo)
  (require 'todo-diff))

(provide 'ai-init)
;;; ai-init.el ends here
