;;; ai-gptel-tool.el --- Dedupe-safe registration for gptel tools -*- lexical-binding: t; -*-

;; Single registration path for every gptel tool in this repository so that
;; reloading a module never leaves duplicate or stale tool definitions behind.

(require 'cl-lib)
(require 'gptel)

(cl-defun ai/gptel-register-tool (name function category description
                                         &key args confirm async include aliases tools)
  "Register gptel tool NAME and return the registered tool names.

FUNCTION, CATEGORY, DESCRIPTION, ARGS, CONFIRM, ASYNC, and INCLUDE map to
the matching `gptel-make-tool' keywords.  Registration is dedupe-safe: any
existing tool registered under NAME or an entry of ALIASES is removed
first, so re-evaluating or reloading a module replaces its tools instead of
accumulating stale definitions.  Each alias is registered as a full tool
with the same definition, matching gptel's name-keyed tool table.

When TOOLS is a symbol naming a list variable, every registered tool name
is pushed onto it with `cl-pushnew'; the variable must already be bound."
  (when (fboundp 'gptel-get-tool)
    (dolist (tool-name (cons name aliases))
      (ignore-errors (setf (gptel-get-tool tool-name) nil))))
  (let ((template (append (list :function function
                                :category category
                                :description description)
                          (when args (list :args args))
                          (when confirm (list :confirm t))
                          (when async (list :async t))
                          (when include (list :include t))))
        (names (cons name aliases))
        registered)
    (dolist (tool-name names)
      (apply #'gptel-make-tool (append (list :name tool-name) template))
      (when (and tools (boundp tools))
        (cl-pushnew tool-name (symbol-value tools) :test #'equal))
      (push tool-name registered))
    (nreverse registered)))

(provide 'ai-gptel-tool)
;;; ai-gptel-tool.el ends here
