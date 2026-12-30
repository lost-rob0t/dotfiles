;;; ai-project-kb-test.el --- Tests for project KB and reasoning tools -*- lexical-binding: t; -*-

(require 'ert)
(require 'json)
(require 'ai-project-kb)

(defun ai/project-kb-test--parse (text)
  "Parse tool-result JSON TEXT."
  (json-parse-string text :object-type 'alist :array-type 'array
                     :null-object nil :false-object :json-false))

(defmacro ai/project-kb-test--with-root (&rest body)
  "Run BODY with a temporary project KB as the current project."
  (declare (indent 0) (debug t))
  `(let* ((root (make-temp-file "project-kb-" t))
          (default-directory (file-name-as-directory root))
          (kb (expand-file-name ".prolog/kb" root)))
     (unwind-protect
         (progn
           (make-directory kb t)
           (with-temp-file (expand-file-name "index.pl" kb)
             (insert ":- multifile invariant/2, repair_recipe/2, failure_mode/2, owner/2, deployment_path/2.\n"
                     ":- consult(\"facts.pl\").\n"))
           (with-temp-file (expand-file-name "facts.pl" kb)
             (insert "invariant(safe_write, 'writes are atomic').\n"
                     "repair_recipe(stale_cache, 'rebuild after invalidation').\n"
                     "failure_mode(stale_cache, old_snapshot).\n"
                     "owner(mcp, 'ai-mcp.el').\n"
                     "deployment_path(websearch, 'websearch-mcp').\n"))
           ,@body)
       (delete-directory root t))))

(ert-deftest ai/project-kb-query-returns-allow-listed-facts-and-filters-text ()
  (ai/project-kb-test--with-root
    (let* ((result (ai/project-kb-test--parse
                    (ai/project-kb-query "atomic" "invariants")))
           (facts (alist-get 'facts result)))
      (should (eq (alist-get 'ok result) t))
      (should (= (alist-get 'count result) 1))
      (should (string-match-p "safe_write" (aref facts 0))))))

(ert-deftest ai/project-kb-query-never-evaluates-user-query-as-prolog ()
  (ai/project-kb-test--with-root
    (let* ((result (ai/project-kb-test--parse
                    (ai/project-kb-query "halt" "invariants")))
           (facts (alist-get 'facts result)))
      (should (eq (alist-get 'ok result) t))
      (should (= (alist-get 'count result) 0)))))

(ert-deftest ai/project-kb-query-rejects-unlisted-predicates ()
  (ai/project-kb-test--with-root
    (should-error (ai/project-kb-query "" "system"))))

(ert-deftest ai/project-kb-summary-lists-the-project-index-and-files ()
  (ai/project-kb-test--with-root
    (let ((result (ai/project-kb-test--parse (ai/project-kb-summary))))
      (should (eq (alist-get 'ok result) t))
      (should (= (alist-get 'file_count result) 2))
      (should (equal (alist-get 'index result) ".prolog/kb/index.pl")))))

(ert-deftest ai/project-kb-reasoning-template-is-concise-and-safe ()
  (let* ((problem "Cache invalidation race")
         (result (ai/project-kb-test--parse
                  (ai/project-kb-reasoning-template "debug" problem)))
         (instructions (alist-get 'instructions result)))
    (should (equal (alist-get 'problem result) problem))
    (should (string-match-p "discriminating probe" instructions))
    (should-error (ai/project-kb-reasoning-template "unknown" problem))
    (should-error (ai/project-kb-reasoning-template "debug" " "))))

(ert-deftest ai/project-kb-write-adds-a-typed-fact-atomically ()
  (ai/project-kb-test--with-root
    (let* ((result (ai/project-kb-test--parse
                     (ai/project-kb-write-fact
                     "invariants" "invariant" "reviewed_change"
                     "verified by unit test" "tests/fixture.el"
                     "ERT ai/project-kb-write-adds-a-typed-fact")))
           (file (expand-file-name ".prolog/kb/agent-facts.pl" root)))
      (should (eq (alist-get 'ok result) t))
      (should (string-match-p "agent-facts.pl" (alist-get 'path result)))
      (should (eq (alist-get 'index_updated result) t))
      (should (string-match-p "reviewed_change" (with-temp-buffer
                                                  (insert-file-contents file)
                                                  (buffer-string))))
      (should (string-match-p "agent-facts.pl"
                              (with-temp-buffer
                                (insert-file-contents
                                 (expand-file-name ".prolog/kb/index.pl" root))
                                (buffer-string))))
      (should-error (ai/project-kb-write-fact
                     "invariants" "invariant" "reviewed_change"
                     "verified by unit test" "tests/fixture.el"
                     "ERT ai/project-kb-write-adds-a-typed-fact")))))

(ert-deftest ai/project-kb-write-quotes-prolog-data-and-rolls-back-invalid-index ()
  (ai/project-kb-test--with-root
    (let ((file (expand-file-name ".prolog/kb/agent-facts.pl" root)))
      (ai/project-kb-write-fact "invariants" "invariant" "quoted_key"
                                "operator's verified fact" "tests/fixture.el"
                                "ERT verifies atom quoting")
      (should (string-match-p (regexp-quote "operator\\'s verified fact")
                              (with-temp-buffer
                                (insert-file-contents file)
                                (buffer-string))))
      (should-error (ai/project-kb-write-fact
                     "invariants" "invariant" "quoted_key"
                     "operator's verified fact" "tests/fixture.el"
                     "ERT verifies atom quoting"))
      (let ((before (with-temp-buffer
                      (insert-file-contents file)
                      (buffer-string))))
        (with-temp-buffer
          (insert-file-contents (expand-file-name ".prolog/kb/index.pl" root))
          (goto-char (point-max))
          (insert "invalid(\n")
          (write-region (point-min) (point-max)
                        (expand-file-name ".prolog/kb/index.pl" root)))
        (should-error (ai/project-kb-write-fact
                       "invariants" "invariant" "rollback" "must not persist"
                       "tests/fixture.el" "invalid-index rollback test"))
        (should (equal before (with-temp-buffer
                               (insert-file-contents file)
                               (buffer-string))))))))

(ert-deftest ai/project-kb-write-rejects-arbitrary-predicates-and-injection ()
  (ai/project-kb-test--with-root
    (should-error (ai/project-kb-write-fact
                   "invariants" "shell" "bad" "halt"
                   "tests/fixture.el" "predicate allow-list test"))))

(ert-deftest ai/project-kb-write-rejects-obvious-credentials ()
  (ai/project-kb-test--with-root
    (should-error (ai/project-kb-write-fact
                   "invariants" "invariant" "api_key" "sk-0123456789abcdef0123456789"
                   "tests/fixture.el" "credential rejection test"))))

(ert-deftest ai/project-kb-registers-replacement-tools-not-prologrlm ()
  (ai/project-kb-register-gptel-tools)
  (dolist (name '("ProjectKBSummary" "ProjectKBQuery" "ReasoningTemplate"
                  "ProjectKBWriteFact"))
    (should (gptel-get-tool name))
    (should (member name ai/agent-tools)))
  (should-error (gptel-get-tool "PrologRLM")))

(provide 'ai-project-kb-test)
;;; ai-project-kb-test.el ends here
