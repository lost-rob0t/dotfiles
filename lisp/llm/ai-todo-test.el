;;; ai-todo-test.el --- Tests for the canonical AI todo module -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'gptel)
(require 'ai-gptel-tool)
(require 'ai-todo)
(require 'todo-diff)

(defvar ai/todo-test--backup-file nil
  "Backup of the user's todo file used during cleanup.")

(defmacro ai/todo-test--with-file (&rest body)
  "Run BODY with `ai/todo-file' bound to a fresh temp org file."
  `(let ((ai/todo-file (make-temp-file "ai-todo-test-" nil ".org"))
         org-mode-hooks)
     (unwind-protect
         (progn ,@body)
       (when (file-exists-p ai/todo-file)
         (delete-file ai/todo-file)))))

(defun ai/todo-test--seed ()
  "Seed the temp todo file with representative entries."
  (ai/todo-write "Plain todo")
  (ai/todo-write "Work thing" nil "work ai" "B" nil nil)
  (ai/todo-write "Scheduled report" nil nil "A"
                 "2026-12-08 17:00" "2026-12-08 09:00"))

(defun ai/todo-test--tool-occurrences (name)
  "Count registry entries for tool NAME across all categories."
  (cl-loop for (_category . tools) in gptel--known-tools
           sum (cl-count-if (lambda (entry) (string= (car entry) name))
                            tools)))

(ert-deftest ai-todo/formats-complete-entry ()
  (ai/todo-test--with-file
   (ai/todo-test--seed)
   (let ((output (ai/todo-list-todos-string)))
     (should (string-match-p
              "- \\[TODO\\] Scheduled report \\[#A\\] SCHEDULED: <2026-12-08 [A-Za-z]+> DEADLINE: <2026-12-08 [A-Za-z]+>"
              output))
     (should (string-match-p "- \\[TODO\\] Work thing :work:ai: \\[#B\\]" output))
     (should (string-match-p "- \\[TODO\\] Plain todo" output)))))

(ert-deftest ai-todo/list-todos-no-match ()
  (ai/todo-test--with-file
   (ai/todo-test--seed)
   (should (string-equal "No matching entries found."
                         (ai/todo-list-todos-string '(done))))
   (should (string-equal "No matching entries found."
                         (ai/todo-list-todos-string '(tags "nonexistent"))))))

(ert-deftest ai-todo/todo-list-accepts-query-string ()
  (ai/todo-test--with-file
   (ai/todo-test--seed)
   (should (string-match-p "Work thing" (ai/todo-list "(tags \"work\")")))
   (should-not (string-match-p "Plain todo" (ai/todo-list "(tags \"work\")")))))

(ert-deftest ai-todo/with-context-prepends-header ()
  (ai/todo-test--with-file
   (ai/todo-test--seed)
   (let ((output (ai/todo-list-todos-with-context '(todo))))
     (should (string-prefix-p "Current Tasks:\n- [" output)))))

(ert-deftest ai-todo/todo-query-valid-and-filtered ()
  (ai/todo-test--with-file
   (ai/todo-test--seed)
   (should (string-match-p "Plain todo" (ai/todo-query "(todo)")))
   (let ((work (ai/todo-query "(and (todo) (tags \"work\"))")))
     (should (string-match-p "Work thing" work))
     (should-not (string-match-p "Plain todo" work)))
   (should (string-match-p "Scheduled report"
                           (ai/todo-query "(and (priority \"A\") (deadline :to 7))")))))

(ert-deftest ai-todo/todo-query-today ()
  (ai/todo-test--with-file
   (let ((today (format-time-string "%Y-%m-%d %H:%M")))
     (ai/todo-write "Today thing" nil nil nil nil today)
     (ai/todo-write "Future thing" nil nil nil "2026-12-08 09:00" nil)
     (let ((output (ai/todo-today)))
       (should (string-match-p "Today thing" output))
       (should-not (string-match-p "Future thing" output))))))

(ert-deftest ai-todo/todo-query-errors-are-descriptive ()
  (ai/todo-test--with-file
   (ai/todo-test--seed)
   (should (string-prefix-p "ERROR:" (ai/todo-query "")))
   (should (string-prefix-p "ERROR:" (ai/todo-query "not-a-query")))
   (should (string-prefix-p "ERROR:" (ai/todo-query "(42)")))
   (should (string-prefix-p "ERROR:" (ai/todo-query "((and (todo)))")))
   (should (string-prefix-p "ERROR:" (ai/todo-query "(fake-predicate-xyz)")))
   (should (string-prefix-p "ERROR:" (ai/todo-query "\"unbalanced")))))

(ert-deftest ai-todo/todo-query-never-returns-nil ()
  (ai/todo-test--with-file
   (dolist (query '("(todo)" "" "(42)" "junk ("))
     (should (ai/todo-query query)))))

(ert-deftest ai-todo/clock-in-reports-missing-and-ambiguous ()
  (ai/todo-test--with-file
   (ai/todo-test--seed)
   (should (string-prefix-p "ERROR:"
                            (ai/todo-clock-in "Does Not Exist")))
   (ai/todo-write "Dup task")
   (ai/todo-write "Dup task")
   (should (string-match-p "ambiguous" (ai/todo-clock-in "Dup task")))))

(ert-deftest ai-todo/update-state-validates-and-applies ()
  (ai/todo-test--with-file
   (ai/todo-test--seed)
   (should (string-prefix-p "ERROR:"
                            (ai/todo-update-state "Plain todo" "BOGUS")))
   (should (string-prefix-p "ERROR:"
                            (ai/todo-update-state "Missing thing" "DONE")))
   (should (string-match-p "to DONE"
                           (ai/todo-update-state "Plain todo" "DONE")))
   (should (string-match-p "- \\[DONE\\] Plain todo"
                           (ai/todo-list-todos-string '(done))))))

(ert-deftest ai-todo/tool-registration-is-dedupe-safe ()
  (ai/todo-test--with-file
   (should (= 1 (ai/todo-test--tool-occurrences "todo_today")))
   (ai/gptel-register-tool
    "todo_today" #'ai/todo-today "productivity" "Re-registered.")
   (ai/gptel-register-tool
    "todo_today" #'ai/todo-today "productivity" "Re-registered again.")
   (should (= 1 (ai/todo-test--tool-occurrences "todo_today")))
   ;; Alias registration registers both names exactly once.
   (ai/gptel-register-tool
    "ai-todo-test-unique" #'ai/todo-today "productivity" "Alias test."
    :aliases '("ai-todo-test-alias"))
   (should (= 1 (ai/todo-test--tool-occurrences "ai-todo-test-unique")))
   (should (= 1 (ai/todo-test--tool-occurrences "ai-todo-test-alias")))
   (should (gptel-get-tool "ai-todo-test-alias"))))

(ert-deftest ai-todo/todo-tools-list-is-registered ()
  (dolist (name '("write_todo" "list_todos" "clock_in_todo" "clock_out_todo"
                  "update_todo_state" "get_todo_context" "todo_query"
                  "todo_today"))
    (should (member name ai/todo-tools))
    (should (> (ai/todo-test--tool-occurrences name) 0)))
  (dolist (name '("todo_read" "todo_edit" "todo_multi_edit"
                  "todo_replace_subtree" "todo_search_replace"
                  "apply_todo_patch"))
    (should (member name ai/todo-tools))))

(ert-deftest ai-todo/removed-tool-names-are-gone ()
  (dolist (name '("read_todo_heading" "read_todo_numbered"
                  "apply_todo_line_changes" "preview_todo_changes"
                  "get_todo_lines"))
    (should (eq 0 (ai/todo-test--tool-occurrences name)))
    (should-not (member name ai/todo-tools))))

(ert-deftest ai-todo/todo-edit-preview-and-apply ()
  (ai/todo-test--with-file
   (ai/todo-test--seed)
   ;; Preview writes a diff but leaves the buffer untouched.
   (let ((result (ai/todo-edit-exact
                  "Plain todo" "Plain todo" "Renamed todo" nil nil t)))
     (should (string-match-p "preview.*true" result))
     (should (string-match-p "Renamed todo" result))
     (should (string-match-p "- \\[TODO\\] Plain todo"
                             (ai/todo-list-todos-string '(todo)))))
   ;; Applying the edit changes the buffer.
   (ai/todo-edit-exact "Plain todo" "Plain todo" "Renamed todo")
   (should (string-match-p "- \\[TODO\\] Renamed todo"
                           (ai/todo-list-todos-string '(todo))))))

(ert-deftest ai-todo/todo-read-returns-subtree ()
  (ai/todo-test--with-file
   (ai/todo-test--seed)
   (let ((result (ai/todo-read-heading "Plain todo")))
     (should (string-match-p "Plain todo" result))
     (should (string-match-p "ok" result)))
   (let ((numbered (ai/todo-read-heading "Plain todo" nil t)))
     (should (string-match-p "start_line" numbered)))))

(provide 'ai-todo-test)
;;; ai-todo-test.el ends here
