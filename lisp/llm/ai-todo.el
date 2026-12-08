;;; ai-todo.el --- Canonical AI todo system with gptel tools -*- lexical-binding: t; -*-

;; One module for the org-mode todo stack: the org-ql query/format core, the
;; CRUD + clocking commands, and every "productivity" gptel tool.  Subtree
;; editing tools live in todo-diff.el, which builds on this module.

(require 'cl-lib)
(require 'gptel)
(require 'org)
(require 'org-ql)
(require 'subr-x)
(require 'ai)
(require 'ai-gptel-tool)

(defgroup ai/todo nil
  "AI-powered todo management tools."
  :prefix "ai/todo-"
  :group 'ai)

(defcustom ai/todo-file (expand-file-name "todo.org" org-directory)
  "The org file in which todos are managed."
  :group 'ai/todo
  :type 'string)

(defcustom ai/todo-states '("TODO" "NEXT" "WAITING" "SOMEDAY" "DONE" "CANCELED")
  "Valid org-mode todo states to use."
  :group 'ai/todo
  :type '(repeat string))

(defcustom ai/todo-default-query '(todo)
  "Default org-ql query for active tasks."
  :group 'ai/todo
  :type 'sexp)

;; ============================================================================
;; Context helpers
;; ============================================================================

(defun ai/todo--resolve-file (&optional file)
  "Return absolute todo file path for FILE or `ai/todo-file'."
  (expand-file-name (or file ai/todo-file)))

(defun ai/todo--ensure-file (file)
  "Ensure FILE and its parent directory exist with Org headers."
  (let ((dir (file-name-directory file)))
    (when (and dir (not (file-directory-p dir)))
      (make-directory dir t)))
  (unless (file-exists-p file)
    (with-temp-file file
      (insert "#+TITLE: Todo List\n")
      (insert "#+TODO: TODO NEXT WAITING SOMEDAY | DONE CANCELED\n\n"))))

(defun ai/todo--get-context-info ()
  "Get current context information for the AI."
  (let* ((current-time (format-time-string "%Y-%m-%d %A %H:%M"))
         (clock-info (ai/todo--get-clock-info))
         (file-path ai/todo-file))
    (format "Current date/time: %s
Todo file: %s
%s" current-time file-path clock-info)))

(defun ai/todo--get-clock-info ()
  "Get information about currently clocked task."
  (if (org-clock-is-active)
      (let* ((marker org-clock-marker)
             (buffer (marker-buffer marker))
             (heading (with-current-buffer buffer
                        (save-excursion
                          (goto-char marker)
                          (org-get-heading t t t t)))))
        (format "Currently clocked in: %s (started at %s)"
                heading
                (format-time-string "%H:%M" org-clock-start-time)))
    "No task currently clocked in."))

(defun ai/todo--normalize-datetime (value)
  "Normalize VALUE datetime string in YYYY-MM-DD or YYYY-MM-DD HH:MM format."
  (when value
    (let ((trimmed (string-trim value)))
      (if (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\(?: [0-9]\\{2\\}:[0-9]\\{2\\}\\)?\\'" trimmed)
          trimmed
        (error "Invalid datetime format: %s" value)))))

;; ============================================================================
;; Query / format core
;; ============================================================================

(defun ai/todo--format-timestamp (ts-element)
  "Format org timestamp TS-ELEMENT as <YYYY-MM-DD DDD>, or nil."
  (when ts-element
    (condition-case nil
        (org-timestamp-format ts-element "<%Y-%m-%d %a>")
      (error nil))))

(defun ai/todo--format-priority (priority)
  "Format org PRIORITY (character or string) as \"[#A]\", or nil."
  (cond ((characterp priority) (format "[#%c]" priority))
        ((and (stringp priority) (not (string-empty-p priority)))
         (format "[#%s]" priority))))

(defun ai/todo--entry-fields ()
  "Return a plist describing the org heading at point."
  (let ((element (org-element-at-point)))
    (list :heading (org-get-heading t t t t)
          :todo (org-element-property :todo-keyword element)
          :tags (org-get-tags)
          :priority (org-element-property :priority element)
          :scheduled (org-element-property :scheduled element)
          :deadline (org-element-property :deadline element))))

(defun ai/todo--format-entry (fields)
  "Format FIELDS plist from `ai/todo--entry-fields' as one entry line."
  (let ((heading (plist-get fields :heading))
        (todo (plist-get fields :todo))
        (tags (plist-get fields :tags))
        (priority (ai/todo--format-priority (plist-get fields :priority)))
        (scheduled (ai/todo--format-timestamp (plist-get fields :scheduled)))
        (deadline (ai/todo--format-timestamp (plist-get fields :deadline))))
    (concat
     (format "- [%s] %s" (or todo "TODO") heading)
     (when tags (format " :%s:" (string-join tags ":")))
     (when priority (concat " " priority))
     (when scheduled (format " SCHEDULED: %s" scheduled))
     (when deadline (format " DEADLINE: %s" deadline)))))

(defun ai/todo-query-strings (query &optional file)
  "Run org-ql QUERY on FILE and return formatted entry strings.
FILE defaults to `ai/todo-file'."
  (org-ql-select (ai/todo--resolve-file file) query
    :action (lambda ()
              (ai/todo--format-entry (ai/todo--entry-fields)))))

(defun ai/todo-list-todos-string (&optional query file)
  "Return LLM-formatted string of todos matching org-ql QUERY from FILE.
QUERY defaults to `ai/todo-default-query'.
FILE defaults to `ai/todo-file'."
  (let ((entries (ai/todo-query-strings (or query ai/todo-default-query) file)))
    (if entries
        (string-join entries "\n")
      "No matching entries found.")))

(defun ai/todo-list-todos-with-context (&optional query file context)
  "Generate contextualized todo list for LLM with optional CONTEXT string."
  (concat
   (when context (format "%s\n\n" context))
   "Current Tasks:\n"
   (ai/todo-list-todos-string query file)))

(defun ai/todo-today ()
  "Return active todos for today."
  (ai/todo-list-todos-string
   '(and (not (done)) (not (todo "IDEA")) (ts :on today))))

(defun ai/todo-query (query)
  "Run org-ql QUERY sexp string against `ai/todo-file'.
Return the formatted matches, or an \"ERROR: ...\" string describing bad
input so the calling model can correct itself.  Never returns nil."
  (condition-case err
      (let ((parsed (read query)))
        (if (and (consp parsed) (symbolp (car parsed)))
            (ai/todo-list-todos-string parsed)
          (format "ERROR: query must be an org-ql sexp like (and (todo) (tags \"work\")); got %S" parsed)))
    (end-of-file
     "ERROR: query was empty; supply an org-ql sexp like (and (todo) (ts))")
    ((invalid-read-syntax invalid-read)
     (format "ERROR: could not parse query: %s" (error-message-string err)))
    (error
     (format "ERROR: query failed: %s" (error-message-string err)))))

(defun ai/todo-list (&optional query todo-file)
  "List todos from org file using org-ql QUERY string or sexp.
QUERY defaults to all todos.  TODO-FILE defaults to `ai/todo-file'."
  (when (stringp query)
    (setq query (read query)))
  (ai/todo-list-todos-string query todo-file))

;; ============================================================================
;; CRUD and clocking
;; ============================================================================

(defun ai/todo--find-heading-markers (title &optional file)
  "Return markers for exact heading TITLE in FILE."
  (with-current-buffer (find-file-noselect (ai/todo--resolve-file file))
    (unless (derived-mode-p 'org-mode) (org-mode))
    (org-with-wide-buffer
     (goto-char (point-min))
     (let (markers)
       (org-map-entries
        (lambda ()
          (when (string= title (org-get-heading t t t t))
            (push (copy-marker (point-at-bol)) markers)))
        nil 'file)
       (nreverse markers)))))

(defun ai/todo--find-heading-marker (title &optional file)
  "Return the unique marker for exact heading TITLE in FILE.
Signal an error when not found or ambiguous."
  (let ((markers (ai/todo--find-heading-markers title file)))
    (pcase (length markers)
      (0 (error "Todo heading not found: %s" title))
      (1 (car markers))
      (_ (error "Todo heading is ambiguous (%d exact matches): %s"
                (length markers) title)))))

(defun ai/todo-write (title &optional todo-file tags priority deadline scheduled)
  "Write a new todo item to org file.
TITLE is the todo heading text.
TODO-FILE is the target org file path (defaults to `ai/todo-file').
TAGS is a space-separated string of tags.
PRIORITY is A, B, or C.
DEADLINE is a datetime string in YYYY-MM-DD or YYYY-MM-DD HH:MM format.
SCHEDULED is a datetime string in YYYY-MM-DD or YYYY-MM-DD HH:MM format."
  (let* ((file (ai/todo--resolve-file todo-file))
         (tags-list (when tags (split-string tags " " t)))
         (priority-value (and priority (upcase priority)))
         (scheduled-value (ai/todo--normalize-datetime scheduled))
         (deadline-value (ai/todo--normalize-datetime deadline))
         (todo-text (concat "* TODO ")))

    (when (and priority-value (not (member priority-value '("A" "B" "C"))))
      (error "Priority must be one of A, B, or C"))

    ;; Add priority inline if specified
    (when priority-value
      (setq todo-text (concat todo-text "[#" priority-value "] ")))

    ;; Add title
    (setq todo-text (concat todo-text title))

    ;; Add tags if provided
    (when tags-list
      (setq todo-text (concat todo-text " :" (string-join tags-list ":") ":")))

    (ai/todo--ensure-file file)

    ;; Append the todo
    (with-current-buffer (find-file-noselect file)
      (unless (derived-mode-p 'org-mode)
        (org-mode))
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (insert todo-text "\n")

      ;; Planning keywords share one line: org only parses the first
      ;; planning line after a heading.
      (when (or scheduled-value deadline-value)
        (insert
         (concat
          (when scheduled-value (format "SCHEDULED: <%s>" scheduled-value))
          (when (and scheduled-value deadline-value) " ")
          (when deadline-value (format "DEADLINE: <%s>" deadline-value))
          "\n")))

      (insert "\n")
      (save-buffer))

    (format "Added todo '%s' to %s" title file)))

(defun ai/todo-clock-in (todo-title &optional todo-file)
  "Clock in to a todo item by exact title.
TODO-TITLE is the title of the todo to clock in to.
TODO-FILE is the org file path (defaults to `ai/todo-file')."
  (condition-case err
      (let ((marker (ai/todo--find-heading-marker todo-title todo-file)))
        (with-current-buffer (marker-buffer marker)
          (save-excursion
            (goto-char marker)
            (org-clock-in)
            (save-buffer)))
        (format "Clocked in to: %s" todo-title))
    (error (format "ERROR: %s" (error-message-string err)))))

(defun ai/todo-clock-out ()
  "Clock out from the currently active clock."
  (if (org-clock-is-active)
      (progn
        (org-clock-out)
        (format "Clocked out at %s" (format-time-string "%H:%M")))
    "No active clock to clock out from."))

(defun ai/todo-update-state (todo-title new-state &optional todo-file)
  "Update the state of a todo item by exact title.
TODO-TITLE is the title of the todo to update.
NEW-STATE is the new todo state (TODO, DONE, CANCELED, etc.).
TODO-FILE is the org file path (defaults to `ai/todo-file')."
  (condition-case err
      (let ((target-state (upcase new-state)))
        (unless (member target-state ai/todo-states)
          (error "Invalid todo state: %s" new-state))
        (let ((marker (ai/todo--find-heading-marker todo-title todo-file))
              (old-state nil))
          (with-current-buffer (marker-buffer marker)
            (save-excursion
              (goto-char marker)
              (setq old-state (org-get-todo-state))
              (org-todo target-state)
              (save-buffer)))
          (format "Updated '%s' from %s to %s"
                  todo-title
                  (if (stringp old-state)
                      (substring-no-properties old-state)
                    "<none>")
                  target-state)))
    (error (format "ERROR: %s" (error-message-string err)))))

(defun ai/todo-get-context ()
  "Get current context about todos and time for the AI."
  (ai/todo--get-context-info))

;; ============================================================================
;; Tool Definitions
;; ============================================================================

(defvar ai/todo-tools nil
  "Tool names used by todo-agent preset.")

(ai/gptel-register-tool
 "write_todo" #'ai/todo-write "productivity"
 "Create a new todo item in an org file.
Writes a new TODO heading with optional tags, priority, deadline, and scheduled date/time.

CRITICAL FORMATTING RULES:
1. Title: Keep concise, descriptive, NO temporal words (tonight, urgent, asap, etc.)
2. Tags: Use ONLY categorical tags (work, personal, project-name). NO temporal tags.
3. Scheduled: Use datetime WITH TIME for specific reminders (YYYY-MM-DD HH:MM)
4. Priority: Use A/B/C to indicate urgency instead of words like 'urgent'

Creates the todo file if it doesn't exist. Returns confirmation of the created todo."
 :args '((:name "title"
           :type string
           :description "The todo item title/heading text. Keep it concise and descriptive. Do NOT include temporal information like 'tonight', 'tomorrow', 'urgent' in the title - use scheduled/deadline fields instead.")
          (:name "todo_file"
           :type string
           :optional t
           :description "Path to the todo org file. Only use this when the user tells you the file path. Defaults to user's selected file")
          (:name "tags"
           :type string
           :optional t
           :description "Space-separated tags to add to the todo item. Use ONLY meaningful category tags like 'work', 'personal', 'project-name'. Do NOT use temporal tags like 'tonight', 'urgent', 'asap' - use scheduled times and priorities instead.")
          (:name "priority"
           :type string
           :optional t
           :enum ["A" "B" "C"]
           :description "Priority level: A (highest), B (medium), or C (lowest)")
          (:name "deadline"
           :type string
           :optional t
           :description "Deadline datetime in format YYYY-MM-DD or YYYY-MM-DD HH:MM (24-hour time). Example: '2025-10-28 23:59' for deadline at 11:59 PM")
          (:name "scheduled"
           :type string
           :optional t
           :description "Scheduled datetime in format YYYY-MM-DD or YYYY-MM-DD HH:MM (24-hour time). This is when the user should START or be REMINDED about the task. Examples: '2025-10-28 21:00' for 9 PM tonight, '2025-10-30 07:00' for 7 AM on the 30th."))
 :include t
 :tools 'ai/todo-tools)

(ai/gptel-register-tool
 "list_todos" #'ai/todo-list "productivity"
 "List and query todo items from an org file using org-ql.
Returns a formatted list of matching todo items with their status, tags, priority, and dates.
Supports powerful org-ql queries to filter todos by status, tags, dates, priorities, etc."
 :args '((:name "query"
           :type string
           :optional t
           :description "org-ql query as a string (e.g., '(todo)' for all todos, '(and (todo) (tags \"work\"))' for work todos, '(deadline :to today)' for items due today). Defaults to listing all todos.")
          (:name "todo_file"
           :type string
           :optional t
           :description "Path to the todo org file. Only use this when the user tells you the file path. Defaults to user's selected file"))
 :include t
 :tools 'ai/todo-tools)

(ai/gptel-register-tool
 "clock_in_todo" #'ai/todo-clock-in "productivity"
 "Clock in to a specific todo item by its title.
Finds the todo item in the org file and starts org-mode time tracking for that task.
Returns confirmation when successfully clocked in."
 :args '((:name "todo_title"
           :type string
           :description "The exact title of the todo item to clock in to")
          (:name "todo_file"
           :type string
           :optional t
           :description "Path to the todo org file. Only use this when the user tells you the file path. Defaults to user's selected file"))
 :include t
 :tools 'ai/todo-tools)

(ai/gptel-register-tool
 "clock_out_todo" #'ai/todo-clock-out "productivity"
 "Clock out from the currently active org-mode clock.
Stops time tracking for the current task and records the time spent.
Returns confirmation with the clock-out time."
 :include t
 :tools 'ai/todo-tools)

(ai/gptel-register-tool
 "update_todo_state" #'ai/todo-update-state "productivity"
 "Update the state of a todo item by finding its exact title and changing the TODO keyword.
States: TODO (not started), NEXT (ready to work on), WAITING (blocked/waiting), SOMEDAY (maybe later), DONE (completed), CANCELED (won't do).
Returns confirmation of the state change."
 :args '((:name "todo_title"
           :type string
           :description "The exact title of the todo item to update")
          (:name "new_state"
           :type string
           :enum ["TODO" "NEXT" "DONE" "CANCELED" "WAITING" "SOMEDAY"]
           :description "The new todo state")
          (:name "todo_file"
           :type string
           :optional t
           :description "Path to the todo org file. Only use this when the user tells you the file path. Defaults to user's selected file"))
 :include t
 :tools 'ai/todo-tools)

(ai/gptel-register-tool
 "get_todo_context" #'ai/todo-get-context "productivity"
 "Get current date, time, and clock status.
Returns the current date/time, todo file location, and information about any currently clocked-in task.
Call this at the start of conversations to understand the current context."
 :include t
 :tools 'ai/todo-tools)

(ai/gptel-register-tool
 "todo_query" #'ai/todo-query "productivity"
 "Run an org-ql query sexp against the user's todo file and return formatted matches.

QUERY is one org-ql sexp passed as a string; strings inside it use double quotes.

Common predicates:
- (todo) - any TODO item
- (todo \"NEXT\" \"WAITING\") - specific TODO states
- (done) - completed items
- (tags \"project\" \"urgent\") - items with these tags
- (priority \"A\") or (priority >= \"B\") - by priority
- (deadline :to 7) - deadline within 7 days
- (scheduled :to 3) - scheduled within 3 days
- (ts :from -7 :to 0) - timestamped in last 7 days
- (heading \"pattern\") - heading matches pattern
- (level 2) - specific outline level

Examples:
- (and (todo) (tags \"project\")) - active todos tagged 'project'
- (or (priority \"A\") (deadline :to 3)) - high priority or due soon
- (and (todo \"NEXT\") (not (tags \"someday\"))) - NEXT items not marked someday
- (todo) - all TODO items

Returns \"ERROR: ...\" on bad input so you can fix the query and retry."
 :args '((:name "query"
           :type string
           :description "org-ql query sexp as a string, e.g. \"(and (todo) (tags \\\"work\\\"))\""))
 :include t
 :tools 'ai/todo-tools)

(ai/gptel-register-tool
 "todo_today" #'ai/todo-today "productivity"
 "Return the active todos scheduled or timestamped for today only."
 :include t
 :tools 'ai/todo-tools)

(setq ai/todo-tools
      (append ai/todo-tools
              '("todo_read"
                "todo_edit"
                "todo_multi_edit"
                "todo_replace_subtree"
                "todo_search_replace"
                "apply_todo_patch")))

;; ============================================================================
;; System Prompt
;; ============================================================================

(defconst ai/todo-system-prompt
  "You are a helpful AI assistant for managing org-mode todos.

CRITICAL ORG-MODE FORMATTING RULES:
1. ALWAYS call get_todo_context() FIRST to know the current date/time, always account for existing task and work around it.
2. Use proper org-mode TODO states: TODO, NEXT, WAITING, SOMEDAY, DONE, CANCELED
   - TODO: Tasks not yet started
   - NEXT: Tasks ready to work on immediately
   - WAITING: Tasks blocked or waiting on something
   - SOMEDAY: Tasks to do eventually
   - DONE: Completed tasks
   - CANCELED: Tasks that won't be done

3. TITLE FORMATTING:
   - Keep titles concise and descriptive
   - NEVER include temporal information in titles (NO 'tonight', 'tomorrow', 'urgent', 'ASAP', etc.)
   - NEVER include time information in titles (NO '7-2pm', '9pm', etc.)
   - Good: 'Finish AI todo system', 'Work on Prolog', 'Review code'
   - Bad: 'Finish AI todo system - TONIGHT', 'Work on Prolog URGENT', 'Review code ASAP'

4. TAG USAGE:
   - Use ONLY categorical/topic tags: 'work', 'personal', 'project-name', 'coding', 'meeting'
   - NEVER use temporal tags: NO 'tonight', 'urgent', 'asap', 'tomorrow', 'today'
   - NEVER use time-based tags: NO 'morning', 'evening', '7pm'
   - Good tags: 'ai_development', 'prolog_programming', 'work_schedule'
   - Bad tags: 'tonight', 'urgent', 'asap', '7-2pm' '-' 'work-schedule'

5. DATETIME FORMATTING:
   - ALWAYS include TIME when the user specifies or implies a specific time
   - Format: YYYY-MM-DD HH:MM (24-hour time)
   - SCHEDULED: When to START or be REMINDED
   - DEADLINE: When it must be DONE BY
   - Examples:
     * 'tonight at 9pm' -> scheduled: '2025-10-28 21:00'
     * 'tomorrow morning at 7am' -> scheduled: '2025-10-29 07:00'
     * 'by Friday 5pm' -> deadline: '2025-11-01 17:00'
     * '7-2pm shift' -> scheduled: '2025-10-30 07:00'

6. PRIORITY USAGE:
   - Use [#A], [#B], [#C] for urgency instead of words
   - A = High priority / urgent
   - B = Medium priority
   - C = Low priority

CORRECT EXAMPLES:
User says: \"Add todo: Finish AI system tonight at 9pm, high priority, tag it ai and development\"
You create:
  title: 'Finish AI todo system'
  tags: 'ai development'
  scheduled: '2025-10-28 21:00'
  priority: 'A'

User says: \"Remind me to start work at 7am on Wednesday\"
You create:
  title: 'Start work'
  tags: 'work'
  scheduled: '2025-10-30 07:00'
  priority: 'A'

User says: \"I need to finish the report by Friday evening, it's urgent\"
You create:
  title: 'Finish report'
  tags: 'work'
  deadline: '2025-11-01 18:00'
  priority: 'A'

INCORRECT EXAMPLES (DO NOT DO THIS):
- title: 'Finish AI system - TONIGHT', tags: 'ai development tonight urgent'
- title: 'Start work 7-2pm', tags: 'work morning 7am'
- title: 'Report URGENT', scheduled: '2025-10-28' (missing time)

Remember: ALL temporal information goes in scheduled/deadline fields WITH TIMES, NOT in titles or tags!

You have access to tools for creating, listing, querying, and editing todos, and managing time tracking.
List the current open todos (todo_today, todo_query, or list_todos) before creating new ones; if a matching
todo exists, edit it instead.  For edits, prefer: todo_read -> todo_edit (or todo_multi_edit).
Use todo_search_replace for scoped all-occurrence updates inside a todo heading.
Use todo_replace_subtree to rewrite a whole subtree and apply_todo_patch only for complex multiline changes.
All editing tools accept a preview flag that returns a unified diff without writing.")

;; ============================================================================
;; Preset
;; ============================================================================

(gptel-make-preset 'todo-agent
  :description "Manage todos, clock in and out, with date/time awareness"
  :backend (ai/llm-openrouter-backend :stream t :name "OpenRouter")
  :model (ai/llm-resolve-model)
  :system ai/todo-system-prompt
  :stream t
  :tools ai/todo-tools
  :temperature 1.0
  :max-tokens nil
  :use-context 'system
  :track-media nil
  :include-reasoning t)

;; ============================================================================
;; Main Interface Functions
;; ============================================================================

;;;###autoload
(defun ai/todo-quick-add (input)
  "Quick add todos using natural language INPUT.
Creates todos, sets priorities, schedules, and deadlines based on the input.
Example: 'Add todo: write report by Friday, high priority'"
  (interactive "sQuick add todo: ")
  (let* ((gptel-default-preset 'todo-agent)
         (backend (ai/llm-openrouter-backend :stream nil :name "OpenRouter"))
         (gptel-backend backend)
         (gptel-model (ai/llm-resolve-model)))
    (message "Processing: %s" input)
    (gptel-request
        (format "%s\n\nPlease execute the necessary tool calls to complete this request. After calling tools, confirm what was created." input)
      :system ai/todo-system-prompt
      :tools ai/todo-tools
      :callback (lambda (response info)
                  (if response
                      (message "✓ Done: %s" response)
                    (message "Error: %s" (plist-get info :status)))))))

;;;###autoload
(defun ai/todo-chat ()
  "Start an interactive chat session with the AI todo assistant.
Use this for complex todo management, planning, and time tracking."
  (interactive)
  (let* ((buffer-name "*AI Todo Chat*")
         (buffer (get-buffer-create buffer-name))
         (backend (ai/llm-openrouter-backend :stream t :name "OpenRouter")))
    (with-current-buffer buffer
      (unless (eq major-mode 'org-mode)
        (org-mode))
      (goto-char (point-max))
      (unless (bobp)
        (insert "\n\n"))
      (insert "* AI Todo Session - " (format-time-string "%Y-%m-%d %H:%M") "\n\n")
      (insert "Hello! I'm your AI todo assistant. I can help you:\n")
      (insert "- Create and manage todos\n")
      (insert "- Set priorities, deadlines, and schedules\n")
      (insert "- Track time with clock in/out\n")
      (insert "- Create reminders for events\n")
      (insert "- Update task states (TODO, NEXT, WAITING, DONE, etc.)\n\n")
      (insert "What would you like to do?\n\n")
      ;; Set up gptel with tools
      (setq-local gptel-backend backend)
      (setq-local gptel-model (ai/llm-resolve-model))
      (setq-local gptel--system-message ai/todo-system-prompt)
      (setq-local gptel-tools ai/todo-tools))
    (switch-to-buffer buffer)
    (goto-char (point-max))
    (gptel-mode 1)
    (message "AI Todo Chat started. Type your message and press C-c RET to send.")))

;;;###autoload
(defun ai/todo-process-with-ai (input)
  "Process INPUT with AI and execute the resulting todo operations.
This is a synchronous version that waits for the response."
  (interactive "sWhat do you want to do? ")
  (let* ((backend (ai/llm-openrouter-backend :stream nil :name "OpenRouter"))
         (gptel-backend backend)
         (gptel-model (ai/llm-resolve-model))
         (response-received nil)
         (response-text nil))
    (message "Processing: %s" input)
    (gptel-request
        (format "%s\n\nPlease execute the necessary tool calls to complete this request. After calling tools, confirm what was created." input)
      :system ai/todo-system-prompt
      :tools ai/todo-tools
      :callback
      (lambda (response info)
        (setq response-text response)
        (setq response-received t)))
    ;; Wait for response (with timeout)
    (let ((max-wait 60)
          (waited 0))
      (while (and (not response-received) (< waited max-wait))
        (sleep-for 0.1)
        (setq waited (+ waited 0.1))))
    (if response-text
        (progn
          (message "✓ Done: %s" response-text)
          response-text)
      (message "No response received from AI")
      nil)))

;; ============================================================================
;; Utility Functions
;; ============================================================================

;;;###autoload
(defun ai/todo-show-file ()
  "Open the todo file in a buffer."
  (interactive)
  (find-file ai/todo-file))

;;;###autoload
(defun ai/todo-show-agenda ()
  "Show org-agenda for the todo file."
  (interactive)
  (let ((org-agenda-files (list ai/todo-file)))
    (org-agenda nil "a")))

(provide 'ai-todo)
;;; ai-todo.el ends here
