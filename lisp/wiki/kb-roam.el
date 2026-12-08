;;; kb-roam.el --- audited Org-roam ingestion and publishing -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'json)
(require 'org)
(require 'org-id)
(require 'ox-html)
(require 'seq)
(require 'subr-x)

(defconst kb-roam-metadata-schema "org-roam-meta/v1")
(defconst kb-roam-generic-tags
  '("ai" "misc" "note" "notes" "general" "stuff" "thing" "things" "todo" "todos" "kb"))
(defconst kb-roam-reserved-tags '("private" "noexport"))

(defun kb-roam--env (name fallback)
  (let ((value (getenv name)))
    (if (and value (not (string-empty-p value))) value fallback)))

(defun kb-roam-root ()
  (file-name-as-directory
   (expand-file-name
    (kb-roam--env "KB_ROAM_ROOT"
                  (kb-roam--env "GPT_TODOS_NOTES_DIR" "~/Documents/Notes/org")))))

(defun kb-roam-publish-root ()
  (file-name-as-directory
   (expand-file-name
    (kb-roam--env "KB_ROAM_PUBLISH_ROOT" "~/.local/state/kb-roam/site"))))

(defun kb-roam--slug (value)
  (let* ((down (downcase (string-trim value)))
         (slug (replace-regexp-in-string "[^[:alnum:]]+" "-" down)))
    (string-trim slug "-" "-")))

(defun kb-roam--normalize-tag (tag)
  (let* ((down (downcase (string-trim tag)))
         (norm (replace-regexp-in-string "[^[:alnum:]_-]+" "_" down)))
    (string-trim norm "_" "_")))

(defun kb-roam--split-tags (value)
  (delete-dups
   (seq-filter
    (lambda (x) (not (string-empty-p x)))
    (mapcar #'kb-roam--normalize-tag
            (split-string (or value "") "[,[:space:]]+" t)))))

(defun kb-roam--topical-tags (tags)
  (seq-remove
   (lambda (tag)
     (or (member tag kb-roam-generic-tags)
         (member tag kb-roam-reserved-tags)
         (string-prefix-p "ai_" tag)))
   tags))

(defun kb-roam--validate-tags (tags)
  (let ((topic (kb-roam--topical-tags tags)))
    (when (< (length topic) 2)
      (error "Need at least two specific topical tags; got %S" tags))
    (when (> (length topic) 8)
      (error "Too many topical tags; maximum is 8"))
    tags))

(defun kb-roam--ai-tag ()
  (concat "ai_" (substring (secure-hash 'sha256 (org-id-new)) 0 16)))

(defun kb-roam--keyword (name)
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search t))
      (when (re-search-forward
             (format "^#\\+%s:[ \t]*\\(.*\\)$" (regexp-quote name))
             nil t)
        (string-trim (match-string-no-properties 1))))))

(defun kb-roam--filetags ()
  (kb-roam--split-tags
   (replace-regexp-in-string ":" " " (or (kb-roam--keyword "FILETAGS") ""))))

(defun kb-roam--file-visibility ()
  (let ((explicit (downcase (or (kb-roam--keyword "ROAM_VISIBILITY") "")))
        (legacy (downcase (or (kb-roam--keyword "PUBLISH") "")))
        (private-keyword (kb-roam--bool-keyword "PRIVATE"))
        (private-tag (member "private" (kb-roam--filetags))))
    (cond
     ((or private-keyword private-tag) "private")
     ((member explicit '("public" "private" "unlisted")) explicit)
     ((member legacy '("t" "true" "yes" "public")) "public")
     (t "private"))))

(defun kb-roam--bool-keyword (name)
  (member (downcase (or (kb-roam--keyword name) ""))
          '("t" "true" "yes" "1")))

(defun kb-roam--effective-heading-visibility ()
  (if (or (member "private" (org-get-tags nil t))
          (member "noexport" (org-get-tags nil t))
          (member (downcase (or (org-entry-get nil "PRIVATE" 'inherit) ""))
                  '("t" "true" "yes" "1"))
          (string= "private"
                   (downcase (or (org-entry-get nil "VISIBILITY" 'inherit) ""))))
      "private"
    "public"))

(defun kb-roam--note-path (title kind)
  (let* ((now (current-time))
         (year (format-time-string "%Y" now))
         (month (format-time-string "%m" now))
         (stamp (format-time-string "%Y%m%dT%H%M%S" now))
         (base (if (string= kind "session") "ai/sessions" "kb"))
         (dir (expand-file-name (format "%s/%s/%s" base year month) (kb-roam-root))))
    (make-directory dir t)
    (expand-file-name (format "%s-%s.org" stamp (kb-roam--slug title)) dir)))

(defun kb-roam-write-note (title body tags kind source visibility ai-generated &optional session-id)
  (setq tags (kb-roam--validate-tags tags))
  (let* ((ai-tag (when ai-generated (kb-roam--ai-tag)))
         (all-tags (append (when ai-generated (list "ai" ai-tag)) tags))
         (path (kb-roam--note-path title kind))
         (id (org-id-new))
         (now (format-time-string "[%Y-%m-%d %a %H:%M]")))
    (with-temp-file path
      (insert ":PROPERTIES:\n:ID: " id "\n:END:\n")
      (insert "#+TITLE: " title "\n")
      (insert "#+CREATED: " now "\n#+LAST_MODIFIED: " now "\n")
      (insert "#+ROAM_SCHEMA: " kb-roam-metadata-schema "\n")
      (insert "#+ROAM_KIND: " kind "\n#+ROAM_VISIBILITY: " visibility "\n")
      (insert "#+CENSOR_PROFILE: strict\n")
      (when (and source (not (string-empty-p source))) (insert "#+SOURCE: " source "\n"))
      (when ai-generated
        (insert "#+AI_GENERATED: t\n#+AI_TAG: " ai-tag "\n")
        (when session-id (insert "#+AI_SESSION_ID: " session-id "\n")))
      (insert "#+FILETAGS: :" (string-join all-tags ":") ":\n\n")
      (insert body)
      (unless (string-suffix-p "\n" body) (insert "\n")))
    (when (fboundp 'org-roam-db-sync) (ignore-errors (org-roam-db-sync)))
    path))

(defun kb-roam--document-path (relative)
  "Resolve an Org RELATIVE path beneath the configured root, without symlinks."
  (when (or (file-name-absolute-p relative)
            (not (string-suffix-p ".org" relative))
            (member ".." (split-string relative "/" t)))
    (error "Expected a root-relative .org path"))
  (let* ((root (file-name-as-directory (file-truename (kb-roam-root))))
         (path root))
    (dolist (part (split-string relative "/" t))
      (setq path (expand-file-name part path))
      (when (file-symlink-p path) (error "Symlink in document path: %s" path)))
    (unless (string-prefix-p root path) (error "Document escapes root"))
    path))

(defun kb-roam--document-text (path)
  (when (file-exists-p path)
    (with-temp-buffer (insert-file-contents path) (buffer-string))))

(defun kb-roam--document-id (text)
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (when (looking-at ":PROPERTIES:\n:ID:[ \t]*\\([^\n]+\\)\n:END:")
      (string-trim (match-string 1)))))

(defun kb-roam-write-document (relative document source expected)
  "Audit and atomically write a complete repository Org DOCUMENT.
RELATIVE is below KB_ROAM_ROOT; SOURCE must identify concrete provenance.
EXPECTED is `absent' for creation or the SHA256 of the previous UTF-8 text.
Updates preserve the file ID and existing AI tag.  Metadata is stamped by
this writer; missing visibility defaults to private.  This API does not
grant publication or design approval.  Cooperative Emacs file locking and
an expected-content check prevent stale updates; hostile filesystem races
against the same user are outside this local-writer boundary."
  (unless (and (stringp source) (not (string-empty-p source))
               (not (string-match-p "[\n\r]" source)))
    (error "Concrete single-line source provenance is required"))
  (let* ((path (kb-roam--document-path relative))
         (old (kb-roam--document-text path))
         (id (kb-roam--document-id document))
         (old-id (and old (kb-roam--document-id old)))
         (old-tag (and old (with-temp-buffer (insert old) (kb-roam--keyword "AI_TAG"))))
         (tag (or old-tag (kb-roam--ai-tag)))
         text temporary)
    (unless (and id (not (string-empty-p id))) (error "Document needs a file ID"))
    (when (and old-id (not (equal old-id id))) (error "Cannot change the file ID"))
    (unless (if old (equal expected (secure-hash 'sha256 old)) (equal expected "absent"))
      (error "Document changed or creation would overwrite an existing file"))
    (when-let* ((buffer (get-file-buffer path)))
      (when (buffer-modified-p buffer) (error "Unsaved editor buffer: %s" path)))
    (with-temp-buffer
      (insert document)
      (let* ((header-end (or (save-excursion (goto-char (point-min))
                                           (when (re-search-forward "^\\* " nil t)
                                             (match-beginning 0)))
                             (point-max)))
             (tags (save-restriction (narrow-to-region (point-min) header-end)
                                    (kb-roam--filetags)))
             (incoming (kb-roam--keyword "AI_TAG")))
        (when (and old-tag (not (equal old-tag incoming)))
          (error "Cannot change or remove the existing AI tag"))
        (kb-roam--validate-tags tags)
        (save-restriction
          (narrow-to-region (point-min) header-end)
          (dolist (name '("TITLE" "FILETAGS" "AI_TAG" "AI_GENERATED" "ROAM_VISIBILITY" "ROAM_SCHEMA" "CENSOR_PROFILE" "SOURCE"))
            (goto-char (point-min))
            (let ((case-fold-search t) (count 0))
              (while (re-search-forward (concat "^#\\+" name ":") nil t)
                (cl-incf count))
              (when (> count 1) (error "Duplicate metadata: %s" name))))
          (unless (kb-roam--keyword "TITLE") (error "Document needs a title"))
          (let ((visibility (or (kb-roam--keyword "ROAM_VISIBILITY") "private")))
            (unless (member visibility '("private" "public" "unlisted"))
              (error "Invalid visibility"))
            (dolist (entry `(("AI_GENERATED" . "t") ("AI_TAG" . ,tag)
                             ("ROAM_SCHEMA" . ,kb-roam-metadata-schema)
                             ("ROAM_KIND" . ,(or (kb-roam--keyword "ROAM_KIND") "note"))
                             ("ROAM_VISIBILITY" . ,visibility)
                             ("CENSOR_PROFILE" . "strict")
                             ("SOURCE" . ,(let ((prior (if old
                                                           (with-temp-buffer (insert old) (kb-roam--keyword "SOURCE"))
                                                         (kb-roam--keyword "SOURCE"))))
                                            (if (and prior (not (equal prior source)))
                                                (concat prior "; " source) source)))
                             ("FILETAGS" . ,(concat ":" (string-join
                                (append (list "ai" tag)
                                        (seq-remove (lambda (item) (or (equal item "ai")
                                                                      (string-prefix-p "ai_" item))) tags)) ":") ":"))))
              (goto-char (point-min))
              (let ((case-fold-search t)
                    (line (concat "#+" (car entry) ": " (cdr entry))))
                (if (re-search-forward (concat "^#\\+" (car entry) ":[^\n]*") nil t)
                    (replace-match line t t)
                  (goto-char (point-max))
                  (unless (bolp) (insert "\n"))
                  (insert line "\n")))))))
      (setq text (buffer-string)))
    (make-directory (file-name-directory path) t)
    (unwind-protect
        (progn
          (lock-file path)
          (unless (equal old (kb-roam--document-text path)) (error "Concurrent document change"))
          (setq temporary (make-temp-file (expand-file-name ".kb-write-" (file-name-directory path))))
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region text nil temporary nil 'silent))
          (when (file-exists-p path) (set-file-modes temporary (file-modes path)))
          (rename-file temporary path (and old t))
          path)
      (when (and temporary (file-exists-p temporary)) (delete-file temporary))
      (unlock-file path))))

(defun kb-roam-cli-write-document ()
  (kb-roam-write-document
   (kb-roam--env "KB_ROAM_PATH" "")
   (with-temp-buffer
     (insert-file-contents (kb-roam--env "KB_ROAM_DOCUMENT_FILE" ""))
     (buffer-string))
   (kb-roam--env "KB_ROAM_SOURCE" "")
   (kb-roam--env "KB_ROAM_EXPECTED_SHA256" "")))

(defun kb-roam-cli-ingest ()
  (let* ((title (kb-roam--env "KB_ROAM_TITLE" ""))
         (tags (kb-roam--split-tags (kb-roam--env "KB_ROAM_TAGS" "")))
         (body-file (kb-roam--env "KB_ROAM_BODY_FILE" ""))
         (kind (kb-roam--env "KB_ROAM_KIND" "note"))
         (source (kb-roam--env "KB_ROAM_SOURCE" ""))
         (visibility (kb-roam--env "KB_ROAM_VISIBILITY" "private"))
         (ai-generated (string= (downcase (kb-roam--env "KB_ROAM_AI" "false")) "true")))
    (when (string-empty-p title) (error "KB_ROAM_TITLE is required"))
    (unless (member visibility '("private" "public" "unlisted")) (error "Invalid visibility %s" visibility))
    (unless (file-readable-p body-file) (error "Unreadable KB_ROAM_BODY_FILE"))
    (kb-roam-write-note title
                        (with-temp-buffer (insert-file-contents body-file) (buffer-string))
                        tags kind source visibility ai-generated)))

(defun kb-roam-cli-session-export ()
  (let* ((session-id (kb-roam--env "KB_ROAM_SESSION_ID" ""))
         (json-file (kb-roam--env "KB_ROAM_SESSION_JSON" "")))
    (when (string-empty-p session-id) (error "KB_ROAM_SESSION_ID is required"))
    (unless (file-readable-p json-file) (error "Unreadable session JSON"))
    (let* ((raw (with-temp-buffer (insert-file-contents json-file) (buffer-string)))
           (title (format "OpenCode session %s" session-id))
           (body (concat "* Sanitized OpenCode session export\n\n#+begin_src json :exports code\n"
                         raw (unless (string-suffix-p "\n" raw) "\n") "#+end_src\n")))
      (kb-roam-write-note title body '("opencode" "session") "session"
                          (concat "opencode:" session-id) "private" t session-id))))

;;; Session sync (kblog)
;;
;; Every OpenCode session becomes ONE Org document at a deterministic path
;; (ai/sessions/YYYY/MM/<stamp>-<session-id>.org) that is updated in place at
;; each end-of-turn through `kb-roam-write-document'.  The document carries
;; the session id as its Org ID, so the file is addressable, idempotent, and
;; private by default.  Reasoning parts are never serialized.

(defconst kb-roam-session-max-messages 300)
(defconst kb-roam-session-user-cap 8000)
(defconst kb-roam-session-text-cap 6000)
(defconst kb-roam-session-input-cap 240)

(defun kb-roam--session-json (json-file)
  (json-parse-string
   (with-temp-buffer (insert-file-contents json-file) (buffer-string))
   :object-type 'alist :array-type 'list :null-object nil :false-object nil))

(defun kb-roam--session-time (ms fmt)
  (format-time-string fmt (/ (float ms) 1000.0)))

(defun kb-roam--session-single-line (value cap)
  (let ((flat (string-trim (replace-regexp-in-string "[\r\n\t ]+" " " (or value "")))))
    (if (> (length flat) cap) (concat (substring flat 0 cap) " …") flat)))

(defun kb-roam--session-escape-src (text)
  "Escape TEXT for verbatim inclusion in a source block (org comma rule)."
  (with-temp-buffer
    (insert (or text ""))
    (goto-char (point-min))
    (while (not (eobp))
      (when (looking-at ",*\\(?:\\*\\|#\\+\\)") (insert ","))
      (forward-line 1))
    (buffer-string)))

(defun kb-roam--session-src-block (text)
  (concat "#+begin_src text\n"
          (kb-roam--session-escape-src text)
          (unless (string-suffix-p "\n" (or text "")) "\n")
          "#+end_src\n"))

(defun kb-roam--session-cap (text cap)
  (if (> (length text) cap)
      (concat (substring text 0 cap) "\n… [truncated]")
    text))

(defun kb-roam--session-input-head (input)
  "One-line head of a tool call input for the transcript."
  (let* ((preferred '(command file_path path query pattern url
                      description id name))
         (head (or (seq-some
                    (lambda (key)
                      (let ((value (and (listp input) (alist-get key input))))
                        (when (stringp value) value)))
                    preferred)
                   (and input (not (seq-empty-p input)) (json-encode input)))))
    (kb-roam--session-single-line head kb-roam-session-input-cap)))

(defun kb-roam--session-model-id (model)
  (if (or (stringp model) (not model))
      (or model "?")
    (format "%s/%s" (or (alist-get 'providerID model) "?")
            (or (alist-get 'id model) "?"))))

(defun kb-roam--session-message-heading (message)
  (let* ((created (alist-get 'created (alist-get 'time message)))
         (stamp (if (numberp created)
                    (kb-roam--session-time created "[%H:%M]")
                  "[?]")))
    (pcase (alist-get 'type message)
      ("user" (format "** %s User" stamp))
      ("assistant"
       (format "** %s Assistant %s (%s)"
               stamp
               (or (alist-get 'agent message) "build")
               (kb-roam--session-model-id (alist-get 'model message))))
      (_ (format "** %s %s" stamp (or (alist-get 'type message) "message"))))))

(defun kb-roam--session-render-user (message)
  "Render an exported user message body (without its heading)."
  (let ((out ""))
    (let ((text (alist-get 'text message)))
      (when (stringp text)
        (setq out (concat
                   out
                   (kb-roam--session-src-block
                    (kb-roam--session-cap text kb-roam-session-user-cap))
                   "\n"))))
    (let ((files (append (alist-get 'files message) nil)))
      (when files
        (setq out (concat
                   out
                   (format "- attached: %s\n"
                           (string-join
                            (mapcar (lambda (f)
                                      (if (stringp f) (format "~%s~" f) "?"))
                                    files)
                            ", "))))))
    out))

(defun kb-roam--session-render-tool (part)
  "Render one exported tool part as a transcript list entry."
  (let* ((state (alist-get 'state part))
         (input (and (listp state) (alist-get 'input state)))
         (status (or (and (listp state) (alist-get 'status state)) "?"))
         (head (kb-roam--session-input-head input)))
    (format "- =%s= %s → %s\n"
            (or (alist-get 'name part) "tool")
            (if (string-empty-p head) "" (format "~%s~" head))
            status)))

(defun kb-roam--session-render-assistant (message)
  "Render an exported assistant message body (without its heading).
Text parts become source blocks; tool parts become one-line entries.
Reasoning parts are deliberately never serialized."
  (let ((chunks "")
        (tool-count 0))
    (dolist (part (append (alist-get 'content message) nil))
      (let ((kind (alist-get 'type part)))
        (cond
         ((equal kind "text")
          (let ((text (alist-get 'text part)))
            (when (and (stringp text) (not (string-empty-p text)))
              (setq chunks
                    (concat chunks
                            (kb-roam--session-src-block
                             (kb-roam--session-cap text kb-roam-session-text-cap))
                            "
")))))
         ((equal kind "tool")
          (setq tool-count (1+ tool-count))
          (setq chunks (concat chunks (kb-roam--session-render-tool part)))))))
    (when (> tool-count 0)
      (setq chunks (concat (format "- %d tool call(s)
" tool-count) chunks)))
    (unless (string-empty-p chunks)
      (setq chunks (concat chunks "
")))
    chunks))

(defun kb-roam--session-render-message (message)
  "Render one exported message as an Org string (heading + body)."
  (let ((heading (concat (kb-roam--session-message-heading message) "\n"))
        (body (pcase (alist-get 'type message)
                ("user" (kb-roam--session-render-user message))
                ("assistant" (kb-roam--session-render-assistant message))
                (_ ""))))
    (if (string-empty-p body) heading (concat heading body "\n"))))

(defun kb-roam-session-document (session-id json-file)
  "Build the syncable session plist (:text :relative) from an export JSON.
Signals `kb-roam-session-empty' when the export has no user turns."
  (let* ((data (kb-roam--session-json json-file))
         (info (or (alist-get 'info data) data))
         (messages (append (or (alist-get 'messages data) nil)))
         (session-id (or (and info (alist-get 'id info)) session-id))
         (created (alist-get 'created (alist-get 'time info)))
         (updated (alist-get 'updated (alist-get 'time info)))
         (stamp-base (or (and (numberp created) created)
                         (and (numberp updated) updated) 0))
         (relative (format "ai/sessions/%s/%s/%s-%s.org"
                           (kb-roam--session-time stamp-base "%Y")
                           (kb-roam--session-time stamp-base "%m")
                           (kb-roam--session-time stamp-base "%Y%m%d")
                           session-id))
         (title (kb-roam--session-single-line (alist-get 'title info) 80))
         (directory (or (and info (alist-get 'directory (alist-get 'location info)))
                        ""))
         (project-tag (kb-roam--normalize-tag
                       (directory-file-name (file-name-as-directory directory))))
         (agent (or (alist-get 'agent info) "build"))
         (cost (alist-get 'cost info))
         (tool-total (apply #'+ (mapcar
                                 (lambda (m)
                                   (seq-count
                                    (lambda (p)
                                      (equal (alist-get 'type p) "tool"))
                                    (append (alist-get 'content m) nil)))
                                 messages)))
         (elided (> (length messages) kb-roam-session-max-messages))
         (messages (if elided
                       (last messages kb-roam-session-max-messages)
                     messages))
         (user-count (seq-count (lambda (m) (equal (alist-get 'type m) "user"))
                                messages)))
    (when (zerop user-count)
      (error "Session %s has no user turns; nothing to serialize" session-id))
    (let* ((tags (string-join (delq nil (list "opencode" "session"
                                              (unless (string-empty-p project-tag)
                                                project-tag)))
                              ":"))
           (transcript (if elided
                           (concat "- Earlier messages elided (kept last "
                                   (number-to-string kb-roam-session-max-messages)
                                   ")\n\n")
                         "")
                       ))
      (list :text (concat
                   ":PROPERTIES:\n:ID: " session-id "\n:END:\n"
                   "#+TITLE: OpenCode session " session-id
                   (unless (string-empty-p title) (concat " — " title)) "\n"
                   "#+FILETAGS: :" tags ":\n"
                   "#+ROAM_KIND: session\n"
                   "#+AI_SESSION_ID: " session-id "\n"
                   "\n"
                   "* Session\n"
                   ":PROPERTIES:\n"
                   ":AI_SESSION_ID: " session-id "\n"
                   (unless (string-empty-p directory)
                     (concat ":PROJECT: " directory "\n"))
                   ":MODEL: " (kb-roam--session-model-id
                              (alist-get 'model info)) "\n"
                   ":AGENT: " agent "\n"
                   (when (numberp created)
                     (concat ":CREATED: "
                             (kb-roam--session-time created "[%Y-%m-%d %a %H:%M]")
                             "\n"))
                   (when (numberp updated)
                     (concat ":UPDATED: "
                             (kb-roam--session-time updated "[%Y-%m-%d %a %H:%M]")
                             "\n"))
                   (when (numberp cost)
                     (concat ":COST: " (number-to-string cost) "\n"))
                   (format ":TURNS: %d\n" user-count)
                   (format ":TOOL_CALLS: %d\n" tool-total)
                   ":END:\n"
                   "\n"
                   "* Transcript\n"
                   "\n"
                   transcript
                   (string-join (mapcar #'kb-roam--session-render-message messages)))
            :relative relative))))

(defun kb-roam--session-apply-ai-tag (text tag)
  "Carry the existing AI_TAG forward in regenerated TEXT so the audited
writer accepts the update as an identity-preserving one."
  (if (or (null tag) (string-empty-p tag))
      text
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (if (re-search-forward "^#\\+TITLE:.*\n" nil t)
          (insert "#+AI_TAG: " tag "\n")
        (goto-char (point-max))
        (insert "#+AI_TAG: " tag "\n"))
      (buffer-string))))

(defun kb-roam-cli-session-sync ()
  "Update the deterministic per-session Org document from env setup.
Reads KB_ROAM_SESSION_ID, KB_ROAM_SESSION_JSON and KB_ROAM_SESSION_SOURCE,
writes through `kb-roam-write-document', and prints the written path."
  (let* ((session-id (kb-roam--env "KB_ROAM_SESSION_ID" ""))
         (json-file (kb-roam--env "KB_ROAM_SESSION_JSON" ""))
         (source (kb-roam--env "KB_ROAM_SESSION_SOURCE"
                               (concat "opencode-session:" session-id))))
    (when (string-empty-p session-id) (error "KB_ROAM_SESSION_ID is required"))
    (unless (file-readable-p json-file) (error "Unreadable session JSON"))
    (let* ((doc (kb-roam-session-document session-id json-file))
           (relative (plist-get doc :relative))
           (path (kb-roam--document-path relative))
           (old (kb-roam--document-text path))
           (old-tag (and old (with-temp-buffer (insert old)
                              (kb-roam--keyword "AI_TAG"))))
           (text (kb-roam--session-apply-ai-tag (plist-get doc :text) old-tag))
           (expected (if old (secure-hash 'sha256 old) "absent")))
      (kb-roam-write-document relative text source expected)
      path)))


(defun kb-roam--org-files ()
  (directory-files-recursively (kb-roam-root) "\\.org\\'"))

(defun kb-roam--manifest-entry (file)
  (with-temp-buffer
    (insert-file-contents file)
    (org-mode)
    (let* ((rel (file-relative-name file (kb-roam-root)))
           (title (or (kb-roam--keyword "TITLE") (file-name-base file)))
           (schema (or (kb-roam--keyword "ROAM_SCHEMA") ""))
           (kind (or (kb-roam--keyword "ROAM_KIND")
                     (if (string-prefix-p "daily/" rel) "daily" "note")))
           (visibility (kb-roam--file-visibility))
           (ai-generated (kb-roam--bool-keyword "AI_GENERATED"))
           (ai-tag (or (kb-roam--keyword "AI_TAG") ""))
           (censor (or (kb-roam--keyword "CENSOR_PROFILE") "strict"))
           (tags (kb-roam--filetags))
           headings links)
      (org-map-entries
       (lambda ()
         (push `((id . ,(or (org-entry-get nil "ID") ""))
                 (level . ,(org-outline-level))
                 (title . ,(org-get-heading t t t t))
                 (visibility . ,(kb-roam--effective-heading-visibility)))
               headings))
       nil 'file)
      (org-element-map (org-element-parse-buffer) 'link
        (lambda (link)
          (let ((raw (org-element-property :raw-link link)))
            (when raw (push raw links)))))
      `((id . ,(secure-hash 'sha1 rel))
        (path . ,rel) (title . ,title) (schema . ,schema) (kind . ,kind)
        (visibility . ,visibility)
        (ai_generated . ,(if ai-generated t :json-false))
        (ai_tag . ,ai-tag) (censor_profile . ,censor)
        (tags . ,(vconcat tags))
        (headings . ,(vconcat (nreverse headings)))
        (links . ,(vconcat (delete-dups (nreverse links))))))))

(defun kb-roam-manifest ()
  `((schema . "kb-roam-manifest/v1")
    (files . ,(vconcat (mapcar #'kb-roam--manifest-entry (kb-roam--org-files))))))

(defun kb-roam-cli-manifest ()
  (let ((out (kb-roam--env "KB_ROAM_MANIFEST" "")))
    (when (string-empty-p out) (error "KB_ROAM_MANIFEST is required"))
    (make-directory (file-name-directory out) t)
    (with-temp-file out (insert (json-encode (kb-roam-manifest)) "\n"))
    out))

(defun kb-roam--mark-private-headlines ()
  (org-map-entries
   (lambda ()
     (when (string= "private" (kb-roam--effective-heading-visibility))
       (org-toggle-tag "private" 'on)))
   nil 'file))

(defun kb-roam--export-file (file)
  (let* ((rel (file-relative-name file (kb-roam-root)))
         (html-rel (concat (file-name-sans-extension rel) ".html"))
         (out (expand-file-name html-rel (kb-roam-publish-root)))
         (base (kb-roam--env "ROAM_PUBLISH_BASE_URL" "/")))
    (make-directory (file-name-directory out) t)
    (with-temp-buffer
      (insert-file-contents file)
      (org-mode)
      (kb-roam--mark-private-headlines)
      (let ((org-export-exclude-tags (delete-dups (append '("private" "noexport") org-export-exclude-tags)))
            (org-html-head (format "<link rel=\"stylesheet\" href=\"%sassets/roam.css\">" base))
            (org-html-preamble (format "<header class=\"site-head\"><a href=\"%s\">Roam</a><nav><a href=\"%sdaily/\">Dailies</a></nav></header>" base base))
            (org-html-postamble "<footer class=\"site-foot\">Published from Org-roam · private content removed before export</footer>")
            (org-export-with-broken-links 'mark))
        (org-export-to-file 'html out nil nil nil nil '(:with-toc t :section-numbers nil))))
    html-rel))

(defun kb-roam--escape (value) (org-html-encode-plain-text (or value "")))

(defun kb-roam--card (entry)
  (let* ((path (alist-get 'path entry))
         (href (concat "/" (file-name-sans-extension path) ".html"))
         (title (alist-get 'title entry))
         (kind (alist-get 'kind entry))
         (tags (append (alist-get 'tags entry) nil))
         (ai (eq (alist-get 'ai_generated entry) t)))
    (format "<article class=\"card\"><div class=\"eyebrow\">%s%s</div><h2><a href=\"%s\">%s</a></h2><div class=\"tags\">%s</div></article>"
            (kb-roam--escape kind) (if ai " · AI" "") href (kb-roam--escape title)
            (mapconcat (lambda (tag) (format "<span>#%s</span>" (kb-roam--escape tag))) tags " "))))

(defun kb-roam--write-index (entries out title intro)
  (make-directory (file-name-directory out) t)
  (with-temp-file out
    (insert "<!doctype html><html><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width,initial-scale=1\">")
    (insert "<title>" (kb-roam--escape title) "</title><link rel=\"stylesheet\" href=\"/assets/roam.css\"></head><body>")
    (insert "<header class=\"site-head\"><a href=\"/\">Roam</a><nav><a href=\"/daily/\">Dailies</a></nav></header>")
    (insert "<main class=\"shell\"><section class=\"hero\"><p class=\"eyebrow\">published graph</p><h1>"
            (kb-roam--escape title) "</h1><p>" (kb-roam--escape intro) "</p></section><section class=\"grid\">")
    (dolist (entry entries) (insert (kb-roam--card entry)))
    (insert "</section></main><footer class=\"site-foot\">Org-roam publishing suite</footer></body></html>")))

(defun kb-roam-cli-publish ()
  (let* ((files (append (alist-get 'files (kb-roam-manifest)) nil))
         (public (seq-filter (lambda (entry) (string= "public" (alist-get 'visibility entry))) files))
         (daily (seq-filter (lambda (entry) (string= "daily" (alist-get 'kind entry))) public))
         (asset-dir (kb-roam--env "KB_ROAM_ASSET_DIR" ""))
         (asset-out (expand-file-name "assets" (kb-roam-publish-root))))
    (make-directory (kb-roam-publish-root) t)
    (dolist (entry public)
      (kb-roam--export-file (expand-file-name (alist-get 'path entry) (kb-roam-root))))
    (when (and (not (string-empty-p asset-dir)) (file-readable-p (expand-file-name "roam.css" asset-dir)))
      (make-directory asset-out t)
      (copy-file (expand-file-name "roam.css" asset-dir) (expand-file-name "roam.css" asset-out) t))
    (kb-roam--write-index public (expand-file-name "index.html" (kb-roam-publish-root))
                          "Roam" "Public notes from the graph. Everything else stays private by default.")
    (kb-roam--write-index daily (expand-file-name "daily/index.html" (kb-roam-publish-root))
                          "Dailies" "A public slice of the daily graph.")
    (kb-roam-publish-root)))

(provide 'kb-roam)
;;; kb-roam.el ends here
