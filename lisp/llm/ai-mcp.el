;;; ai-mcp.el --- MCP runtime for gptel -*- lexical-binding: t; -*-

(require 'auth-source)
(require 'cl-lib)
(require 'json)
(require 'subr-x)

(defvar mcp-hub-servers nil)
(defvar mcp-server-connections)

(defgroup ai/mcp nil
  "MCP server integration for gptel."
  :group 'applications
  :prefix "ai/mcp-")

(defcustom ai/mcp-auto-connect t
  "When non-nil, start configured MCP servers after gptel loads."
  :type 'boolean
  :group 'ai/mcp)

(defcustom ai/mcp-enabled-servers '("websearch")
  "MCP servers allowed to register and connect from gptel.

Use `ai/mcp-configure' to replace this allow-list.  Only websearch is enabled
by default; all other known servers require explicit opt-in."
  :type '(set (const "websearch") (const "fetch") (const "filesystem")
              (const "proxmox")
              (const "unifi-udmp") (const "discord"))
  :group 'ai/mcp)

(defcustom ai/mcp-servers-file
  (expand-file-name "~/.config/gptel/mcp-servers.json")
  "Private user configuration file for the enabled MCP server allow-list."
  :type 'file
  :group 'ai/mcp)

(defconst ai/mcp--known-servers
  '("websearch" "fetch" "filesystem" "proxmox" "unifi-udmp" "discord")
  "MCP server names supported by this gptel configuration.")

(defun ai/mcp--load-enabled-servers ()
  "Load the persisted MCP allow-list, failing closed on invalid state."
  (when (file-readable-p ai/mcp-servers-file)
    (condition-case err
        (let ((servers (json-parse-string
                        (with-temp-buffer
                          (insert-file-contents ai/mcp-servers-file)
                          (buffer-string))
                        :array-type 'list)))
          (unless (and (listp servers)
                       (cl-every (lambda (server)
                                   (member server ai/mcp--known-servers))
                                 servers))
            (error "Invalid MCP server allow-list"))
          (setq ai/mcp-enabled-servers (delete-dups servers)))
      (error
       (message "Ignoring invalid gptel MCP config %s: %s"
                ai/mcp-servers-file (error-message-string err))))))

(defun ai/mcp--save-enabled-servers ()
  "Persist the allow-list without storing server credentials."
  (let* ((directory (file-name-directory ai/mcp-servers-file))
         (temporary nil))
    (make-directory directory t)
    (setq temporary (make-temp-file
                     (expand-file-name ".mcp-servers-" directory)))
    (unwind-protect
        (progn
          (with-temp-file temporary
            (insert (json-serialize (vconcat ai/mcp-enabled-servers)) "\n"))
          (set-file-modes temporary #o600)
          (rename-file temporary ai/mcp-servers-file t))
      (when (file-exists-p temporary)
        (delete-file temporary)))))

(defun ai/mcp--disconnect-disabled (servers)
  "Remove tools and stop only the named disabled MCP SERVERS."
  (when (and (featurep 'gptel-integrations) (boundp 'gptel--known-tools))
    (let ((categories (mapcar (lambda (name) (concat "mcp-" name)) servers)))
      (setq gptel-tools
            (cl-remove-if (lambda (tool)
                            (member (gptel-tool-category tool) categories))
                          gptel-tools))
      (dolist (category categories)
        (setf (alist-get category gptel--known-tools nil t #'equal) nil))))
  (dolist (name servers)
    (when (fboundp 'mcp-stop-server)
      (mcp-stop-server name))))

(defun ai/mcp--register-builtins ()
  "Register non-sensitive built-in MCP servers used by this setup."
  (setq mcp-hub-servers
        (cl-remove-if (lambda (server)
                        (member (car server) ai/mcp--known-servers))
                      mcp-hub-servers))
  (when (member "fetch" ai/mcp-enabled-servers)
    (push '("fetch" . (:command "npx" :args ("mcp-fetch-server")))
          mcp-hub-servers))
  (when (member "filesystem" ai/mcp-enabled-servers)
    (push `("filesystem" . (:command "npx"
                           :args ("-y" "@modelcontextprotocol/server-filesystem"
                                  ,(expand-file-name "~/Documents/Projects")
                                  ,(expand-file-name "~/common-lisp")
                                  ,(expand-file-name "~/.dotfiles"))))
          mcp-hub-servers))
  (ai/mcp-register-websearch 'noerror))

(defcustom ai/mcp-proxmox-config-file
  (expand-file-name "~/.config/proxmox-mcp/config.json")
  "JSON configuration used by the Proxmox MCP server."
  :type 'file
  :group 'ai/mcp)

(defcustom ai/mcp-proxmox-env-file
  (expand-file-name "~/.config/proxmox-mcp/proxmox-mcp.env")
  "Shell env file sourced by the Proxmox MCP launcher before uvx.
When readable, it is exported to the launcher via PROXMOX_MCP_ENV."
  :type 'file
  :group 'ai/mcp)

(defcustom ai/mcp-unifi-env-file
  (expand-file-name "~/.config/unifi-mcp/unifi-mcp.env")
  "Shell env file sourced by the UniFi MCP launcher before uvx.
The real UDM Pro host and API key stay outside the dotfiles repository."
  :type 'file
  :group 'ai/mcp)

(defcustom ai/mcp-discord-auth-host "discord"
  "auth-source host used to look up the Discord bot token."
  :type 'string
  :group 'ai/mcp)

(defcustom ai/mcp-discord-auth-user "bot"
  "auth-source user used to look up the Discord bot token."
  :type 'string
  :group 'ai/mcp)

(cl-defun ai/mcp-configure (&optional (servers ai/mcp-enabled-servers))
  "Enable and connect only SERVERS, a list of known MCP server names.

Interactively, choose the allow-list. Lisp callers can use, for example,
`(ai/mcp-configure '(\"websearch\" \"proxmox\"))'.  An explicit nil
disables every known server."
  (interactive
   (list (completing-read-multiple
          "Enabled MCP servers (comma separated): " ai/mcp--known-servers
          nil nil nil nil (string-join ai/mcp-enabled-servers ","))))
  (unless (and (listp servers)
               (cl-every (lambda (server) (member server ai/mcp--known-servers)) servers))
    (user-error "MCP servers must be selected from: %s"
                (string-join ai/mcp--known-servers ", ")))
  (setq ai/mcp-enabled-servers (delete-dups (copy-sequence servers)))
  (ai/mcp--save-enabled-servers)
  (let (to-stop)
    (when (and (boundp 'mcp-server-connections)
               (hash-table-p mcp-server-connections))
      (maphash (lambda (name _connection)
                 (when (and (member name ai/mcp--known-servers)
                            (not (member name ai/mcp-enabled-servers)))
                   (push name to-stop)))
               mcp-server-connections))
    (when to-stop
      (ai/mcp--disconnect-disabled to-stop)))
  (setq mcp-hub-servers
        (cl-remove-if (lambda (entry)
                        (and (member (car entry) ai/mcp--known-servers)
                             (not (member (car entry)
                                          ai/mcp-enabled-servers))))
                      mcp-hub-servers))
  (ai/mcp-connect-all 'noerror))

(defalias 'ai/mcp-set-enabled-servers #'ai/mcp-configure)

(defun ai/mcp--require-enabled (name noerror)
  "Return non-nil when NAME is allow-listed, respecting NOERROR."
  (if (member name ai/mcp-enabled-servers)
      t
    (unless noerror
      (user-error "%s MCP is disabled; enable it with ai/mcp-configure" name))
    nil))

(defun ai/mcp--discord-token ()
  "Return the Discord bot token from auth-source, or nil."
  (when-let* ((entry (car (auth-source-search
                           :host ai/mcp-discord-auth-host
                           :user ai/mcp-discord-auth-user
                           :max 1)))
              (secret (plist-get entry :secret)))
    (if (functionp secret) (funcall secret) secret)))

(defun ai/mcp-register-proxmox (&optional noerror)
  "Register the local Proxmox MCP launcher.
With NOERROR, return nil instead of signaling when unavailable."
  (when (ai/mcp--require-enabled "proxmox" noerror)
    (cond
     ((not (or (file-readable-p ai/mcp-proxmox-config-file)
               (file-readable-p ai/mcp-proxmox-env-file)))
      (unless noerror
        (user-error "Missing Proxmox MCP config: %s or %s"
                    ai/mcp-proxmox-config-file ai/mcp-proxmox-env-file)))
     ((not (executable-find "proxmox-mcp-launcher"))
      (unless noerror
        (user-error "proxmox-mcp-launcher is not on exec-path")))
     (t
      (let ((env (and (file-readable-p ai/mcp-proxmox-env-file)
                      `(:PROXMOX_MCP_ENV ,ai/mcp-proxmox-env-file))))
        (setq mcp-hub-servers
              (cons `("proxmox" . (:command "proxmox-mcp-launcher"
                                     ,@(when env (list :env env))))
                    (assoc-delete-all "proxmox" mcp-hub-servers)))
        t)))))

(defun ai/mcp-register-unifi (&optional noerror)
  "Register the local UDM Pro / UniFi MCP launcher.
With NOERROR, return nil instead of signaling when unavailable."
  (when (ai/mcp--require-enabled "unifi-udmp" noerror)
    (cond
     ((not (file-readable-p ai/mcp-unifi-env-file))
      (unless noerror
        (user-error "Missing UniFi MCP config: %s" ai/mcp-unifi-env-file)))
     ((not (executable-find "unifi-mcp-launcher"))
      (unless noerror
        (user-error "unifi-mcp-launcher is not on exec-path")))
     (t
      (setq mcp-hub-servers
            (cons `("unifi-udmp" . (:command "unifi-mcp-launcher"
                                    :env (:UNIFI_MCP_ENV ,ai/mcp-unifi-env-file)))
                  (assoc-delete-all "unifi-udmp" mcp-hub-servers)))
      t))))

(defun ai/mcp-register-discord (&optional noerror)
  "Register the local Discord MCP launcher.
With NOERROR, return nil instead of signaling when unavailable."
  (when (ai/mcp--require-enabled "discord" noerror)
    (cond
     ((not (executable-find "discord-mcp-launcher"))
      (unless noerror
        (user-error "discord-mcp-launcher is not on exec-path")))
     ((let ((token (ai/mcp--discord-token)))
        (when (and token (not (string-empty-p token)))
          (setq mcp-hub-servers
                (cons `("discord" . (:command "discord-mcp-launcher"
                                      :env (:DISCORD_TOKEN ,token)))
                      (assoc-delete-all "discord" mcp-hub-servers)))
          t)))
     (noerror nil)
     (t
      (user-error "No Discord token in auth-source for host=%s user=%s"
                  ai/mcp-discord-auth-host ai/mcp-discord-auth-user)))))

(defun ai/mcp-register-websearch (&optional noerror)
  "Register the local websearch meta-search MCP server.
With NOERROR, return nil instead of signaling when unavailable."
  (when (ai/mcp--require-enabled "websearch" noerror)
    (if (not (executable-find "websearch-mcp"))
        (unless noerror
          (user-error "websearch-mcp is not on exec-path"))
      (setq mcp-hub-servers
            (cons '("websearch" . (:command "websearch-mcp" :args ("serve")))
                  (assoc-delete-all "websearch" mcp-hub-servers)))
      t)))

(defun ai/mcp-connect-all (&optional noerror)
  "Start configured MCP servers and register their tools with gptel.
With NOERROR, report failures without aborting Emacs startup."
  (interactive)
  (condition-case err
      (progn
        (require 'gptel-integrations)
        (require 'mcp-hub)
        (ai/mcp--register-builtins)
        (let ((available
               (delq nil
                     (list (and (ai/mcp-register-websearch 'noerror) "websearch")
                           (and (ai/mcp-register-proxmox 'noerror) "proxmox")
                           (and (ai/mcp-register-unifi 'noerror) "unifi-udmp")
                           (and (ai/mcp-register-discord 'noerror) "discord")))))
          (when available
            (gptel-mcp-connect available)))
        t)
    (error
     (if noerror
         (progn
           (message "MCP startup skipped: %s" (error-message-string err))
           nil)
       (signal (car err) (cdr err))))))

(defun ai/mcp-connect-proxmox ()
  "Register and connect the Proxmox MCP server."
  (interactive)
  (ai/mcp-configure (cl-adjoin "proxmox" ai/mcp-enabled-servers :test #'equal)))

(defun ai/mcp-connect-unifi ()
  "Register and connect the UDM Pro / UniFi MCP server."
  (interactive)
  (ai/mcp-configure (cl-adjoin "unifi-udmp" ai/mcp-enabled-servers :test #'equal)))

(defun ai/mcp-connect-discord ()
  "Register and connect the Discord MCP server."
  (interactive)
  (ai/mcp-configure (cl-adjoin "discord" ai/mcp-enabled-servers :test #'equal)))

(defun ai/mcp-schedule-startup ()
  "Schedule MCP startup without invoking a Doom autoloaded function."
  (when ai/mcp-auto-connect
    (run-at-time 0.75 nil
                 (lambda ()
                   (ai/mcp-connect-all 'noerror)))))

(with-eval-after-load 'gptel
  (ai/mcp-schedule-startup))

(ai/mcp--load-enabled-servers)

(provide 'ai-mcp)
;;; ai-mcp.el ends here
