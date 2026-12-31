(setq user-mail-address "nsaspy@airmail.cc")

(defvar nsa/lisp-directory (expand-file-name "~/.dotfiles/lisp/"))

(add-to-list 'load-path nsa/lisp-directory)

(dolist (directory (cons nsa/lisp-directory
                         (directory-files nsa/lisp-directory t "^[^.]" t)))
  (when (file-directory-p directory)
    (add-to-list 'load-path directory)))

(autoload #'nsa/async-shell-command-alert "saved" nil t)
(autoload #'nsa/auth-source-get "saved" nil nil)
(autoload #'lish-vterm "lish" nil t)
(autoload #'ai/todo-list-todos-with-context "ai-sced" nil nil)
(autoload #'org-gptel-generate-flashcards "flashcard" nil t)

(setq doom-theme 'doom-outrun-electric)

(setq ivan/themes '(doom-gruvbox-light doom-outrun-electric))
(setq ivan/themes-index 1)

(defun ivan/cycle-theme ()
  (interactive)
  (setq ivan/themes-index (% (1+ ivan/themes-index) (length ivan/themes)))
  (ivan/load-indexed-theme))

(defun ivan/load-indexed-theme ()
  (ivan/try-load-theme (nth ivan/themes-index ivan/themes)))

(defun ivan/try-load-theme (theme)
  (if (ignore-errors (load-theme theme :no-confirm))
      (mapcar #'disable-theme (remove theme custom-enabled-themes))
    (message "Unable to find theme file for ‘%s’" theme)))

(map! :leader
      :desc "Cycle The Theme"
      "t T" #'ivan/cycle-theme)

(setq display-line-numbers-type t)

(setq frame-resize-pixelwise t)

;(setq
; doom-font (font-spec :family "Hack Regular Nerd Font Complete Mono" :size 12)
; doom-big-font (font-spec :family "Hack Bold Nerd Font Complete" :size 18)
; doom-variable-pitch-font (font-spec :family "Hack Regular Nerd Font Complete Mono" :size 12)
; doom-serif-font (font-spec :family "Hack Regular Nerd Font Complete Mono" :size 12))

(add-to-list 'display-buffer-alist
             (cons "\\*Async Shell Command\\*.*" (cons #'display-buffer-no-window nil)))

(setq org-src-tab-acts-natively nil)

(use-package! writeroom-mode
  :init
  ;; Line numbers are disabled while the mode is active, so the writing
  ;; area must not leave a margin for them.
  (setq writeroom-added-width-left 0)
  :config
  (defvar +focused-editing/saved-chrome nil
    "Chrome state captured when `writeroom-mode' is enabled.
Alist with :line-numbers, :tildes and :gutter booleans.")

  (defun +focused-editing/disable-chrome ()
    "Disable line numbers, fringe tildes and the VC gutter while the mode is active."
    (setq +focused-editing/saved-chrome
          (list :line-numbers (bound-and-true-p display-line-numbers-mode)
                :tildes (bound-and-true-p vi-tilde-fringe-mode)
                :gutter (bound-and-true-p vc-gutter-mode)))
    (display-line-numbers-mode -1)
    (when (fboundp 'vi-tilde-fringe-mode)
      (vi-tilde-fringe-mode -1))
    (when (fboundp 'vc-gutter-mode)
      (vc-gutter-mode -1)))

  (defun +focused-editing/restore-chrome ()
    "Restore the chrome state captured by `+focused-editing/disable-chrome'."
    (when-let* ((saved +focused-editing/saved-chrome))
      (when (plist-get saved :line-numbers)
        (display-line-numbers-mode 1))
      (when (and (plist-get saved :tildes) (fboundp 'vi-tilde-fringe-mode))
        (vi-tilde-fringe-mode 1))
      (when (and (plist-get saved :gutter) (fboundp 'vc-gutter-mode))
        (vc-gutter-mode 1))
      (setq +focused-editing/saved-chrome nil)))

  (add-hook 'writeroom-mode-enable-hook #'+focused-editing/disable-chrome)
  (add-hook 'writeroom-mode-disable-hook #'+focused-editing/restore-chrome)

  ;; The LLM assist binding also lives inside the writeroom buffer.
  (define-key writeroom-mode-map (kbd "C-c A") #'+focused-editing/llm-assist))

(map! :leader
      :desc "Focused writing (writeroom)" "t R" #'writeroom-mode
      :desc "Grammar/style assist (LLM)" "t A" #'+focused-editing/llm-assist)

(defvar +focused-editing/writing-directive
  "Operator-facing instructions for every gptel request raised from the
focused-editing environment.  Ask the LLM to act as a grammar and style
coach: point out each problem, give the corrected text, and add one
learning note per issue.")

(defun +focused-editing/llm-assist ()
  "Send the current region (or buffer text up to point) to gptel for
grammar, style and learning feedback, inserting the response after point."
  (interactive)
  (require 'gptel-request)
  (gptel-request nil :system +focused-editing/writing-directive))

(defvar browse-url-brave-program "brave")
(defvar browse-url-brave-arguments nil)

(defun browse-url-brave (url &optional _new-window)
  "Ask the Brave browser to load URL.
Default to the URL around or before point.  The strings in
variable `browse-url-brave-arguments' are also passed to
Brave.
The optional argument NEW-WINDOW is not used."
  (interactive (browse-url-interactive-arg "URL: "))
  (setq url (browse-url-encode-url url))
  (let* ((process-environment (browse-url-process-environment)))
    (apply #'start-process
	   (concat "brave" url) nil
	   browse-url-brave-program
	   (append
	    browse-url-brave-arguments
	    (list url)))))

(setq
 browse-url-handlers
 '(
   ("wikipedia\\.org" . eww-browse-url)
   ("github" . browse-url-brave)
   ("." . browse-url-brave)))

(use-package! libvirt
  :commands (libvirt))

(setq! org-directory "~/Documents/Notes/org")

(setq! time-stamp-active t
      time-stamp-start "#\\+LAST_MODIFIED:[ \t]*"
      time-stamp-end "$"
      time-stamp-format "\[%Y-%02m-%02d %3a %02H:%02M\]")
(add-hook 'before-save-hook 'time-stamp nil)

(defun org-ask-location ()
  (let* ((org-refile-targets '((nil :maxlevel . 9)))
         (hd (condition-case nil
                 (car (org-refile-get-location nil nil t t))
               (error (car org-refile-history)))))
    (goto-char (point-min))
    (outline-next-heading)
    (if (re-search-forward
         (format org-complex-heading-regexp-format (regexp-quote hd))
         nil t)
        (goto-char (point-at-bol))
      (goto-char (point-max))
      (or (bolp) (insert "\n"))
      (insert "* " hd "\n")))
  (end-of-line))

;; TODO Fix the mm template
(setq org-capture-templates
      '(
        ("n" "Personal notes" entry
         (file+headline +org-capture-notes-file "Inbox")
         "* %u %?\n%i\n%a" :prepend t)

        ("j" "Journal" entry #'org-roam-dailies-capture-today
         "* %I %?" :prepend t)

        ("p" "Templates for projects")

        ("pt" "Project-local todo" entry
         (file+headline +org-capture-project-todo-file "Inbox")
         "* TODO %?\n%i\n%a" :prepend t)

        ("pn" "Project-local notes" entry
         (file+headline +org-capture-project-notes-file "Inbox")
         "* %U %?\n%i\n%a" :prepend t)

        ("pc" "Project-local changelog" entry
         (file+headline +org-capture-project-changelog-file "Changelog")
         "* %U %?\n%i\n%a" :prepend t)

        ("o" "Centralized templates for projects")

        ("ot" "Project todo" entry
         #'+org-capture-central-project-todo-file
         "* TODO %?\n %i\n %a"
         :heading "Tasks" :prepend nil)

        ("on" "Project notes" entry
         #'+org-capture-central-project-notes-file
         "* %U %?\n %i\n %a"
         :heading "Notes" :prepend t)

        ("oc" "Project changelog" entry
         #'+org-capture-central-project-changelog-file
         "* %U %?\n %i\n %a"
         :heading "Changelog" :prepend t)

        ("i" "Ideas Box" entry
         (file+headline "~/Documents/Notes/org/ideas.org" "Ideas")
         "* IDEA %? %^g")


        ("t" "TODO" entry
         (file+headline +org-capture-todo-file "Inbox")
         "* TODO %^{Task} \n:PROPERTIES:\n:Effort: %^{Effort|0:30|1:00|1:30|2:00}\n:CATEGORY: %^{Category|Misc|Work|Education|Bug Bounty|Personal Task}\n:END:\nSCHEDULED: %^{Scheduled}t\nDEADLINE: %^{Deadline}t\n%?"
         :prepend t)))

(add-to-list 'load-path
             (expand-file-name "autoload" doom-user-dir))
(require 'distro)

(map! :leader
      :desc "Distro: file a feature" :n "d f" #'distro-feat
      :desc "Distro: file a bug"     :n "d b" #'distro-bug
      :desc "Distro: status"         :n "d s" #'distro-status
      :desc "Distro: issues ledger"  :n "d i" #'distro-file
      :desc "Distro: gptel draft"    :n "d g" #'distro-gptel-draft)

(defvar nsa/org-agenda-directory "~/Documents/Notes/org/agenda/")

(defun org-agenda-update-files ()
  "Update the org-agenda-files."
  (interactive)
  (setq org-agenda-files
        (directory-files-recursively nsa/org-agenda-directory "\\.org$")))

(after! org-agenda
  (org-agenda-update-files))

(map! :leader
      :desc "update agenda"
      "o a u" #'org-agenda-update-files)

(defun nsa/track-org-file ()
  "Create a symbolic link to the current file in the 'agenda' directory."
  (interactive)
  (let ((current-file (buffer-file-name)))
    (when current-file
      (make-symbolic-link current-file "~/Documents/Notes/org/agenda/")
      (setq org-agenda-files (directory-files-recursively "~/Documents/Notes/org/agenda/" "\\.org$")))))

(map! :after 'org
      :localleader
      :map org-mode-map
      :desc "Add file to Org agenda" "w" #'track-org-file)

(map! :leader
      :desc "Switch to week view"
      "o a w" #'org-agenda-week-view)

(map! :leader
      :desc "switch to month view"
      "o a m" #'org-agenda-month-view)

(map! :leader
      :desc "switch to month view"
      "o a y" #'org-agenda-year-view)

(use-package org-super-agenda
  :after org-agenda
  :config
  ;; Turn it on for all agendas
  (org-super-agenda-mode)

  (setq! org-super-agenda-groups
         '(
           ;; ---------------- URGENCY / TIME ----------------
           (:name "⚠ Overdue"
                  :deadline past
                  :scheduled past)

           (:name "📆 Today"
                  :time-grid t
                  :date today
                  :scheduled today
                  :deadline today)

           (:name "🔥 High priority"
                  :priority "A")

           ;; ---------------- CORE SYSTEMS / DEV ----------------
           (:name "🧠 StarIntel / Temple"
                  :tag ("StarIntel" "Temple"))

           (:name "📚 Org parser"
                  :tag "org_parser")

           (:name "🕵 Hackmode / bug bounty"
                  :tag ("hackmode" "hackmode_expert"))

           (:name "⌨ Emacs / editor / LLM tooling"
                  :tag "emacs")

           (:name "λ Lisp / command-server"
                  :tag ("lisp" "command-server"))

           ;; ---------------- LIFE / OPS ----------------
           (:name "💼 Work shifts"
                  :tag "work")

           (:name "🏠 Home / maintenance"
                  :tag ("cleaning" "home" "maintenance"))

           (:name "🔁 Loops / recurring"
                  :todo "LOOP")

           (:name "🏛 Appointments"
                  :tag "apt")

           ;; ---------------- STATE / META ----------------
           (:name "⏳ Waiting"
                  :todo "WAIT")

           (:name "▶ In progress"
                  :todo "STRT")

           (:name "💡 Ideas / design"
                  :todo "IDEA")

           (:name "🚫 Not doing"
                  :todo "NO")

           ;; ---------------- CATCH-ALL BUCKETS ----------------
           ;; Things you can triage from Inbox / top subtree
           (:name "📥 Inbox / unscheduled"
                  :and (:todo ("TODO")
                             :not (:scheduled future)))

           ;; Only useful if you show DONE in agenda views
           (:name "✅ Done"
                  :todo ("DONE"))
           )))

(setq initial-buffer-choice
      (lambda ()
        (org-agenda nil "a")
        (get-buffer "*Org Agenda*")))

(map! :leader
      :desc "Tangle a file"
      "b t" #'org-babel-tangle)

(map! :leader
      :desc "Babel execute selected source block"
      "c b" #'org-babel-execute-src-block)

(map! :leader
      :desc "Babel execute buffer"
      "c B" #'org-babel-execute-buffer)

(after! org
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((emacs-lisp . t) (org . t) (nim . t) (python . t)  (lisp . t) (prolog . t) (http . t) (graphql . t) (ffuf . t) (makefile . t) (c . t))))

(defun edit-src-block (src fn language)
  "Replace SRC org-element's value property with the result of FN.
FN is a function that operates on org-element's value and returns a string.
LANGUAGE is a string referring to one of orb-babel's supported languages.
(https://orgmode.org/manual/Languages.html#Languages)"
  (let ((src-language (org-element-property :language src))
        (value (org-element-property :value src)))
    (when (string= src-language language)
      (let ((copy (org-element-copy src)))
        (org-element-put-property copy :value
                                  (funcall fn value))
        (org-element-set-element src copy)))))

(defun format-elisp-string (string)
  "Indents elisp buffer string and reformats dangling parens."
  (with-temp-buffer
    (let ((inhibit-message t))
      (emacs-lisp-mode)
      (insert
       (replace-regexp-in-string "[[:space:]]*
[[:space:]]*)" ")" string))
      (indent-region (point-min) (point-max))
      (buffer-substring (point-min) (point-max)))))

(defun format-elisp-src-blocks ()
  "Format Elisp src blocks in the current org buffer"
  (interactive)
  (save-mark-and-excursion
    (let ((AST (org-element-parse-buffer)))
      (org-element-map AST 'src-block
        (lambda (element)
          (edit-src-block element #'format-elisp-string "emacs-lisp")))
      (delete-region (point-min) (point-max))
      (insert (org-element-interpret-data AST)))))

(map! :leader
      :after org
      :desc "Format Org Babel source blocks"
      "b f" #'format-elisp-src-blocks)

(with-eval-after-load 'org
  (require 'org-tempo)
  (defun ivan/org-set-structure-template (tpl)
    (setf (alist-get (car tpl) org-structure-template-alist nil nil #'equal)
          (cdr tpl)))
  (setq org-structure-template-alist
        (cl-remove-if (lambda (tpl)
                        (and (equal (car tpl) "c")
                             (equal (cdr tpl) "src C")))
                      org-structure-template-alist))
  ;; Scripting languages
  (dolist (tpl '(("sh"   . "src shell")
                 ("bash" . "src bash")
                 ("zsh"  . "src shell")
                 ("py"   . "src python")
                 ("rb"   . "src ruby")
                 ("php"  . "src php")
                 ("pl"   . "src prolog")
                 ("r"    . "src R")
                 ("lua"  . "src lua")
                 ("perl" . "src perl")
                 ("awk"  . "src awk")))
    (ivan/org-set-structure-template tpl))

  ;; Web / markup
  (dolist (tpl '(("js"   . "src javascript")
                 ("ts"   . "src typescript")
                 ("jsx"  . "src js")
                 ("html" . "src html")
                 ("css"  . "src css")
                 ("xml"  . "src xml")
                 ("yaml" . "src yaml")
                 ("yml"  . "src yaml")
                 ("json" . "src json")
                 ("md"   . "src markdown")))
    (ivan/org-set-structure-template tpl))

  ;; Lisp family
  (dolist (tpl '(("el"   . "src emacs-lisp")
                 ("cl"   . "src lisp")
                 ("elisp". "src emacs-lisp")
                 ("scm"  . "src scheme")
                 ("ss"   . "src scheme")
                 ("rkt"  . "src racket")))
    (ivan/org-set-structure-template tpl))

  ;; Functional & compiled languages
  (dolist (tpl '(("hs"   . "src haskell")
                 ("ml"   . "src ocaml")
                 ("erl"  . "src erlang")
                 ("nim"  . "src nim")
                 ("rs"   . "src rust")
                 ("go"   . "src go")
                 ("cc"   . "src C")
                 ("cpp"  . "src cpp")
                 ("cs"   . "src csharp")
                 ("java" . "src java")
                 ("kt"   . "src kotlin")
                 ("swift". "src swift")))
    (ivan/org-set-structure-template tpl))

  ;; Config & data
  (dolist (tpl '(("nix"  . "src nix")
                 ("toml" . "src toml")
                 ("ini"  . "src conf")
                 ("conf" . "src conf")
                 ("csv"  . "src csv")
                 ("sql"  . "src sql")))
    (ivan/org-set-structure-template tpl))

  ;; Misc / scientific / documentation
  (dolist (tpl '(("gnuplot" . "src gnuplot")
                 ("dot"     . "src dot")
                 ("plantuml". "src plantuml")
                 ("latex"   . "src latex")
                 ("tex"     . "src latex")
                 ("ledger"  . "src ledger")
                 ("matlab"  . "src matlab")
                 ("octave"  . "src octave")
                 ("sas"     . "src sas")
                 ("stata"   . "src stata")))
    (ivan/org-set-structure-template tpl)))

(defvar org-configs-list ()
  "A List of org documents that holds your configuration. Will be used to tangle to elisp")
(setq org-configs-list '("~/.doom.d/config.org" "~/.doom.d/packages.org"))
(defun tangle-orgs (config-list)
  "Tangle a list of org documents."
  (mapcar 'org-babel-tangle-file config-list))

(defun nsa/config-sync ()
  "Tangle your dotfiles and run doom sync, also stages all modifed files in the dotfiles repo."
  (interactive)
  (tangle-orgs org-configs-list)
  (doom/reload)
  (magit-stage-modified nil)
  (magit))


(defun doom-config-sync ()
  "Alias for 'nsa/config/sync'"
  (nsa/config-sync))

(use-package! org-download
  :after org
  :commands (org-download-clipboard org-download-yank))

;; Drag-and-drop to `dired`
;;(add-hook 'dired-mode-hook 'org-download-enable)

(map! :localleader
      :after org
      :map org-mode-map
      :desc "Paste image" "a p" #'org-download-clipboard
      :desc "Insert image from URL" "a i" #'org-download-yank)

(setq org-roam-directory "~/Documents/Notes/org/roam")

(after! org-roam
  :init
  (setq org-roam-v2-ack t)
  (setq org-roam-directory "~/Documents/Notes/org/roam/")
  (setq org-roam-dailies-directory "daily")
  (setq org-roam-complete-everywhere t)

  ;; Main Templates (Temple removed)
  (setq org-roam-capture-templates
        '(
          ("d" "default" plain "%?"
           :target (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
                              "#+TITLE: ${title}\n#+CREATED: %U\n#+LAST_MODIFIED: %U\n\n")
           :unnarrowed t)

          ("s" "star intel" plain "* %? %^g"
           :target (file+head "starintel/%<%Y%m%d%H%M%S>-${slug}.org"
                              "#+TITLE: ${title}\n#+CREATED: %U\n#+LAST_MODIFIED: %U\n\n"))

          ("v" "Video" plain "* %? %^g"
           :target (file+head "yt/%<%Y%m%d%H%M%S>-${slug}.org"
                              "#+TITLE: ${title}\n#+CREATED: %U\n#+LAST_MODIFIED: %U\n\n"))

          ("h" "hacking" plain "%?"
           :target (file+head "hacking/%<%Y%m%d%H%M%S>-${slug}.org"
                              "#+TITLE: ${title}\n#+CREATED: %U\n#+LAST_MODIFIED: %U\n\n"))

          ("a" "ai" plain "* ${title}\n%?"
           :target (file+head "ai/%<%Y%m%d%H%M%S>-${slug}.org"
                              "#+TITLE: ${title}\n#+CREATED: %U\n#+LAST_MODIFIED: %U\n\n"))

          ("r" "Reading notes" plain "%?"
           :target (file+head "reading-notes/%<%Y%m%d%H%M%S>-${slug}.org"
                              "#+TITLE: ${title}\n#+CREATED: %U\n#+LAST_MODIFIED: %U\n\n"))

          ("p" "Programming" plain "%?"
           :target (file+head "programming/%<%Y%m%d%H%M%S>-${slug}.org"
                              "#+TITLE: ${title}\n#+CREATED: %U\n#+LAST_MODIFIED: %U\n\n"))
        )))

(defun org-dailies-silence-auto-save-banner (fn &rest args)
  "Suppress the auto-save recovery banner under `org-directory/daily'."
  (let* ((daily-directory
          (and (stringp org-directory)
               (ignore-errors
                 (file-name-as-directory
                  (file-truename
                    (expand-file-name "daily" org-directory))))))
         (file (and daily-directory
                    (stringp buffer-file-name)
                    (ignore-errors (file-truename buffer-file-name)))))
    (if (and file (string-prefix-p daily-directory file))
        (let ((original-message (symbol-function 'message)))
          (require 'cl-lib)
          (cl-letf (((symbol-function 'message)
                     (lambda (format-string &rest message-args)
                       (let ((text
                              (and (stringp format-string)
                                   (condition-case nil
                                       (apply #'format-message
                                              format-string message-args)
                                     (error nil)))))
                         (unless (and text
                                      (string-match-p
                                       "has auto save data; consider"
                                       text))
                           (apply original-message
                                  format-string message-args))))))
            (apply fn args)))
      (apply fn args))))
(advice-add 'after-find-file :around #'org-dailies-silence-auto-save-banner)

(defun url2org (begin end)
  "Download a webpage from selected url and convert to org."
  (interactive "r")
  (shell-command-on-region begin end
                           (concat "pandoc --from=html --to=org " (buffer-substring begin end))
                           nil t))

(run-with-idle-timer 3 nil
                     (lambda ()
                       (require 'epa-file)
                       (epa-file-enable)))

(setq epa-file-encrypt-to '("nsaspy@airmail.cc"))

(setq epa-file-select-keys "235327FBDEFB3719")

(after! org
  (after! alert
    (use-package! org-alert
      :config
      (setq! org-alert-interval 300
             org-alert-notify-cutoff 10
             org-alert-notify-after-event-cutoff 25)))
  (after! org-alert
    (org-alert-enable)
    (org-alert-check)))

(after! org
  (after! alert
    (use-package! org-timed-alerts
      :config
      (setq org-timed-alerts-alert-function #'alert-libnotify-notify
            org-timed-alerts-tag-exclusions nil
            org-timed-alerts-default-alert-props nil
            org-timed-alerts-warning-times '(-10 -5)
            org-timed-alerts-agenda-hook-p t
            org-timed-alert-final-alert-string "IT IS %alert-time\n\n%todo %headline"
            org-timed-alert-warning-string (concat "%todo %headline\n at %alert-time\n "
                                                   "it is now %current-time\n "
                                                   "*THIS IS YOUR %warning-time MINUTE WARNING*")))
    (after! org-timed-alerts
      (add-hook! 'org-mode-hook #'org-timed-alerts-mode))))

(after! org
  (use-package! org-modern
    :config
    (setq!
     ;; Edit settings
     org-auto-align-tags nil
     org-tags-column 0
     org-catch-invisible-edits 'show-and-error
     org-special-ctrl-a/e t
     org-insert-heading-respect-content t

     ;; Org styling, hide markup etc.
     org-hide-emphasis-markers t
     org-pretty-entities t
     org-ellipsis "…"

     ;; Agenda styling
     org-agenda-tags-column 0
     org-agenda-block-separator ?─
     org-agenda-time-grid
     '((daily today require-timed)
       (800 1000 1200 1400 1600 1800 2000)
       " ┄┄┄┄┄ " "┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄")
     org-agenda-current-time-string
     "◀── now ─────────────────────────────────────────────────"))
  (global-org-modern-mode))

(after! org
  (defun update-timestamps (directory)
    "Update timestamps in all org files in DIRECTORY."
    (interactive "DDirectory: ")
    (let ((files (directory-files-recursively directory "\\.org$")))
      (dolist (file files)
        (with-current-buffer (find-file-noselect file)
          (save-excursion
            (goto-char (point-min))
            (time-stamp))))))

  (defun update-timestamps-in-directory (directory)
    "Update timestamps in all org files in DIRECTORY."
    (let ((files (directory-files-recursively directory "\\.org$")))
      (dolist (file files)
        (with-current-buffer (find-file-noselect file)
          (save-excursion
            (goto-char (point-min))
            (time-stamp)))))))

(after! magit
  (defun ar/git-clone-clipboard-url ()
    "Clone git URL in clipboard asynchronously and open in dired when finished."
    (interactive)
    (require 'cl-lib)
    (let ((url (current-kill 0))
          (download-dir (read-directory-name "Path to git clone: " default-directory))
          (magit-clone-set-remote.pushDefault t))
      (magit-clone-internal url download-dir '()))))

(map! :leader
      :after magit
      :map 'magit-mode-map
      :desc "Clone a Repo"
      "g R" #'ar/git-clone-clipboard-url)

(map! :leader
      :after magit
      :desc "Push Current branch to remote branch"
      "g p P" #'magit-push-current-to-pushremote)

(map! :leader
      :after magit
      :desc "Pull current branch from remote"
      "g p p" #'magit-pull-from-pushremote)

(map! :leader
      :after magit
      :map 'magit-mode-map
      :desc "Create new git tag"
      "g c t" #'magit-tag-create)

(after! magit
  (use-package! magit-todos))

(after! magit
  (use-package! forge))

(use-package! projectile
  :after projectile
  :config
  (setq! projectile-project-search-path
         '(("~/Documents/Projects" . 1))))

(after! elfeed
  (use-package! elfeed-org
    :config
    (setq!
     elfeed-db-directory "~/Documents/Emacs/elfeed/db"
     rmh-elfeed-org-files '("~/Documents/Notes/org/rss.org")))
  (elfeed-org)
  (add-hook 'elfeed-search-mode-hook 'turn-off-evil-mode)
  (add-hook 'elfeed-show-mode-hook 'turn-off-evil-mode))

(use-package! webpaste
  :commands (webpaste-paste-region webpaste-paste-buffer)
  :config

  (setq!
   webpaste-provider-priority '("ix.io" "dpaste.org"
                                "dpaste.com" "clbin.com"
                                "0x0.st" "bpa.st"
                                "paste.rs")
   webpaste-paste-confirmation t))

(map! :leader
      :after webpaste
      :desc "Paste region to a paste service" "n p r" #'webpaste-paste-region
      :desc "Paste entire buffer to a paste service" "n p b" #'webpaste-paste-buffer)

;; (eval-after-load "w3m-form"
;;   '(progn
;;      (define-minor-mode dme:w3m-textarea-mode
;;        "Minor mode used when editing w3m textareas."
;;        nil " dme:w3m-textarea" w3m-form-input-textarea-keymap)
;;      (defun dme:w3m-textarea-hook ()
;;                                         ; protect the form local variables from being killed by `text-mode'
;;        (mapcar (lambda (v)
;; 		 (if (string-match "^w3m-form-input-textarea.*"
;; 				   (symbol-name (car v)))
;; 		     (put (car v) 'permanent-local t)))
;; 	       (buffer-local-variables))
;;        (text-mode)
;;        (dme:w3m-textarea-mode))
;;      (add-hook! 'w3m-form-input-textarea-mode-hook 'dme:w3m-textarea-hook)))

;; (after! vterm
;;   (setq vterm-environment '("TERM=xterm-256color"))
;;   (defun vterm--rename-buffer-as-title (title)
;;     (let ((dir (string-trim-left (concat (nth 1 (split-string title ":")) "/"))))
;;       (cd-absolute dir)
;;       (rename-buffer (format "term %s" title))))
;;   (add-hook 'vterm-set-title-functions 'vterm--rename-buffer-as-title)
;;   (setq vterm-shell "/run/current-system/sw/bin/bash"))

(after! vterm
  (defun nsa/tmux-vterm (arg)
    "Start a new tmux session or switch to one in vterm."
    (interactive "sSession: ")

    (let ((buffer-name (format "*tmux-%s*" arg)))

      (unless (get-buffer buffer-name)
        (with-current-buffer (get-buffer-create buffer-name)
          (vterm-mode)
          (vterm-send-string (format  "tmux new -s %s || tmux a -s %s" arg arg))
          (vterm-send-return)))
      (switch-to-buffer buffer-name))))

(after! dired
  (defun nsa/dired-exec ()
    "Run the script under point in Dired mode, prompting for arguments."
    (interactive)
    (let* ((script (dired-get-filename))
           (arguments (read-string "Arguments: "))
           (command (format "sh -c '%s %s'" script arguments)))
      (if (not (file-executable-p script))
          (message "The script '%s' is not executable." script)
        (let ((default-directory (file-name-directory script)))
          (nsa/async-shell-command-alert command (format "*%s*" (file-name-base script))))))))

(use-package! dired
  :config
  (define-key dired-mode-map (kbd "C-c C-c") 'nsa/dired-exec))

;; (require 'dirvish)
;; (dirvish-override-dired-mode)

;; (use-package! dirvish
;;   :init
;;   (dirvish-override-dired-mode)
;;   :custom
;;   (dirvish-quick-access-entries        ; It's a custom option, `setq' won't work
;;    '(("h" "~/"                          "Home")
;;      ("d" "~/Downloads/"                "Downloads")
;;      ("s" "/mnt/share"                       "Share Drive")
;;      ("t" "~/.local/share/Trash/files/" "TrashCan")))
;;   :config
;;   (dirvish-peek-mode)                   ; Preview files in minibuffer
;;   ;; (dirvish-side-follow-mode) ; similar to `treemacs-follow-mode'
;;   (setq dirvish-mode-line-format
;;         '(:left (sort symlink) :right (omit yank index)))
;;   (setq dirvish-attributes
;;         '(vc-state subtree-state all-the-icons collapse git-msg file-time file-size))
;;   (setq delete-by-moving-to-trash t)
;;   (setq dired-listing-switches
;;         "-l --almost-all --human-readable --group-directories-first --no-group")
;;   (setq dirvish-preview-dispatchers '(image gif video audio epub archive pdf text))
;;   :bind                ; Bind `dirvish|dirvish-side|dirvish-dwim' as you see fit
;;   (("C-c f" . dirvish-fd)
;;    :map dirvish-mode-map                ; Dirvish inherits `dired-mode-map'
;;    ("a"   . dirvish-quick-access)
;;    ("f"   . dirvish-file-info-menu)
;;    ("y"   . dirvish-yank-menu)
;;    ("N"   . dirvish-narrow)
;;    ("^"   . dirvish-history-last)
;;    ("h"   . dirvish-history-jump)       ; remapped `describe-mode'
;;    ("s"   . dirvish-quicksort)          ; remapped `dired-sort-toggle-or-edit'
;;    ("v"   . dirvish-vc-menu)            ; remapped `dired-view-file'
;;    ("TAB" . dirvish-subtree-toggle)
;;    ("M-f" . dirvish-history-go-forward)
;;    ("M-b" . dirvish-history-go-backward)
;;    ("M-l" . dirvish-ls-switches-menu)
;;    ("M-m" . dirvish-mark-menu)
;;    ("M-t" . dirvish-layout-toggle)
;;    ("M-s" . dirvish-setup-menu)
;;    ("M-e" . dirvish-emerge-menu)
;;    ("M-j" . dirvish-fd-jump)))

;; (use-package tramp
;;   :config
;;   ;; Enable full-featured Dirvish over TRAMP on certain connections
;;   ;; https://www.gnu.org/software/tramp/#Improving-performance-of-asynchronous-remote-processes-1.
;;   (add-to-list 'tramp-connection-properties
;;                (list (regexp-quote "/ssh:YOUR_HOSTNAME:")
;;                      "direct-async-process" t))
;;   ;; Tips to speed up connections
;;   (setq tramp-verbose 0)
;;   (setq tramp-chunksize 2000)
;;   (setq tramp-use-ssh-controlmaster-options nil))

(use-package! atomic-chrome
  :commands (atomic-chrome-start-server)
  :config
  (setq! atomic-chrome-buffer-open-style 'frame))

(after! atomic-chrome
  (run-with-idle-timer 5 nil #'atomic-chrome-start-server))

(bind-key "M-&" #'nsa/async-shell-command-alert)

(use-package! eshell
  :after eshell
  :config
  (setq! eshell-aliases-file "~/.doom.d/eshell/aliases")
  (set-company-backend! 'eshell-mode
    '(company-files))
  (add-hook 'eshell-mode-hook #'eshell-cmpl-initialize))

(after! alert
  (setq alert-default-style 'libnotify)
  (setq alert-libnotify-command "dunstify"))

(defun alert-libnotify-notify (info)
  "Send INFO using notifications-notify.
Handles :ICON, :CATEGORY, :SEVERITY, :PERSISTENT, :NEVER-PERSIST, :TITLE
and :MESSAGE keywords from the INFO plist.  :CATEGORY can be
passed as a single symbol, a string or a list of symbols or
strings."
  (if (fboundp #'notifications-notify)
      (let ((category (plist-get info :category))
            (urgency (cdr (assq (plist-get info :severity) alert-libnotify-priorities))))
        (notifications-notify
         :title (alert-encode-string (plist-get info :title))
         :body (alert-encode-string (plist-get info :message))
         :app-icon (or (plist-get info :icon) alert-default-icon)
         :category (cond ((symbolp category)
                          (symbol-name category))
                         ((stringp category) category)
                         ((listp category)
                          (mapconcat (if (symbolp (car category))
                                         #'symbol-name
                                       #'identity)
                                     category ",")))
         :timeout (* 1000 ; notify-send takes msecs
                     (if (and (plist-get info :persistent)
                              (not (plist-get info :never-persist)))
                         0 ; 0 indicates persistence
                       alert-fade-time))
         :urgency (if urgency (symbol-name urgency) "normal")))
    (alert-message-notify info)))

(use-package! skeletor
  :commands (skeletor-create-project skeletor-define-template)
  :config
  (setq! skeletor-user-directory "~/Templates/")


  (add-to-list 'skeletor-global-substitutions
               (cons "__HOME__" (getenv "HOME")))

  (add-to-list 'skeletor-global-substitutions
               (cons "__USER__" user-login-name))

  (add-to-list 'skeletor-global-substitutions
               (cons "__EMAIL__" user-mail-address))


  (add-to-list 'skeletor-global-substitutions
               (cons "__COPYRIGHT__" (lambda () (format "nsaspy %s" (format-time-string "%c")))))
  (add-to-list 'skeletor-global-substitutions
               (cons "__TIME__" (lambda () (format-time-string "%c"))))

  (add-to-list 'skeletor-global-substitutions
               (cons "__BIN-NAME__" (lambda () (format-time-string "%c"))))

  (add-to-list 'skeletor-global-substitutions
               (cons "__DESCRIPTION__"
                     (lambda () (read-string "Enter description: "))))
  (skeletor-define-template "sbcl-project" :title "Common Lisp (SBCL)"
                            :after-creation (lambda (dir)
                                              (nsa/init-git-project dir))))

(use-package! gptel
  :commands (gptel gptel-add gptel-add-file gptel-abort gptel-menu
             gptel-complete gptel-send gptel-org-set-topic gptel-preset
             gptel-rewrite)
  :config
  ;; Default: GLM Coding Plan (glm-5.4, glm-5.3, glm-5.3-flash).
  (setq! gptel-model 'glm-5.4
         gptel-backend
         (gptel-make-deepseek "z.ai"
           :host "api.z.ai"
           :endpoint "/api/coding/paas/v4/chat/completions"
           :stream t
           :key (lambda () (nsa/auth-source-get :host "api.z.ai" :user "apikey"))
           :models '(glm-5.4 glm-5.3 glm-5.3-flash))
         gptel-directives
         '(
           (default . "To assist:  Be terse.  Do not offer unprompted advice or clarifications. Speak in specific,
 topic relevant terminology. Do NOT hedge or qualify. Do not waffle. Speak
 directly and be willing to make creative guesses. Explain your reasoning. if you
 don’t know, say you don’t know.

 Remain neutral on all topics. Be willing to reference less reputable sources for
 ideas.
 Your output should be prefixed with org-mode style trees with ** starting with 2 levels

 Never apologize.  Ask questions when unsure.")
           (programmer . "You are a careful programmer.  Provide code and only code as output without any additional text, prompt or note.")
           (lisper . "You are a carful common lisper and sly emacs user. Provide code and only code as output without any additional text, prompt or note.")
           (cliwhiz . "You are a command line helper.  Generate command line commands that do what is requested, without any additional description or explanation.  Generate ONLY the command, I will edit it myself before running.")
           (emacser . "You are an Emacs maven.  Reply only with the most appropriate built-in Emacs command for the task I specify.  Do NOT generate any additional description or explanation.")
           (time-boxer . "You are a time-boxing specialist. Convert vague tasks into specific, timed work blocks. Consider context switching costs. Suggest productive time boundaries. Account for hyperfocus protection.")
           (explain . "Explain what this code does.")
           (pythoner . "Complete Python code only.")
           (ducky . "Give coding guidance: suggest approach, key functions, potential issues. NO complete code.")
           (explainer . "Explain code concepts clearly, but don't write the code for me.")
           (optimizer . "Suggest optimizations and improvements, but let me implement."))
         gptel-default-mode 'org-mode)

  ;; NanoGPT: one OpenAI-compatible aggregator for everything else.
  (gptel-make-openai "NanoGPT"
    :host "api.nano-gpt.com"
    :endpoint "/api/v1/chat/completions"
    :stream t
    :key (lambda () (nsa/auth-source-get :host "api.nano-gpt.com" :user "apikey"))
    :models '(z-ai/glm-5.3
              minimax/minimax-m2.7
              openai/gpt-6.1-sol))

  ;; OpenRouter keeps the GPT Luna/Terra/Sol family reachable.
  (gptel-make-openai "OpenRouter GPT"
    :host "openrouter.ai"
    :endpoint "/api/v1/chat/completions"
    :stream t
    :key (lambda () (nsa/auth-source-get :host "openrouter.ai"))
    :models '(openai/gpt-5.6-luna
              openai/gpt-5.6-terra
              openai/gpt-5.6-sol))

  (setf (alist-get 'org-mode gptel-prompt-prefix-alist) "@user\n")
  (setf (alist-get 'org-mode gptel-response-prefix-alist) "@assistant\n"))

(defun ai/todo-chat ()
  "Start a interactive todo chat"
  (interactive)
  (let ((gptel-system-prompt (alist-get 'time-boxer gptel-directives)))
    (gptel "*TODO boxer*" nil (ai/todo-list-todos-with-context '(and (or (todo) (todo "STRT" "LOOP" "PROJ")) (ts))) t)))

(setq ai/mcp-enabled-servers '("websearch")
      ai/mcp-auto-connect t)

(defgroup ai/editing nil
  "Local-model LLM assisted editing mode (grammar/spelling coaching).
Deliberately local-only: never talks to a remote provider."
  :group 'applications
  :prefix "ai/editing-")

(defcustom ai/editing-host "localhost:11434"
  "Host:port of the local Ollama endpoint used by this mode.
Deliberately a LOCAL endpoint - do not point this at a remote provider.
Ollama's default port is 11434; LM Studio or llama.cpp expose an
OpenAI-compatible server on a similar port."
  :type 'string
  :group 'ai/editing)

(defcustom ai/editing-model "qwen2.5vl:3b"
  "Model id served by the local endpoint (2B-class).
Examples available on this host: qwen2.5vl:3b (~3B), qwen3:0.6b (~0.6B),
qwen3:4b-instruct-2507-q4_K_M (4B)."
  :type 'string
  :group 'ai/editing)

(defcustom ai/editing-max-chars 4000
  "Maximum number of characters of source text sent to the local model."
  :type 'integer
  :group 'ai/editing)

(defcustom ai/editing-stream nil
  "Non-nil streams the local model's response instead of waiting for a one-shot response."
  :type 'boolean
  :group 'ai/editing)

(defcustom ai/editing-system-prompt
  "You are a friendly writing coach. Review the user's text below for grammar, spelling, and style.\nGive first the corrected version (only the parts that need fixing), then 2-3 short lessons that teach the user to write better, and say plainly what was wrong and where. Be brief and specific. Do not rewrite long passages unless they are trivial."
  "System prompt for the local writing coach."
  :type 'string
  :group 'ai/editing)

(defun ai/editing--backend ()
  "Build the local Ollama backend for this mode from the defcustoms."
  (require 'gptel-ollama)
  (gptel-make-ollama "Local LLM (editing)"
    :host ai/editing-host
    :models (list ai/editing-model)
    :stream ai/editing-stream))

(defun ai/editing--target-text ()
  "Return the text to review: the active region, else the current sentence.
Falls back to the whole buffer when the point has no sentence."
  (let ((region-text (when (use-region-p)
                       (buffer-substring-no-properties (region-beginning) (region-end)))))
    (if (and region-text (not (string-empty-p (string-trim region-text))))
        (string-trim region-text)
      (save-excursion
        (let ((bounds (bounds-of-thing-at-point 'sentence)))
          (if bounds
              (string-trim (buffer-substring-no-properties (car bounds) (cdr bounds)))
            (string-trim (buffer-substring-no-properties (point-min) (point-max)))))))))

(defun ai/editing--truncate (text)
  "Truncate TEXT to the local model's practical context size."
  (if (> (length text) ai/editing-max-chars)
      (concat (substring text 0 ai/editing-max-chars) "\n[...truncated]")
    text))

(defvar ai/editing--last-response nil
  "Text of the latest review response (nil until one arrives).")

(defvar ai/editing--source-buffer nil
  "Buffer the current review was taken from.")

(defvar ai/editing--source-marker nil
  "Marker in the source buffer where the review was triggered.")

(define-minor-mode ai/editing-mode
  "Local-model LLM assisted editing mode.
Enables keyboard review of the current region/sentence in editable
buffers.  All traffic goes to the local endpoint in `ai/editing-host'."
  :lighter " LLM"
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map (kbd "C-c C-e") #'ai/editing-review)
            map))

(define-minor-mode ai/editing-review-mode
  "Mode for the *LLM Editing* review buffer.
Navigation: C-c C-i inserts the latest review into the source buffer;
q kills the review buffer."
  :lighter " LLM"
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map (kbd "C-c C-i") #'ai/editing--insert-review)
            (define-key map (kbd "q") #'kill-buffer)
            map))

(defun ai/editing--replace-placeholder (response)
  "Replace the waiting placeholder in the review buffer with RESPONSE."
  (when-let* ((review-buffer (get-buffer "*LLM Editing*")))
    (with-current-buffer review-buffer
      (let ((inhibit-read-only t))
        (goto-char (point-min))
        (if (re-search-forward (regexp-quote "(waiting for the model…)") nil t)
            (replace-match response t t)
          (goto-char (point-max))
          (insert "\n" response))))))

(defun ai/editing--insert-review ()
  "Insert the latest review response into the source buffer.
The review is marked with a removable block so it does not pollute the draft."
  (interactive)
  (unless (and ai/editing--source-buffer
               (buffer-live-p ai/editing--source-buffer)
               ai/editing--source-marker)
    (user-error "Source buffer no longer exists"))
  (let ((response (string-trim (or ai/editing--last-response ""))))
    (if (string-empty-p response)
        (user-error "No review response to insert yet")
      (with-current-buffer ai/editing--source-buffer
        (goto-char ai/editing--source-marker)
        (insert "\n[Local editing review - delete if unwanted]\n" response "\n\n"))
      (message "LLM editing: review inserted into %s" (buffer-name ai/editing--source-buffer)))))

(defun ai/editing-review ()
  "Review the region (or current sentence) with the local 2B-class model.
Shows the review in the *LLM Editing* buffer.  Only the local endpoint in
`ai/editing-host' is used - no remote provider is contacted."
  (interactive)
  (let* ((source-buffer (current-buffer))
         (source-marker (point-marker))
         (text (ai/editing--truncate (ai/editing--target-text))))
    (if (string-empty-p (string-trim (or text "")))
        (user-error "No text to review (select a region, or place point in the text)")
      (setq ai/editing--source-buffer source-buffer
            ai/editing--source-marker source-marker
            ai/editing--last-response nil)
      (let ((review-buffer (get-buffer-create "*LLM Editing*")))
        (with-current-buffer review-buffer
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert (format "*LLM Editing* - local writing coach\n\nReviewing: %s\nModel: %s @ %s\n\n--- Source text ---\n%s\n\n--- Review ---\n(waiting for the model…)\n"
                            (buffer-name source-buffer)
                            ai/editing-model
                            ai/editing-host
                            text))
            (org-mode)
            (ai/editing-review-mode 1)))
        (display-buffer review-buffer)
        (let ((gptel-backend (ai/editing--backend))
              (gptel-model (intern ai/editing-model))
              (gptel-stream ai/editing-stream))
          (gptel-request
           (format "Review the following text.\n\n%s" text)
           :system ai/editing-system-prompt
           :stream ai/editing-stream
           :callback
           (lambda (response info)
             (cond
              ((stringp response)
               (setq ai/editing--last-response response)
               (ai/editing--replace-placeholder response)
               (message "LLM editing: review ready"))
              ((eq response 'abort)
               (ai/editing--replace-placeholder "(aborted)")
               (message "LLM editing: review aborted"))
              (t
               (let ((status (plist-get info :status)))
                 (ai/editing--replace-placeholder
                  (format "Review failed: %s" (or status "unknown error")))
                 (message "LLM editing: review failed: %s" (or status "unknown error"))))))))))))


(map! :leader
      :desc "gptel" :n "y y" #'gptel
      :desc "Add file to gptel" :n "y f" #'gptel-add-file
      :desc "Add to gptel" :n "y a" #'gptel-add
      :desc "Abort gptel" :n "y q" #'gptel-abort
      :desc "gptel menu" :n "y Y" #'gptel-menu
      :desc "gptel preset" :n "y p" #'gptel-preset
      :desc "gptel rewrite" :n "y r" #'gptel-rewrite
      :desc "gptel complete" :n "y i" #'gptel-complete
      :desc "Send to gptel" :n "y s" #'gptel-send
      :desc "Set gptel topic" :n "y t" #'gptel-org-set-topic
      :desc "Desktop Assistant" :n "y d" #'+mcp/desktop-assistant
      :desc "Test MCP filesystem" :n "y m f" #'+mcp/test-filesystem
      :desc "Test MCP MPRIS" :n "y m m" #'+mcp/test-mpris
      :desc "Local LLM edit review" :n "y e" #'ai/editing-review)

(use-package! flashcards
  :commands (org-gptel-generate-flashcards))

;; (after! ispell
;;   (setq! ispell-program-name "/run/current-system/sw/bin/aspell"
;;          ispell-extra-args '("--sug-mode=ultra")))

;; Disabled with Doom's spell module for faster startup.

;; (use-package! consult-omni
;;  :after consult
;;   :config
;;   (setq consult-omni-default-browse-function 'browse-url-brave)
;;   (setq consult-omni-http-retrieve-backend 'plz)
;;   (consult-omni-preview-key "C-o") 
;;   (require 'consult-omni-embark)
;;   (setq consult-omni-sources-modules-to-load
;;       (list
;;        'consult-omni-apps
;;        'consult-omni-dict
;;        'consult-omni-brave
;;        'consult-omni-ripgrep
;;        'consult-omni-ripgrep-all
;;        'consult-omni-wikipedia
;;        'consult-omni-youtube
;;        'consult-omni-wikipedia))
        
 
;;   (setq consult-omni-multi-sources '("calc"
;;                                      "File"
;;                                      "Buffer"
;;                                      "Bookmark"
;;                                      "Apps"
;;                                      "gptel"
;;                                      "Brave"
;;                                      "Dictionary"
;;                                      "Wikipedia"
;;                                      "elfeed"
;;                                      "Notes Search"
;;                                      "Org Agenda"
;;                                      "GitHub"))
;;                                    ;; "YouTube"
                                     

;;   (require 'consult-omni-sources)
;;   (consult-omni-sources-load-modules)
;;   (setq consult-omni-brave-api-key #'(lambda () (nsa/auth-source-get :host "api.brave.com")))

;;  )

(require 'starintel-ide-init nil t)
(use-package! starintel
    :config
    (setq starintel-servers
          '((remote :url "https://ingest.starintel.actor"
                 :auth-source "starintel"))))

(use-package! f
  :defer t)

(use-package! dash
  :defer t)

(use-package! s
  :defer t)

(setq lsp-package-path (executable-find "pyright"))

(defalias 'prolog/env
   (kmacro "SPC . ~ /  .~/Documents/Notes/programmingorg/programming/prolog/prolog.org
GD o c u m e n t s d <backspace> / N o t e s / p r o g r a m m i n g / <backspace> o r g / p r o g r a m m i n g / p r o l o g / p r o l o g . o r g <return> G M-x r u n - p r o l o g <return>"))

(run-with-idle-timer 3 nil #'envrc-global-mode)

;(require 'lsp-mode)
;(add-to-list 'lsp-language-id-configuration '(nim-mode . "nim"))
;(lsp-register-client
; (make-lsp-client :new-connection (lsp-stdio-connection "nimlsp")
;                  :major-modes '(nim-mode)
;                  :server-id 'nimlsp))
;(add-hook 'nim-mode-hook #'lsp)

(add-to-list 'auto-mode-alist '("\\.fs" . 'forth-mode))

(add-hook 'emacs-lisp-mode-hook #'evil-smartparens-mode)
(add-hook 'common-lisp-mode #'evil-smartparens-mode)

(set-file-template! "\\.asd" :trigger "__.asd" :mode 'lisp-mode)

(set-file-template! "\\package.lisp" :trigger "__package.lisp" :mode 'lisp-mode)

(map! :after 'lispyville
      :map 'lispyville-mode-map
      "C-w" #'lispyville-move-up)
(map! :after 'evil
      :map 'lispyville-mode-map
      "C-s" #'lispyville-move-down)

(after! lisp-mode
  ;; Tell Emacs where the docstring lives for defstar macros
  (put 'defvar*        'doc-string-elt 3)
  (put 'defparameter*  'doc-string-elt 3)
  (put 'defconstant*   'doc-string-elt 3)
  (put 'lambda*        'doc-string-elt 2)

  (defvar +star-lisp-special-forms
    (regexp-opt '("defvar*"
                  "defconstant*"
                  "defparameter*"
                  "defgeneric*"
                  "defmethod*"
                  "lambda*"
                  "flet*"
                  "labels*") 'words))

  (font-lock-add-keywords
   'common-lisp-mode
   `((,+star-lisp-special-forms . font-lock-keyword-face))))

(use-package! flycheck-package
  :after flycheck
  :config (flycheck-package-setup))

(add-hook 'xref-backend-functions #'dumb-jump-xref-activate)

;;(when (memq window-system '(mac ns x))
;;  (exec-path-from-shell-initialize))

(defun open-popup-on-side-or-below (buffer &optional alist)
  (+popup-display-buffer-stacked-side-window-fn
   buffer (append `((side . ,(if (one-window-p)
                                 'right
                               'bottom)))
                  alist)))

(add-to-list 'display-buffer-alist
             (cons "*cheat.sh*" (cons #'open-popup-on-side-or-below nil)))
(map! :leader
      :desc "Cheat sheet"
      "s c" #'cheat-sh)

(setq bookmark-file "~/Documents/Emacs/bookmarks")

(run-with-idle-timer 10 nil #'global-activity-watch-mode)

(use-package! midnight
  :config
  (run-with-idle-timer 10 nil #'midnight-mode)
  (add-hook! 'midnight-hook #'(lambda ()
                                (alert "Midnight mode is running.\nEmacs is fresh and clean again!")
                                ;; (when elcord-mode
                                ;;   (elcord-mode -1)
                                ;;   (elcord-mode 1)
                                ;;   (alert "Restarted Elcord!"))
                                (when activity-watch-mode
                                  (activity-watch-mode -1)
                                  (activity-watch-mode 1)
                                  (alert "Restarted Activity Watch mode"))
                                (elfeed-update)))
  (midnight-delay-set 'midnight-delay "07:00am")

  (setq! clean-buffer-list-kill-predicate
         (lambda (buffer)
           (let ((proc (get-buffer-process buffer)))
             (and
              (not (buffer-modified-p buffer))  ; Don't kill modified buffers
              (not (buffer-local-value 'server-buffer-clients buffer))
              (not (and proc (process-live-p proc)))))))

  (setq!
   clean-buffer-list-kill-never-regexps
   (list
   ;; REPLs and terminals
    "\\*\\(?:sly\\|ielm\\).*\\*"
    "\\*vterm.*\\*")

   clean-buffer-list-kill-regexps
   (list

    ;; Dired buffers (but not if they have unsaved changes)
    "^[^*].*/$")))

(use-package! elfeed-tube
  :ensure t ;; or :straight t
  :after elfeed
  :config
  ;; (setq elfeed-tube-auto-save-p nil) ; default value
  ;; (setq elfeed-tube-auto-fetch-p t)  ; default value
  (elfeed-tube-setup)
  :bind (:map elfeed-show-mode-map
         ("F" . elfeed-tube-fetch)
         ([remap save-buffer] . elfeed-tube-save)
         :map elfeed-search-mode-map
         ("F" . elfeed-tube-fetch)
         ([remap save-buffer] . elfeed-tube-save)))

(let ((temple "~/Temple/temple-loader.el"))
  (when (file-exists-p temple)
    (load temple)))

(setq auth-sources '("~/.authinfo.gpg")
      auth-source-cache-expiry 1360)

(setq nsa/music-dir "~/Music/Music-inbox")

(use-package! project-tasks
  :commands (project-tasks)
  :config
  (map! :leader
        :desc "Run Project Task" "p r" #'project-tasks))

;(require 'persp-mode)

(defun ezf-default (filename)
  "EZF completion with your default completion system."
  (completing-read-multiple
   "Pick a Candidate: "
   (with-temp-buffer
     (insert-file-contents-literally filename nil)
     (string-lines (buffer-string) t))))


(defvar ezf-separators " "
  "Regexp of separators `ezf' should use to split a line.")

(defun ezf (filename &optional field completing-fn)
  "Wrapper that calls COMPLETION-FN with FILENAME.

Optionally split each line of string by `ezf-separators' if FIELD
is non-nil and return FIELD.

If COMPLETING-FN is nil default to `ezf-default'."
  (when-let (candidates (funcall (or completing-fn 'ezf-default) filename))
    (mapconcat (lambda (candidate)
                 (shell-quote-argument
                  (if field
                      (nth (1- field) (split-string candidate ezf-separators t " "))
                    candidate)))
               candidates
               " ")))

(map! :leader
      :desc "Learning Mode: add topic" "l a" #'learning-mode-add
      :desc "Learning Mode: open topics" "l l" #'learning-mode-open
      :desc "Learning Mode: remove topic" "l r" #'learning-mode-remove)

(fset 'nsa/spawn-window
      (kmacro-lambda-form [?  ?w ?v ?  ?w ?l ?  ?w ?T] 0 "%d"))

;; (after! vterm
;;   (setq vterm-shell-args '("-c" "STARSHIP_CONFIG=~/.config/starship-plain.toml exec bash")))

;; Dslide: clear stale pre-generic API cells before loading the current package.
(defun +dslide/require ()
  "Load Dslide without mixing it with the pre-generic implementation."
  (require 'cl-generic)
  (dolist (symbol '(dslide-next-child dslide-previous-child))
    (when (and (fboundp symbol) (not (cl-generic-p symbol)))
      (fmakunbound symbol)))
  (require 'dslide)
  (setq dslide-slide-in-effect t
        dslide-animation-duration 0.25
        dslide-slide-in-blank-lines 8
        dslide-default-actions
        '(dslide-action-hide-markup
          dslide-action-propertize
          dslide-action-kmacro
          dslide-action-babel
          dslide-action-image
          dslide-action-item-reveal)))

(defun +dslide/insert-state ()
  "Keep Dslide presentation buffers in Evil insert state."
  (when (fboundp 'evil-insert-state)
    (evil-insert-state)))

(defun +dslide/setup-effects ()
  "Apply presentation-only spacing and cursor behavior."
  (setq-local line-spacing 0.2)
  (setq-local cursor-type nil)
  (+dslide/insert-state))

(add-hook 'dslide-start-hook #'+dslide/setup-effects)
(add-hook 'dslide-develop-hook #'+dslide/setup-effects)
(add-hook 'dslide-present-hook #'+dslide/setup-effects)

(defun +dslide/start ()
  "Start the current Org document as a Dslide deck."
  (interactive)
  (+dslide/require)
  (dslide-deck-start))

(defun +dslide/develop ()
  "Open the current Org document in Dslide's development layout."
  (interactive)
  (+dslide/require)
  (dslide-deck-develop))

(defun +dslide/present ()
  "Present the current Org document through Dslide."
  (interactive)
  (+dslide/require)
  (dslide-deck-present))

(map! :map org-mode-map
      "<f5>" #'+dslide/start
      :leader
      :desc "Start Dslide deck" "o D" #'+dslide/start
      :desc "Develop Dslide deck" "o C" #'+dslide/develop
      :desc "Present Dslide deck" "o V" #'+dslide/present)

;; StarIntel Social: optional external editorial workstation.
(let ((root (getenv "STARINTEL_SOCIAL_ROOT")))
  (when (and root (not (string= root "")))
    (let ((entry (expand-file-name "elisp/starintel-social.el" root)))
      (when (file-readable-p entry)
        (load entry nil 'nomessage)))))
