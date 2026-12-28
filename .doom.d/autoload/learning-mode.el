;;; learning-mode.el --- Learning Mode: a tiny persistent topic list -*- lexical-binding: t; -*-

(require 'subr-x)

(defgroup learning-mode nil
  "Learning Mode: a small persistent list of topics to learn."
  :group 'tools)

(defcustom learning-mode-topics-file
  (expand-file-name "~/Documents/Notes/org/learning-topics.org")
  "Org file holding the Learning Mode topic list (one top-level heading per topic)."
  :type 'file)

(defun learning-mode--ensure-file ()
  "Ensure the topics file exists, creating it with a minimal header if needed."
  (make-directory (file-name-directory learning-mode-topics-file) t)
  (unless (file-exists-p learning-mode-topics-file)
    (with-temp-file learning-mode-topics-file
      (insert "#+TITLE: Learning Topics\n")
      (insert "#+STARTUP: content\n"))))

(defun learning-mode--topics ()
  "Return the topic names (top-level headings) in the topics file, in file order."
  (let (topics)
    (when (file-exists-p learning-mode-topics-file)
      (with-temp-buffer
        (insert-file-contents learning-mode-topics-file)
        (goto-char (point-min))
        (while (re-search-forward "^\\*[ \t]+\\(.+?\\)[ \t]*$" nil t)
          (push (string-trim (match-string 1)) topics))
        (setq topics (nreverse topics))))
    topics))

(defun learning-mode--with-topics-buffer (thunk)
  "Run THUNK with the topics file as the current buffer.
Kill the buffer afterwards when it was created by us and is not displayed."
  (learning-mode--ensure-file)
  (let ((existing (get-file-buffer learning-mode-topics-file)))
    (let ((buffer (or existing (find-file-noselect learning-mode-topics-file))))
      (unwind-protect
          (with-current-buffer buffer
            (funcall thunk))
        (unless (or existing (get-buffer-window buffer))
          (kill-buffer buffer))))))

(defun learning-mode--append-topic (topic)
  "Append TOPIC as a top-level heading to the topics file."
  (learning-mode--with-topics-buffer
   (lambda ()
     (goto-char (point-max))
     (unless (bolp) (insert "\n"))
     (insert "\n* " topic "\n")
     (save-buffer))))

;;;###autoload
(defun learning-mode-add (topic)
  "Add TOPIC to the Learning Mode topic list."
  (interactive "sTopic to add: ")
  (let ((topic (string-trim topic)))
    (if (string-empty-p topic)
        (message "Learning Mode: empty topic")
      (if (member topic (learning-mode--topics))
          (message "Learning Mode: %s is already a topic" topic)
        (learning-mode--append-topic topic)
        (message "Learning Mode: added %s" topic)))))

;;;###autoload
(defun learning-mode-open ()
  "Open the Learning Mode topic list for review."
  (interactive)
  (learning-mode--ensure-file)
  (find-file learning-mode-topics-file))

(defun learning-mode--remove-topic (topic)
  "Remove TOPIC (heading and subtree) from the topics file."
  (let ((removed nil))
    (learning-mode--with-topics-buffer
     (lambda ()
       (save-excursion
         (goto-char (point-min))
         (when (re-search-forward (concat "^\\*[ \\t]+" (regexp-quote topic) "[ \\t]*$") nil t)
           (let ((start (match-beginning 0))
                 (end (save-excursion
                        (goto-char (match-end 0))
                        (if (re-search-forward "^\\*[ \\t]+" nil t)
                            (match-beginning 0)
                          (point-max)))))
             (setq removed t)
             (delete-region start end)
             (save-buffer))))))
    (if removed
        (message "Learning Mode: removed %s" topic)
      (message "Learning Mode: no topic named %s" topic))
    removed))

;;;###autoload
(defun learning-mode-remove ()
  "Remove a TOPIC (heading and subtree) from the Learning Mode topic list."
  (interactive)
  (let ((topics (learning-mode--topics)))
    (if (null topics)
        (message "Learning Mode: no topics yet")
      (learning-mode--remove-topic
       (completing-read "Remove topic: " topics nil t nil)))))

(provide 'learning-mode)
;;; learning-mode.el ends here
