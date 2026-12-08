;;; ai-image-tools.el --- gptel tools for inline image generation -*- lexical-binding: t; -*-

(require 'ai-image)
(require 'ai-image-progress)
(require 'ai-gptel-tool)
(require 'cl-lib)
(require 'gptel)
(require 'subr-x)

(defconst ai/image-agent-instructions
  "

Image and prompt-template rules:
- When the user asks to create, draw, render, generate, redesign, or edit an image, use GenerateImage or EditImage instead of only describing what the image should look like.
- Use ListPromptTemplates and ReadPromptTemplate when the user refers to a reusable visual prompt or named design system. Preserve the template's supplied wording and constraints when building the final image prompt.
- GenerateImage and EditImage return an Org file link. Include that exact [[file:...]] link in the final response. Do not replace it with a pathname or Markdown link. The chat UI renders the Org link inline.
- Do not claim an image was generated until the image tool returns successfully.")

(defun ai/image-chat-generate (callback prompt)
  "Validate PROMPT, then generate an image and invoke CALLBACK."
  (if (string-empty-p (string-trim (or prompt "")))
      (funcall callback "ERROR: Image prompt is empty")
    (ai/image-tool-generate prompt callback)))

(defun ai/image-chat-edit (callback file prompt)
  "Validate FILE and PROMPT, then edit the image and invoke CALLBACK."
  (cond
   ((string-empty-p (string-trim (or prompt "")))
    (funcall callback "ERROR: Image edit prompt is empty"))
   ((not (file-readable-p (expand-file-name file)))
    (funcall callback (format "ERROR: Image is not readable: %s" file)))
   (t
    (ai/image-tool-edit (expand-file-name file) prompt callback))))

(defun ai/image-register-gptel-tools ()
  "Register image generation, editing, and prompt-template tools with gptel."
  (ai/gptel-register-tool
   "GenerateImage" #'ai/image-chat-generate "image"
   "Generate a finished image from a complete prompt with the configured OpenRouter image model. Returns an Org file link that must be included verbatim in the final response."
   :args '((:name "prompt"
            :type string
            :description "Complete image-generation prompt"))
   :async t
   :include t
   :tools 'ai/agent-tools)

  (ai/gptel-register-tool
   "EditImage" #'ai/image-chat-edit "image"
   "Edit a local PNG, JPEG, or WebP from a complete edit instruction using the configured OpenRouter image model. Returns an Org file link that must be included verbatim in the final response."
   :args '((:name "file"
            :type string
            :description "Absolute or expanded local image path")
           (:name "prompt"
            :type string
            :description "Complete image-edit instruction"))
   :async t
   :include t
   :tools 'ai/agent-tools)

  (ai/gptel-register-tool
   "ListPromptTemplates" #'ai/image-tool-list-templates "image"
   "List reusable .prompt template names available to the Emacs image workflow."
   :include t
   :tools 'ai/agent-tools)

  (ai/gptel-register-tool
   "ReadPromptTemplate" #'ai/image-tool-read-template "image"
   "Read one reusable prompt template verbatim before composing an image prompt."
   :args '((:name "name"
            :type string
            :description "Template name without the .prompt extension"))
   :include t
   :tools 'ai/agent-tools))

(provide 'ai-image-tools)
;;; ai-image-tools.el ends here
