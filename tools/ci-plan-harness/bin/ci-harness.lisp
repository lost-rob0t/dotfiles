;;; ci-harness.lisp — CLI entrypoint for the CI plan harness MCP server.
(load "~/quicklisp/setup.lisp")

(let* ((root (uiop:pathname-parent-directory-pathname
              (uiop:pathname-directory-pathname
               (or *load-truename* #p"./bin/ci-harness.lisp")))))
  (asdf:load-asd (merge-pathnames "symbolic-ai-multi-objective.asd" root))
  (asdf:load-system "symbolic-ai-multi-objective" :verbose nil))

(in-package #:symbolic-ai-multi-objective)

(defparameter *cli-root*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-directory-pathname
    (or *load-truename* #p"./bin/ci-harness.lisp"))))

(load (merge-pathnames "fixtures/dotfiles-ci-plans.lisp" *cli-root*))

(defun %parse-cli-args (args)
  (let ((options (make-hash-table :test #'equal))
        (changed nil)
        (positional nil))
    (loop while args
          for arg = (pop args)
          do (cond
               ((string= arg "--kb")
                (setf (gethash "kb" options) (pop args)))
               ((string= arg "--goal")
                (setf (gethash "goal" options) (pop args)))
               ((string= arg "--changed")
                (push (pop args) changed))
               (t (push arg positional))))
    (values options (nreverse changed) (nreverse positional))))

(defun %cli-main ()
  (let ((args (uiop:command-line-arguments)))
    (cond
      ((equal (first args) "serve")
       (multiple-value-bind (options changed positional)
           (%parse-cli-args (rest args))
         (declare (ignore changed positional))
         (serve-mcp :kb-path (or (gethash "kb" options)
                                 (uiop:getenv "CI_HARNESS_KB")
                                 *default-kb-path*))))
      ((equal (first args) "project-kb")
       (format t "~A~%" (json-encode (harness-project-kb))))
      ((equal (first args) "seed-dotfiles")
       (multiple-value-bind (options changed positional)
           (%parse-cli-args (rest args))
         (declare (ignore changed positional))
         (let ((kb-path (or (gethash "kb" options) *default-kb-path*)))
           (with-kb (kb kb-path)
             (let ((count (seed-dotfiles-catalog kb)))
               (format t "~A~%"
                       (json-encode
                        (jobj "seeded" count
                              "kb" (namestring (kb-path kb))))))))))
      ((equal (first args) "select")
       (multiple-value-bind (options changed positional)
           (%parse-cli-args (rest args))
         (declare (ignore positional))
         (unless changed
           (error "select requires at least one --changed PATH option."))
         (let ((kb-path (or (gethash "kb" options)
                            (uiop:getenv "CI_HARNESS_KB")
                            *default-kb-path*))
               (goal (gethash "goal" options)))
           (with-kb (kb kb-path)
             (format t "~A~%"
                     (json-encode (select-plans-payload
                                   kb changed :goal goal)))))))
      (t
       (format *error-output*
               "usage: ci-harness serve [--kb PATH] | select --kb PATH [--goal G] --changed PATH... | seed-dotfiles [--kb PATH] | project-kb~%")
       (sb-ext:exit :code 2)))))

(%cli-main)
