(in-package :lish-user)
;; Loads (via ~/.config/lish/lishrc) at every lish startup; -n/-i override.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((quicklisp-init (merge-pathnames "quicklisp/setup.lisp"
                                         (user-homedir-pathname))))
    (when (probe-file quicklisp-init)
      (load quicklisp-init))))
;; QL must be looked up at runtime: a literal (ql:quickload ...) fails at
;; reader time on machines without Quicklisp ("Package QL does not exist"),
;; before any (find-package :ql) guard could run.
(when (find-package :ql)
  (dolist (sys '("usocket" "uiop" "bt-semaphore" "slynk" "trivial-sockets"))
    (funcall (find-symbol "QUICKLOAD" :ql) sys)))
(format t "~&finished floating, ready to pwn!~%")
(when (and (find-package :asdf) (ignore-errors (asdf:find-system :slynk nil)))
  (ignore-errors (asdf:load-system :slynk))
  (when (find-package :slynk)
    ;; Runtime lookup: a literal slynk: symbol fails at read time when the
    ;; package is absent, even inside a find-package guard.
    (setf (fdefinition 'start-slynk)
          (lambda (&optional (slynk-port 4006))
            (funcall (find-symbol "CREATE-SERVER" :slynk) :port slynk-port :dont-close t)
            (print (format nil "Starting slynk on: ~d" slynk-port))))))
(when (find-package :bt)
  (defun print-thread-info ()
    (let* ((curr-thread (bt:current-thread))
           (curr-thread-name (bt:thread-name curr-thread))
           (all-threads (bt:all-threads)))
      (format t "Current thread: ~a~%~%" curr-thread)
      (format t "Current thread name: ~a~%~%" curr-thread-name)
      (format t "All threads:~% ~{~a~%~}~%" all-threads))
    nil))
