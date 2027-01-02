;;; harness.lisp — minimal test harness for the CI plan harness gates.

(in-package #:symbolic-ai-multi-objective)

(defvar *checks-passed* 0)
(defvar *checks-failed* 0)
(defvar *test-groups* 0)
(defvar *tmp-root*
  (format nil "/tmp/opencode/ci-harness-tests-~D-~D/"
          (get-universal-time) (random 1000000000)))

(defun check (label condition &optional detail)
  (if condition
      (progn
        (incf *checks-passed*)
        (format t "PASS  ~A~%" label)
        t)
      (progn
        (incf *checks-failed*)
        (format t "FAIL  ~A~@[ :: ~A~]~%" label detail)
        nil)))

(defun check-equal (label expected actual &key (test #'equal))
  (check label
         (funcall test expected actual)
         (format nil "expected ~S got ~S" expected actual)))

(defun check-true (label value)
  (check label (not (null value)) (format nil "got ~S" value)))

(defun check-false (label value)
  (check label (null value) (format nil "got ~S" value)))

(defun check-near (label expected actual &optional (epsilon 1d-6))
  (check label
         (<= (abs (- (float expected 1d0) (float actual 1d0))) epsilon)
         (format nil "expected ~S got ~S" expected actual)))

(defun make-test-dir (name)
  (let ((dir (merge-pathnames (format nil "~A/" name)
                              (uiop:ensure-directory-pathname *tmp-root*))))
    (ensure-directories-exist dir)
    dir))

(defmacro with-test-kb ((var name) &body body)
  (let ((dir (gensym "DIR")))
    `(let ((,dir (merge-pathnames (format nil "~A/" ,name)
                                  (uiop:ensure-directory-pathname *tmp-root*))))
       (ensure-directories-exist ,dir)
       (unwind-protect
            (with-kb (,var ,dir)
              ,@body)
         (ignore-errors
           (uiop:delete-directory-tree ,dir :validate t :if-does-not-exist :ignore))))))

(defun run-test-group (name function)
  (incf *test-groups*)
  (format t "~&TEST ~A~%" name)
  (handler-case
      (funcall function)
    (error (condition)
      (incf *checks-failed*)
      (format t "FAIL  ~A (unhandled error: ~A)~%" name condition))))

(defun print-summary ()
  (format t "~&RESULT: ~D checks passed, ~D checks failed, ~D test groups~%"
          *checks-passed* *checks-failed* *test-groups*)
  (when (plusp *checks-failed*)
    (sb-ext:exit :code 1)))
