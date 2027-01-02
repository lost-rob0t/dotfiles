;;; json.lisp — small jsown-backed JSON boundary helpers.

(in-package #:symbolic-ai-multi-objective)

(defun json-parse (text)
  (jsown:with-injective-reader
    (jsown:parse text)))

(defun json-encode (value)
  (jsown:to-json value))

(defun jobj (&rest pairs)
  "Construct a JSON object as a jsown :obj list.  PAIRS is alternating
string key and JSON value."
  (unless (evenp (length pairs))
    (error "jobj requires alternating key/value arguments."))
  (cons :obj
        (loop for (key value) on pairs by #'cddr
              collect (cons (string key) value))))

(defun jget (object key &optional default)
  "Look up string KEY in a parsed/constructed jsown object."
  (if (and (consp object) (eq (car object) :obj))
      (let ((found (assoc (string key) (cdr object) :test #'string=)))
        (if found (cdr found) default))
      default))

(defun jhas-p (object key)
  (and (consp object)
       (eq (car object) :obj)
       (not (null (assoc (string key) (cdr object) :test #'string=)))))

(defun jbool (value)
  (if value :true :false))

(defun jtrue-p (value)
  (or (eq value :true) (eq value t)))

(defun jfalse-p (value)
  (or (eq value :false) (eq value :null) (null value)))
