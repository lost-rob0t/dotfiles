;;; rules.lisp — LISA Rete production rules for CI-plan applicability and vetoes.
;;;
;;; LISA is loaded before this component; templates/rules live in LISA-USER as
;;; required by the LISA macro/package convention (verified on SBCL 2.6.9).

(in-package :lisa-user)

;;; ---------------------------------------------------------------------------
;;; Glob matching used by rule tests
;;; ---------------------------------------------------------------------------

(defun mo-split-path (string)
  (let ((parts nil)
        (start 0))
    (loop for index from 0 below (length string)
          when (char= (char string index) #\/)
            do (push (subseq string start index) parts)
               (setf start (1+ index)))
    (push (subseq string start) parts)
    (nreverse parts)))

(defun mo-wildcard-segment-match-p (pattern text)
  (labels ((rec (pattern-index text-index)
             (cond
               ((= pattern-index (length pattern))
                (= text-index (length text)))
               ((char= (char pattern pattern-index) #\*)
                (or (rec (1+ pattern-index) text-index)
                    (and (< text-index (length text))
                         (rec pattern-index (1+ text-index)))))
               ((= text-index (length text)) nil)
               ((or (char= (char pattern pattern-index) #\?)
                    (char= (char pattern pattern-index) (char text text-index)))
                (rec (1+ pattern-index) (1+ text-index)))
               (t nil))))
    (rec 0 0)))

(defun mo-segments-match-p (patterns segments)
  (cond
    ((null patterns) (null segments))
    ((string= (first patterns) "**")
     (or (mo-segments-match-p (rest patterns) segments)
         (and segments
              (mo-segments-match-p patterns (rest segments)))))
    ((null segments) nil)
    ((mo-wildcard-segment-match-p (first patterns) (first segments))
     (mo-segments-match-p (rest patterns) (rest segments)))
    (t nil)))

(defun mo-glob-match (glob path)
  "Match PATH against PATH GLOB with `*`, `?`, and `**` path segments."
  (and (stringp glob)
       (stringp path)
       (mo-segments-match-p (mo-split-path glob) (mo-split-path path))))

;;; ---------------------------------------------------------------------------
;;; Working-memory templates
;;; ---------------------------------------------------------------------------

(deftemplate ci-plan () (slot id) (slot enabled))
(deftemplate ci-plan-glob () (slot plan) (slot glob))
(deftemplate ci-changed-file () (slot path))
(deftemplate ci-match () (slot plan) (slot file))
(deftemplate ci-metric () (slot plan) (slot metric) (slot value))
(deftemplate ci-policy () (slot metric) (slot kind) (slot limit) (slot reason))
(deftemplate ci-capability () (slot id) (slot available))
(deftemplate ci-requirement () (slot plan) (slot capability))
(deftemplate ci-veto () (slot id) (slot reason) (slot rule))

;;; ---------------------------------------------------------------------------
;;; Production rules
;;; ---------------------------------------------------------------------------

(defrule ci-match-plan-glob ()
  (ci-plan (id ?plan) (enabled 1))
  (ci-plan-glob (plan ?plan) (glob ?glob))
  (ci-changed-file (path ?path))
  (test (mo-glob-match ?glob ?path))
  =>
  (assert (ci-match (plan ?plan) (file ?path))))

(defrule ci-reject-disabled ()
  (ci-plan (id ?plan) (enabled 0))
  =>
  (assert (ci-veto (id ?plan)
                   (reason "plan-disabled")
                   (rule "ci-reject-disabled"))))

(defrule ci-reject-missing-capability ()
  (ci-requirement (plan ?plan) (capability ?capability))
  (not (ci-capability (id ?capability) (available 1)))
  =>
  (assert (ci-veto (id ?plan)
                   (reason (format nil "missing-capability:~a" ?capability))
                   (rule "ci-reject-missing-capability"))))

(defrule ci-reject-policy-max ()
  (ci-metric (plan ?plan) (metric ?metric) (value ?value))
  (ci-policy (metric ?metric) (kind "max") (limit ?limit) (reason ?reason))
  (test (> ?value ?limit))
  =>
  (assert (ci-veto (id ?plan)
                   (reason (format nil "~a:~a>~a" ?reason ?value ?limit))
                   (rule "ci-reject-policy-max"))))

(defrule ci-reject-policy-min ()
  (ci-metric (plan ?plan) (metric ?metric) (value ?value))
  (ci-policy (metric ?metric) (kind "min") (limit ?limit) (reason ?reason))
  (test (< ?value ?limit))
  =>
  (assert (ci-veto (id ?plan)
                   (reason (format nil "~a:~a<~a" ?reason ?value ?limit))
                   (rule "ci-reject-policy-min"))))

;;; ---------------------------------------------------------------------------
;;; Raw working-memory assertion / harvest helpers
;;; ---------------------------------------------------------------------------

(defun mo-reset () (reset))
(defun mo-run () (run))

(defun mo-ensure (name)
  (lisa::ensure-meta-data-exists name))

(defun mo-assert-fact (name &rest slots)
  (mo-ensure name)
  (lisa::assert-fact (inference-engine)
                     (apply #'lisa::make-fact name slots)
                     :belief nil))

(defun mo-assert-plan (id enabled)
  (mo-assert-fact 'ci-plan (list 'id id) (list 'enabled enabled)))

(defun mo-assert-plan-glob (plan glob)
  (mo-assert-fact 'ci-plan-glob (list 'plan plan) (list 'glob glob)))

(defun mo-assert-changed-file (path)
  (mo-assert-fact 'ci-changed-file (list 'path path)))

(defun mo-assert-metric (plan metric value)
  (mo-assert-fact 'ci-metric
                  (list 'plan plan)
                  (list 'metric metric)
                  (list 'value value)))

(defun mo-assert-policy (metric kind limit reason)
  (mo-assert-fact 'ci-policy
                  (list 'metric metric)
                  (list 'kind kind)
                  (list 'limit limit)
                  (list 'reason reason)))

(defun mo-assert-capability (id available)
  (mo-assert-fact 'ci-capability
                  (list 'id id)
                  (list 'available available)))

(defun mo-assert-requirement (plan capability)
  (mo-assert-fact 'ci-requirement
                  (list 'plan plan)
                  (list 'capability capability)))

(defun mo-harvest-matches ()
  (let ((rows nil))
    (dolist (fact (get-fact-list (inference-engine)))
      (when (eq (fact-name fact) 'ci-match)
        (push (list (get-slot-value fact 'plan)
                    (get-slot-value fact 'file))
              rows)))
    (nreverse rows)))

(defun mo-harvest-vetoes ()
  (let ((rows nil))
    (dolist (fact (get-fact-list (inference-engine)))
      (when (eq (fact-name fact) 'ci-veto)
        (push (list (get-slot-value fact 'id)
                    (get-slot-value fact 'reason)
                    (get-slot-value fact 'rule))
              rows)))
    (nreverse rows)))

(export '(mo-reset mo-run
          mo-assert-plan mo-assert-plan-glob mo-assert-changed-file
          mo-assert-metric mo-assert-policy mo-assert-capability
          mo-assert-requirement
          mo-harvest-matches mo-harvest-vetoes))
