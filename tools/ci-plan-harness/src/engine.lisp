;;; engine.lisp — multi-objective CI-plan selection over LISA verdicts and the
;;; Tek9-backed KB.

(in-package #:symbolic-ai-multi-objective)

;;; ---------------------------------------------------------------------------
;;; Data model
;;; ---------------------------------------------------------------------------

(defstruct (objective (:constructor %make-objective (id metric direction weight goal))
                      (:copier nil))
  id metric direction weight goal)

(defun make-objective (&key id metric direction weight goal)
  (unless (and (stringp id) (plusp (length id)))
    (error "Objective id must be a non-empty string."))
  (unless (and (stringp metric) (plusp (length metric)))
    (error "Objective metric must be a non-empty string."))
  (let ((dir (string-downcase (string direction))))
    (unless (member dir '("maximize" "minimize") :test #'string=)
      (error "Objective direction must be maximize or minimize, got ~S." direction))
    (unless (and (realp weight) (plusp weight))
      (error "Objective weight must be positive, got ~S." weight))
    (when goal
      (unless (and (stringp goal) (plusp (length goal)))
        (error "Objective goal must be nil or a non-empty string.")))
    (%make-objective id metric dir weight goal)))

(defun objective-from-fact (fact)
  (make-objective :id (kb-fact-id fact)
                  :metric (kb-fact-slot fact :metric)
                  :direction (kb-fact-slot fact :direction)
                  :weight (kb-fact-slot fact :weight)
                  :goal (kb-fact-slot fact :goal)))

(defstruct (veto-record (:constructor make-veto-record (id reason rule))
                        (:copier nil))
  id reason rule)

(defstruct (candidate-score
             (:constructor %make-candidate-score
                 (&key id metrics utility weighted-score pareto-p))
             (:copier nil))
  id
  metrics
  utility
  weighted-score
  pareto-p)

(defun candidate-score-metric (candidate metric)
  (cdr (assoc metric (candidate-score-metrics candidate) :test #'string=)))

(defun candidate-score-utility-value (candidate metric)
  (cdr (assoc metric (candidate-score-utility candidate) :test #'string=)))

(defstruct (solve-result
             (:constructor %make-solve-result
                 (&key objectives evaluated eligible vetoed vetoes ranked
                       frontier batches matches))
             (:copier nil))
  objectives
  evaluated
  eligible
  vetoed
  vetoes
  ranked
  frontier
  batches
  matches)

(defstruct (option-summary (:constructor make-option-summary (id metrics))
                           (:copier nil))
  id
  metrics)

;;; ---------------------------------------------------------------------------
;;; Resolution helpers
;;; ---------------------------------------------------------------------------

(defun %metric-slot-key (metric)
  (intern (string-upcase metric) :keyword))

(defun %enabled-value (raw)
  (cond
    ((numberp raw) (if (zerop raw) 0 1))
    ((null raw) 1)
    (t (if raw 1 0))))

(defun %resolve-objectives (kb goal objective-ids override)
  (let* ((all (if override
                  (copy-list override)
                  (mapcar #'objective-from-fact (kb-query kb "objective"))))
         (filtered
           (remove-if-not
            (lambda (objective)
              (let ((objective-goal (objective-goal objective)))
                (if goal
                    (or (null objective-goal)
                        (string= objective-goal goal))
                    t)))
            all))
         (filtered
           (if objective-ids
               (remove-if-not
                (lambda (objective)
                  (member (objective-id objective)
                          objective-ids
                          :test #'string=))
                filtered)
               filtered)))
    (when (null filtered)
      (error "No objectives apply to goal ~S." goal))
    (let ((seen-ids (make-hash-table :test #'equal))
          (seen-metrics (make-hash-table :test #'equal)))
      (dolist (objective filtered)
        (when (gethash (objective-id objective) seen-ids)
          (error "Duplicate objective id ~S." (objective-id objective)))
        (setf (gethash (objective-id objective) seen-ids) t)
        (when (gethash (objective-metric objective) seen-metrics)
          (error "Duplicate objective metric ~S." (objective-metric objective)))
        (setf (gethash (objective-metric objective) seen-metrics) t)))
    filtered))

(defun %resolve-policies-with-default (kb goal)
  (let ((policies (kb-query kb "policy")))
    (remove-if-not
     (lambda (policy)
       (let ((metric (kb-fact-slot policy :metric))
             (kind (kb-fact-slot policy :kind))
             (limit (kb-fact-slot policy :limit))
             (reason (kb-fact-slot policy :reason)))
         (unless (and (stringp metric)
                      (stringp kind)
                      (member (string-downcase kind) '("max" "min") :test #'string=)
                      (realp limit)
                      (stringp reason))
           (error "Invalid policy fact ~A: ~S"
                  (kb-fact-id policy)
                  (kb-fact-slots policy)))
         (let ((policy-goal (kb-fact-slot policy :goal)))
           (cond
             ((null policy-goal) t)
             ((null goal) t)
             (t (string= policy-goal goal))))))
     policies)))

(defun %resolve-capabilities (kb override)
  (if override
      (mapcar (lambda (id)
                (unless (and (stringp id) (plusp (length id)))
                  (error "Capability id must be a non-empty string."))
                (cons id 1))
              override)
      (mapcar (lambda (fact)
                (let ((available (kb-fact-slot fact :available 1)))
                  (cons (kb-fact-id fact) (%enabled-value available))))
              (kb-query kb "capability"))))

;;; ---------------------------------------------------------------------------
;;; Batch evaluation through LISA
;;; ---------------------------------------------------------------------------

(defun %assert-policies (policies)
  (dolist (policy policies)
    (let ((kind (kb-fact-slot policy :kind))
          (metric (kb-fact-slot policy :metric))
          (limit (kb-fact-slot policy :limit))
          (reason (kb-fact-slot policy :reason)))
      (lisa-user::mo-assert-policy metric (string-downcase kind) limit reason))))

(defun %assert-capabilities (capabilities)
  (dolist (entry capabilities)
    (lisa-user::mo-assert-capability (car entry) (cdr entry))))

(defun %assert-plan-batch (batch changed-files)
  (dolist (path changed-files)
    (lisa-user::mo-assert-changed-file path))
  (dolist (plan batch)
    (let* ((id (kb-fact-id plan))
           (slots (kb-fact-slots plan))
           (enabled (%enabled-value (kb-fact-slot plan :enabled 1)))
           (globs (kb-fact-slot plan :globs))
           (requires (kb-fact-slot plan :requires)))
      (lisa-user::mo-assert-plan id enabled)
      (when globs
        (unless (and (listp globs) (every #'stringp globs))
          (error "Invalid :globs for plan ~A" id))
        (dolist (glob globs)
          (lisa-user::mo-assert-plan-glob id glob)))
      (loop for (key value) on slots by #'cddr
            when (and (realp value) (not (eq key :enabled)))
              do (lisa-user::mo-assert-metric
                  id
                  (string-downcase (symbol-name key))
                  value))
      (when requires
        (unless (and (listp requires) (every #'stringp requires))
          (error "Invalid :requires for plan ~A" id))
        (dolist (capability requires)
          (lisa-user::mo-assert-requirement id capability))))))

(defun %group-vetoes (rows)
  (let ((table (make-hash-table :test #'equal)))
    (dolist (row rows)
      (destructuring-bind (id reason rule) row
        (push (make-veto-record id reason rule)
              (gethash id table))))
    table))

(defun %group-matches (rows)
  (let ((table (make-hash-table :test #'equal)))
    (dolist (row rows)
      (destructuring-bind (plan file) row
        (push file (gethash plan table))))
    (let ((result (make-hash-table :test #'equal)))
      (maphash (lambda (plan files)
                 (setf (gethash plan result)
                       (sort (remove-duplicates files :test #'string=) #'string<)))
               table)
      result)))

(defun %veto-< (left right)
  (let ((li (veto-record-id left))
        (ri (veto-record-id right)))
    (cond
      ((string< li ri) t)
      ((string< ri li) nil)
      ((string< (veto-record-rule left) (veto-record-rule right)) t)
      ((string< (veto-record-rule right) (veto-record-rule left)) nil)
      (t (string< (veto-record-reason left) (veto-record-reason right))))))

(defun %canonical-vetoes (records)
  (let ((seen (make-hash-table :test #'equal))
        (out nil))
    (dolist (record (sort (copy-list records) #'%veto-<))
      (let ((key (list (veto-record-id record)
                       (veto-record-reason record)
                       (veto-record-rule record))))
        (unless (gethash key seen)
          (setf (gethash key seen) t)
          (push record out))))
    (nreverse out)))

(defun %evaluate-batch (batch changed-files objectives policies capabilities)
  (lisa-user::mo-reset)
  (%assert-policies policies)
  (%assert-capabilities capabilities)
  (%assert-plan-batch batch changed-files)
  (lisa-user::mo-run)
  (let ((violations (%group-vetoes (lisa-user::mo-harvest-vetoes)))
        (matches (%group-matches (lisa-user::mo-harvest-matches)))
        (summaries nil)
        (vetoes nil)
        (evaluated 0)
        (all-matches nil))
    (dolist (plan batch)
      (incf evaluated)
      (let* ((id (kb-fact-id plan))
             (matched-files (gethash id matches))
             (hits (length matched-files))
             (plan-vetoes (copy-list (gethash id violations))))
        (when matched-files
          (push (cons id matched-files) all-matches))
        (when (zerop hits)
          (push (make-veto-record id "no-changed-file-match" "engine-match-filter")
                plan-vetoes))
        (when plan-vetoes
          (setf vetoes (nconc vetoes plan-vetoes)))
        (unless plan-vetoes
          (let ((metrics nil)
                (metric-vetoes nil))
            (loop for (key value) on (kb-fact-slots plan) by #'cddr
                  when (and (realp value) (not (eq key :enabled)))
                    do (push (cons (string-downcase (symbol-name key)) value)
                             metrics))
            (push (cons "hits" hits) metrics)
            (setf metrics (nreverse metrics))
            (dolist (objective objectives)
              (let* ((metric (objective-metric objective))
                     (value (cdr (assoc metric metrics :test #'string=))))
                (unless (realp value)
                  (push (make-veto-record
                         id
                         (format nil "missing-metric:~A" metric)
                         "engine-metric-validation")
                        metric-vetoes))))
            (if metric-vetoes
                (setf vetoes (nconc vetoes metric-vetoes))
                (push (make-option-summary id metrics) summaries))))))
    (values (nreverse summaries)
            vetoes
            evaluated
            (nreverse all-matches))))

;;; ---------------------------------------------------------------------------
;;; Multi-objective scoring and Pareto frontier
;;; ---------------------------------------------------------------------------

(defun %normalize-value (value minimum maximum direction)
  (let ((span (- maximum minimum)))
    (if (<= (abs span) 0)
        1d0
        (if (string= direction "maximize")
            (/ (float (- value minimum) 1d0) (float span 1d0))
            (/ (float (- maximum value) 1d0) (float span 1d0))))))

(defun %dominates-p (left right objectives &optional (epsilon 1d-9))
  (let ((strictly-better nil))
    (dolist (objective objectives)
      (let* ((metric (objective-metric objective))
             (left-u (candidate-score-utility-value left metric))
             (right-u (candidate-score-utility-value right metric)))
        (cond
          ((< left-u (- right-u epsilon)) (return-from %dominates-p nil))
          ((> left-u (+ right-u epsilon)) (setf strictly-better t)))))
    strictly-better))

(defun %rank-before-p (left right)
  (let ((left-score (candidate-score-weighted-score left))
        (right-score (candidate-score-weighted-score right)))
    (cond
      ((> left-score right-score) t)
      ((< left-score right-score) nil)
      (t (string< (candidate-score-id left) (candidate-score-id right))))))

(defun %compute-scores (summaries objectives)
  (let* ((bounds
           (mapcar
            (lambda (objective)
              (let* ((metric (objective-metric objective))
                     (values (mapcar
                              (lambda (summary)
                                (cdr (assoc metric
                                            (option-summary-metrics summary)
                                            :test #'string=)))
                              summaries)))
                (list objective (reduce #'min values) (reduce #'max values))))
            objectives))
         (total-weight (reduce #'+ objectives :key #'objective-weight))
         (candidates
           (mapcar
            (lambda (summary)
              (let ((utility nil)
                    (weighted 0d0))
                (dolist (bound bounds)
                  (destructuring-bind (objective minimum maximum) bound
                    (let* ((metric (objective-metric objective))
                           (value (cdr (assoc metric
                                              (option-summary-metrics summary)
                                              :test #'string=)))
                           (normalized (%normalize-value
                                        value minimum maximum
                                        (objective-direction objective))))
                      (push (cons metric normalized) utility)
                      (incf weighted (* (objective-weight objective) normalized)))))
                (%make-candidate-score
                 :id (option-summary-id summary)
                 :metrics (copy-list (option-summary-metrics summary))
                 :utility (nreverse utility)
                 :weighted-score (/ weighted (float total-weight 1d0))
                 :pareto-p nil)))
            summaries)))
    (dolist (candidate candidates)
      (setf (candidate-score-pareto-p candidate)
            (not (some (lambda (other)
                         (and (not (eq other candidate))
                              (%dominates-p other candidate objectives)))
                       candidates))))
    (let* ((ranked (sort (copy-list candidates) #'%rank-before-p))
           (frontier (sort (remove-if-not #'candidate-score-pareto-p ranked)
                           #'%rank-before-p)))
      (values ranked frontier))))

;;; ---------------------------------------------------------------------------
;;; Public selection entrypoint
;;; ---------------------------------------------------------------------------

(defun solve-kb (kb changed-files
                 &key goal objective-ids objectives (batch-size 500) capabilities)
  "Select ranked Pareto-optimal CI plans for CHANGED-FILES from KB.

KB plans are evaluated in bounded batches through LISA rules (glob matching,
capability checks, policy vetoes), then scored across KB objectives using the
derived `hits` metric (number of matched changed files) plus plan metrics.
Returns a SOLVE-RESULT with :matches mapping plan id -> matched files."
  (unless (and (listp changed-files) (every #'stringp changed-files))
    (error "changed-files must be a list of strings."))
  (unless (and (integerp batch-size) (plusp batch-size))
    (error "batch-size must be a positive integer."))
  (let* ((resolved-objectives (%resolve-objectives kb goal objective-ids objectives))
         (policies (%resolve-policies-with-default kb goal))
         (resolved-capabilities (%resolve-capabilities kb capabilities))
         (offset 0)
         (batches 0)
         (evaluated 0)
         (summaries nil)
         (all-vetoes nil)
         (all-matches nil))
    (tagbody
     next-batch
       (let ((batch (if goal
                        (kb-query kb "plan"
                                  :slot :goal :value goal
                                  :offset offset :limit batch-size)
                        (kb-query kb "plan"
                                  :offset offset :limit batch-size))))
         (when batch
           (multiple-value-bind (batch-summaries batch-vetoes batch-evaluated
                                 batch-matches)
               (%evaluate-batch batch changed-files resolved-objectives policies
                                resolved-capabilities)
             (incf batches)
             (incf evaluated batch-evaluated)
             (setf summaries (nconc summaries batch-summaries))
             (setf all-vetoes (nconc all-vetoes batch-vetoes))
             (setf all-matches (nconc all-matches batch-matches)))
           (when (= (length batch) batch-size)
             (incf offset batch-size)
             (go next-batch)))))
    (multiple-value-bind (ranked frontier)
        (if summaries
            (%compute-scores summaries resolved-objectives)
            (values nil nil))
      (let ((vetoes (%canonical-vetoes all-vetoes)))
        (%make-solve-result
         :objectives resolved-objectives
         :evaluated evaluated
         :eligible (length summaries)
         :vetoed (- evaluated (length summaries))
         :vetoes vetoes
         :ranked ranked
         :frontier frontier
         :batches batches
         :matches (sort (copy-list all-matches)
                        #'string<
                        :key #'car))))))

(defun select-ci-plans (kb changed-files &rest args)
  "Alias for SOLVE-KB in the CI-plan harness vocabulary."
  (apply #'solve-kb kb changed-files args))
