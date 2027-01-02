;;; kb.lisp — Tek9 (LMDB) knowledge base with durable indexes and paged reads.

(in-package #:symbolic-ai-multi-objective)

(defparameter *kb-map-size* (* 1024 1024 1024)
  "1 GiB virtual map size; supports the 100k-fact large-KB gate with headroom.")

(defstruct (kb (:constructor %make-kb) (:copier nil))
  (path nil :type (or null pathname))
  (db nil))

(defstruct (kb-fact (:constructor make-kb-fact (template id slots)) (:copier nil))
  (template "" :type string)
  (id "" :type string)
  (slots nil :type list))

(defun kb-fact-slot (fact key &optional default)
  "Return FACT's slot named KEY, or DEFAULT when absent."
  (getf (kb-fact-slots fact) key default))

;;; ---------------------------------------------------------------------------
;;; Canonical key/value encoding
;;; ---------------------------------------------------------------------------

(defun %escape-component (string)
  (check-type string string)
  (with-output-to-string (out)
    (loop for ch across string
          do (case ch
               (#\% (write-string "%25" out))
               (#\| (write-string "%7C" out))
               (#\/ (write-string "%2F" out))
               (otherwise (write-char ch out))))))

(defun %fact-key (template id)
  (format nil "~A/~A" (%escape-component template) (%escape-component id)))

(defun %prefix-length (template)
  (1+ (length (%escape-component template))))

(defun %count-key (template)
  (format nil "meta/count/template/~A" template))

(defun %total-count-key () "meta/count/total")

(defun %index-value-string (value)
  (etypecase value
    (string value)
    (integer (princ-to-string value))
    (real (let ((*print-readably* nil))
            (prin1-to-string value)))))

(defun %index-key (template slot-name value)
  (format nil "~A|~A|~A"
          (%escape-component template)
          (%escape-component (string-downcase slot-name))
          (%escape-component (%index-value-string value))))

(defun %scalar-slot-p (value)
  (or (stringp value) (realp value)))

(defun %normalize-slot-key (key)
  (let ((name (etypecase key
                (symbol (symbol-name key))
                (string key))))
    (when (zerop (length name))
      (error "Slot name must not be empty."))
    (intern (string-upcase name) :keyword)))

(defun %validate-slot-value (value)
  (cond
    ((stringp value) value)
    ((realp value) value)
    ((and (listp value)
          (every (lambda (item) (or (stringp item) (realp item))) value))
     (copy-list value))
    (t (error "Unsupported KB slot value ~S; expected string, number, or list of strings/numbers."
              value))))

(defun %normalize-slots (slots)
  (unless (listp slots)
    (error "KB slots must be a plist, got ~S." slots))
  (unless (evenp (length slots))
    (error "KB slots plist has odd length: ~S." slots))
  (loop for (key value) on slots by #'cddr
        for normalized-key = (%normalize-slot-key key)
        do (when (eq normalized-key :id)
             (error "Slot :id is reserved for the fact id; pass id separately."))
        append (list normalized-key (%validate-slot-value value))))

(defun %normalize-fact (template id slots)
  (unless (and (stringp template) (plusp (length template)))
    (error "KB template must be a non-empty string, got ~S." template))
  (unless (and (stringp id) (plusp (length id)))
    (error "KB fact id must be a non-empty string, got ~S." id))
  (make-kb-fact template id (%normalize-slots slots)))

(defun %fact->document-value (fact)
  (list :template (kb-fact-template fact)
        :id (kb-fact-id fact)
        :slots (kb-fact-slots fact)))

(defun %document-value->fact (value)
  (unless (and (listp value)
               (stringp (getf value :template))
               (stringp (getf value :id))
               (listp (getf value :slots)))
    (error "Corrupt KB document value: ~S" value))
  (make-kb-fact (getf value :template)
                (getf value :id)
                (%normalize-slots (getf value :slots))))

;;; ---------------------------------------------------------------------------
;;; Tek9 secondary indexes
;;; ---------------------------------------------------------------------------

(defun %document-template (document)
  (getf (tek9:doc-value document) :template))

(defun %document-slot-keys (document)
  (let* ((value (tek9:doc-value document))
         (template (getf value :template))
         (id (getf value :id))
         (slots (getf value :slots)))
    (when (and (stringp template) (stringp id) (listp slots))
      (loop for (key slot-value) on slots by #'cddr
            when (%scalar-slot-p slot-value)
              collect (%index-key template (symbol-name key) slot-value)))))

(defun %register-kb-indexes (db)
  (unless (tek9:secondary-index-by-name db "template")
    (tek9:register-index db "template" #'%document-template))
  (unless (tek9:secondary-index-by-name db "slot")
    (tek9:register-index db "slot" #'%document-slot-keys :multi-valued t)))

;;; ---------------------------------------------------------------------------
;;; Counts stored as meta documents (excluded from template/slot indexes)
;;; ---------------------------------------------------------------------------

(defun %meta-count (db key)
  (let ((value (tek9:fetch* db key)))
    (if (and (listp value) (integerp (getf value :count)))
        (getf value :count)
        0)))

(defun %set-meta-count (db key count)
  (tek9:put db (tek9:new-document :id key :value (list :count count))))

;;; ---------------------------------------------------------------------------
;;; Public KB API
;;; ---------------------------------------------------------------------------

(defun open-kb (path &key (max-size *kb-map-size*) (max-dbs 64))
  "Open or create a Tek9 (LMDB) KB at PATH and bind its durable indexes."
  (let* ((directory (uiop:ensure-directory-pathname path))
         (database (tek9:new-database "ci-plan-harness"
                                      :path directory
                                      :max-size max-size
                                      :max-dbs max-dbs
                                      :durability :full)))
    (tek9:open-database database)
    (%register-kb-indexes database)
    (%make-kb :path directory :db database)))

(defun close-kb (kb)
  "Close KB's Tek9/LMDB environment.  Idempotent."
  (let ((db (kb-db kb)))
    (when db
      (tek9:close-database db))
    (setf (kb-db kb) nil)
    t))

(defmacro with-kb ((var path &rest options) &body body)
  `(let ((,var (open-kb ,path ,@options)))
     (unwind-protect
          (progn ,@body)
       (close-kb ,var))))

(defun kb-put-fact (kb template id slots)
  "Insert or replace one fact and its durable Tek9 indexes atomically."
  (let* ((fact (%normalize-fact template id slots))
         (doc-id (%fact-key template id))
         (db (kb-db kb)))
    (tek9:with-database (db :write t)
      (let ((existing (tek9:fetch* db doc-id)))
        (unless existing
          (%set-meta-count db (%total-count-key)
                           (1+ (%meta-count db (%total-count-key))))
          (%set-meta-count db (%count-key template)
                           (1+ (%meta-count db (%count-key template)))))
        (tek9:put db (tek9:new-document
                      :id doc-id
                      :value (%fact->document-value fact)))))
    fact))

(defun kb-put-facts (kb specs)
  "Bulk insert/replace facts in one Tek9 write transaction.

Each spec is (template id slots).  Returns the number of specs processed."
  (unless (listp specs)
    (error "kb-put-facts expects a list of (template id slots) specs."))
  (let ((db (kb-db kb))
        (total-delta 0)
        (template-deltas (make-hash-table :test #'equal)))
    (tek9:with-database (db :write t)
      (dolist (spec specs)
        (destructuring-bind (template id slots) spec
          (let* ((fact (%normalize-fact template id slots))
                 (doc-id (%fact-key template id))
                 (existing (tek9:fetch* db doc-id)))
            (unless existing
              (incf total-delta)
              (incf (gethash template template-deltas 0)))
            (tek9:put db (tek9:new-document
                          :id doc-id
                          :value (%fact->document-value fact))))))
      (when (plusp total-delta)
        (%set-meta-count db (%total-count-key)
                         (+ (%meta-count db (%total-count-key)) total-delta))
        (maphash (lambda (template delta)
                   (when (plusp delta)
                     (%set-meta-count db (%count-key template)
                                      (+ (%meta-count db (%count-key template))
                                         delta))))
                 template-deltas)))
    (length specs)))

(defun kb-get-fact (kb template id)
  "Return the kb-fact for (TEMPLATE, ID), or NIL."
  (let ((value (tek9:fetch* (kb-db kb) (%fact-key template id))))
    (and value (%document-value->fact value))))

(defun kb-fact-exists-p (kb template id)
  (not (null (tek9:fetch (kb-db kb) (%fact-key template id)))))

(defun kb-delete-fact (kb template id)
  "Delete one fact and its durable indexes.  Returns T if it existed."
  (let* ((db (kb-db kb))
         (doc-id (%fact-key template id)))
    (tek9:with-database (db :write t)
      (let ((existing (tek9:fetch* db doc-id)))
        (when existing
          (tek9:delete-document db doc-id)
          (%set-meta-count db (%total-count-key)
                           (1- (%meta-count db (%total-count-key))))
          (%set-meta-count db (%count-key template)
                           (1- (%meta-count db (%count-key template))))
          t)))))

(defun kb-count (kb &optional template)
  "Return total fact count, or the count for one TEMPLATE."
  (let ((db (kb-db kb)))
    (%meta-count db (if template (%count-key template) (%total-count-key)))))

(defun %strip-template-prefix (template doc-ids)
  (let ((prefix-length (%prefix-length template)))
    (mapcar (lambda (doc-id)
              (subseq doc-id prefix-length))
            doc-ids)))

(defun %slice (list offset limit)
  (let* ((tail (nthcdr offset list))
         (sliced (if limit (subseq tail 0 (min limit (length tail))) tail)))
    sliced))

(defun %ids-raw (kb template &key slot value (offset 0) limit)
  (when (minusp offset)
    (error "Offset must be non-negative, got ~S." offset))
  (when (and limit (minusp limit))
    (error "Limit must be non-negative, got ~S." limit))
  (let* ((db (kb-db kb))
         (doc-ids
           (cond
             ((and slot value)
              (tek9:index-document-ids
               db "slot"
               (%index-key template
                           (if (symbolp slot) (symbol-name slot) slot)
                           value)))
             ((or slot value)
              (error "kb-ids requires both :slot and :value when filtering by a slot."))
             (t
              (tek9:index-document-ids db "template" template)))))
    (%slice (%strip-template-prefix template doc-ids) offset limit)))

(defun kb-ids (kb template &key slot value (offset 0) limit)
  "Return fact ids for TEMPLATE, optionally filtered by SLOT/VALUE through
the durable Tek9 secondary index, with offset/limit paging."
  (%ids-raw kb template :slot slot :value value :offset offset :limit limit))

(defun kb-query (kb template &key slot value (offset 0) limit)
  "Return facts for TEMPLATE in deterministic id order.  SLOT/VALUE uses the
Tek9 secondary index; offset/limit bounds large-KB reads."
  (let* ((db (kb-db kb))
         (ids (%ids-raw kb template :slot slot :value value
                        :offset offset :limit limit))
         (doc-ids (mapcar (lambda (id) (%fact-key template id)) ids))
         (rows (tek9:fetch-bulk* db doc-ids)))
    (loop for (_doc-id . value) in rows
          when value collect (%document-value->fact value))))
