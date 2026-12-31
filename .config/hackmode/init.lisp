;;;; Hackmode user init — desktop StarIntel stack wiring.
;;;
;;; Drains the durable operation outbox to the local starintel-desktop
;;; star-server (http://127.0.0.1:5000). The outbox transport keeps
;;; credentials out of persisted records by taking a HEADERS-FUNCTION that is
;;; called immediately before each request; the key is therefore read at send
;;; time, never stored in the tek9 outbox database.
;;;
;;; Key resolution order:
;;;   1. HACKMODE_STARINTEL_API_KEY environment variable
;;;   2. starintel-desktop secrets file (this workstation's canonical copy)

(in-package :hackmode-user)

(defvar *starintel-secrets-path*
  (merge-pathnames "starintel/starintel-desktop/secrets/nsaspy_api_key"
                   (user-homedir-pathname))
  "Local desktop-stack API key file (0600, gitignored by the desktop stack).")

(defun starintel-api-key ()
  "Return the desktop-stack API key, or NIL when unavailable."
  (let ((key (or (uiop:getenv "HACKMODE_STARINTEL_API_KEY")
                 (ignore-errors
                  (uiop:read-file-string *starintel-secrets-path*)))))
    (when key
      (string-trim '(#\Space #\Newline #\Return #\Tab) key))))

(defun starintel-schema-legal-provenance! (json)
  "Rename projected provenance keys to the pinned v0.9.0 schema fields.

Hackmode stamps {operation, producer}; the desktop star-server schema pins
{operation_id, tool} with additionalProperties: false, so unmapped keys make
the server quarantine the document as undeclared_field. Applied before the
payload is persisted so outbox dedup sees the final bytes."
  (let ((prov (jsown:val-safe json "provenance")))
    (when prov
      (let ((op (jsown:val-safe prov "operation")))
        (when op
          (jsown:remkey prov "operation")
          (setf (jsown:val prov "operation_id") op)))
      (let ((producer (jsown:val-safe prov "producer")))
        (when producer
          (jsown:remkey prov "producer")
          (unless (jsown:val-safe prov "tool")
            (setf (jsown:val prov "tool") producer)))))
    json))

(defun starintel-headers ()
  "Authorization headers for the desktop star-server, resolved per request."
  (let ((key (starintel-api-key)))
    (when key
      (list (cons "Authorization" (format nil "Bearer ~a" key))))))

(defun ensure-starintel-outbox ()
  "Start the outbox actor against the desktop stack once an operation DB is open.

Safe to call repeatedly; only the first call with an open database starts the
actor. Returns the actor or NIL."
  (when (and *db* (tek9:db-is-open-p *db*) (null *outbox-actor*))
    (start-outbox-actor
     :transport (make-starintel-http-transport
                 :base-url *starintel-ingest-base-url*
                 :headers-function #'starintel-headers))))

(defun hm-drain-starintel (&key (limit 100))
  "Flush up to LIMIT queued documents to the desktop stack without blocking."
  (ensure-starintel-outbox)
  (drain-outbox-async :limit limit))

(defvar *starintel-outbox-wired* nil)

(unless *starintel-outbox-wired*
  (let ((original-use-operation (fdefinition 'use-operation)))
    (setf (fdefinition 'use-operation)
          (lambda (&rest args)
            (apply original-use-operation args)
            (ensure-starintel-outbox))))
  (let ((original-projection (fdefinition 'asset->starintel-json)))
    (setf (fdefinition 'asset->starintel-json)
          (lambda (asset &rest args)
            (let ((json (apply original-projection asset args)))
              (when json
                (starintel-schema-legal-provenance! json))
              json))))
  (setf *starintel-outbox-wired* t))
