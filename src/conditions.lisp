(in-package #:schema-protocol)

(define-condition schema-error (error)
  ((message :initarg :message :reader schema-error-message :initform nil))
  (:report (lambda (c s)
             (format s "Schema error~@[: ~A~]" (schema-error-message c)))))

(defstruct (schema-issue (:constructor make-schema-issue)
                         (:conc-name schema-issue-))
  (path nil)
  (message nil)
  (value nil)
  (slot nil))

(defun %format-path (path)
  (if path
      (format nil "~{~A~^.~}" path)
      "$"))

(define-condition schema-validation-error (schema-error)
  ((issues :initarg :issues :reader schema-validation-error-issues :initform nil))
  (:report (lambda (c s)
             (let ((issues (schema-validation-error-issues c)))
               (format s "Schema validation failed~@[: ~A~]~%~{~A~%~}"
                       (schema-error-message c)
                       (mapcar (lambda (i)
                                 (format nil "  ~A: ~A"
                                         (%format-path (schema-issue-path i))
                                         (schema-issue-message i)))
                               issues))))))

(define-condition schema-field-invalid (condition)
  ((issue :initarg :issue :reader schema-field-invalid-issue))
  (:documentation "Signalled (SIGNAL, not ERROR) by PARSE for each field issue, inside the
   field's USE-VALUE, SKIP-FIELD and USE-DEFAULT restarts. Declined: the issue is
   collected into the SCHEMA-VALIDATION-ERROR raised after all fields.")
  (:report (lambda (c s)
             (let ((i (schema-field-invalid-issue c)))
               (format s "Invalid field ~A: ~A"
                       (%format-path (schema-issue-path i))
                       (schema-issue-message i))))))

(define-condition schema-unknown (schema-error)
  ((name :initarg :name :reader schema-unknown-name))
  (:report (lambda (c s)
             (format s "Unknown schema ~S~@[: ~A~]"
                     (schema-unknown-name c)
                     (schema-error-message c)))))

(define-condition schema-unknown-format (schema-error)
  ((format :initarg :format :reader schema-unknown-format-format))
  (:report (lambda (c s)
             (format s "Unknown schema format ~S~@[: ~A~]"
                     (schema-unknown-format-format c)
                     (schema-error-message c)))))

(define-condition schema-unknown-type (schema-error)
  ((spec :initarg :spec :reader schema-unknown-type-spec))
  (:report (lambda (c s)
             (format s "Unknown type ~S~@[: ~A~]"
                     (schema-unknown-type-spec c)
                     (schema-error-message c)))))

(define-condition schema-type-warning (style-warning)
  ((schema :initarg :schema :initform nil :reader schema-type-warning-schema)
   (slot :initarg :slot :reader schema-type-warning-slot)
   (type :initarg :type :reader schema-type-warning-type))
  (:documentation "A schema slot's type names a type not known when the class is defined.
SCHEMA is the class name (NIL for an anonymous class), SLOT the slot name,
TYPE the slot's whole type spec as written. A style warning: forward
references stay legal. A handler keeps the definition with MUFFLE-WARNING;
a non-local exit abandons it part-way.")
  (:report (lambda (c s)
             (format s "Schema ~S: slot ~S has a type not known yet: ~S"
                     (schema-type-warning-schema c)
                     (schema-type-warning-slot c)
                     (schema-type-warning-type c)))))

