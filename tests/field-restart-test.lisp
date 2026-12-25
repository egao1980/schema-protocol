(in-package #:schema-protocol/tests)

;;; #43: PARSE signals SCHEMA-FIELD-INVALID for each field issue inside the
;;; field's restarts (USE-VALUE, SKIP-FIELD, USE-DEFAULT). No restart taken:
;;; issues are collected and SCHEMA-VALIDATION-ERROR comes after the loop.

(defschema fr-address ()
  (city string))

(defschema fr-person ()
  (name string)
  (age integer :optional t)
  (role string :default "user")
  (id (or integer string) :optional t)
  (address fr-address :optional t))

(defun %fr-parse (source restart &rest args)
  "PARSE 'FR-PERSON SOURCE, invoking RESTART with ARGS for each field issue.
   Returns the instance and the issues the handler saw."
  (let ((seen '()))
    (handler-bind ((schema-field-invalid
                     (lambda (c)
                       (push (schema-field-invalid-issue c) seen)
                       (apply #'invoke-restart restart args))))
      (values (parse 'fr-person source) (reverse seen)))))

(deftest field-restart-use-value-on-type-mismatch
  (multiple-value-bind (p seen) (%fr-parse '(:name nil) 'use-value "x")
    (ok (equal "x" (slot-value p 'name)))
    (ok (= 1 (length seen)))
    (ok (equal '("name") (schema-issue-path (first seen))))
    (ok (eq 'name (schema-issue-slot (first seen))))
    (ok (equal "expected STRING" (schema-issue-message (first seen))))))

(deftest field-restart-skip-field-on-type-mismatch
  (let ((p (%fr-parse '(:name "Ada" :age "old") 'skip-field)))
    (ok (equal "Ada" (slot-value p 'name)))
    (ok (not (slot-boundp p 'age)))))

(deftest field-restart-use-default-on-type-mismatch
  (let ((p (%fr-parse '(:name "Ada" :role 7) 'use-default)))
    (ok (equal "user" (slot-value p 'role)))))

(deftest field-restart-use-value-on-missing-required
  (multiple-value-bind (p seen) (%fr-parse '(:age 3) 'use-value "anon")
    (ok (equal "anon" (slot-value p 'name)))
    (ok (equal "required" (schema-issue-message (first seen))))))

(deftest field-restart-nested-field-is-innermost
  (multiple-value-bind (p seen)
      (%fr-parse '(:name "Ada" :address (:city 5)) 'use-value "Paris")
    (ok (equal '("address" "city") (schema-issue-path (first seen))))
    (ok (equal "Paris" (slot-value (slot-value p 'address) 'city)))))

(deftest field-restart-or-alternatives-do-not-signal
  (multiple-value-bind (p seen) (%fr-parse '(:name "Ada" :id "a7") 'use-value 0)
    (ok (equal "a7" (slot-value p 'id)))
    (ok (null seen))))

(deftest field-restart-declined-collects-all-issues
  (let ((signals 0))
    (let ((err (handler-case
                   (handler-bind ((schema-field-invalid
                                    (lambda (c) (declare (ignore c)) (incf signals))))
                     (parse 'fr-person '(:name nil :age "old")))
                 (schema-validation-error (e) e))))
      (ok (= 2 signals))
      (ok (typep err 'schema-validation-error))
      (ok (equal '(("name") ("age"))
                 (mapcar #'schema-issue-path (schema-validation-error-issues err)))))))

(deftest field-restart-is-not-a-validation-error
  ;; HANDLER-CASE on SCHEMA-VALIDATION-ERROR still sees every issue at once.
  (ok (not (subtypep 'schema-field-invalid 'error)))
  (let ((err (handler-case (parse 'fr-person '(:name nil :age "old"))
               (schema-validation-error (e) e))))
    (ok (= 2 (length (schema-validation-error-issues err))))))
