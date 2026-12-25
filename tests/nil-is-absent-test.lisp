(in-package #:schema-protocol/tests)

;;; schema-protocol#35 contract (team-solve): the (:nil-is-absent t) class
;;; option. NIL in an :optional slot counts as absent: DUMP omits it and
;;; VALIDATE / PARSE do not type-check it. The schemas are defined at run
;;; time with EVAL, so this file compiles before the option exists.

(defun %na-policy (schema)
  "SCHEMA-NIL-IS-ABSENT-P exported from SCHEMA-PROTOCOL applied to SCHEMA,
   or :MISSING while it is not exported."
  (multiple-value-bind (sym status)
      (find-symbol "SCHEMA-NIL-IS-ABSENT-P" '#:schema-protocol)
    (if (and sym (eq status :external) (fboundp sym))
        (funcall sym schema)
        :missing)))

(defun %define-na-schemas ()
  "Define the schemas of this file. True when DEFSCHEMA accepts them."
  (handler-case
      (progn
        (eval '(defschema %na-base ()
                (id string)
                (note string :optional t)
                (flag boolean :optional t)
                (tags (vector string) :optional t)
                (maybe (or :null string) :optional t)
                (:nil-is-absent t)))
        (eval '(defschema %na-child (%na-base)
                (extra-note string :optional t)))
        (eval '(defschema %na-off (%na-base)
                (other string :optional t)
                (:nil-is-absent nil)))
        (eval '(defschema %na-plain ()
                (id string)
                (note string :optional t)))
        t)
    (error () nil)))

(defun %has-key (table key)
  (nth-value 1 (gethash key table)))

(deftest nil-is-absent-option-is-accepted
  (ok (%define-na-schemas) "defschema takes (:nil-is-absent t) and (:nil-is-absent nil)"))

(deftest nil-is-absent-policy-is-inherited
  (%define-na-schemas)
  (ok (eq t (%na-policy '%na-base)) "set on the class")
  (ok (eq t (%na-policy '%na-child)) "a child without the option inherits it")
  (ok (null (%na-policy '%na-off)) "an explicit (:nil-is-absent nil) turns it off")
  (ok (null (%na-policy '%na-plain)) "default: off"))

(deftest nil-is-absent-dump-omits-nil-optional-slots
  (%define-na-schemas)
  (let ((d (dump (make-instance '%na-base :id "a" :note nil :flag nil :tags nil))))
    (ok (equal "a" (gethash "id" d)))
    (ok (not (%has-key d "note")) "NIL string slot omitted")
    (ok (not (%has-key d "flag")) "NIL boolean slot omitted")
    (ok (not (%has-key d "tags")) "NIL sequence slot omitted"))
  (let ((d (dump (make-instance '%na-base :id "a" :note "n" :flag t :maybe :null))))
    (ok (equal "n" (gethash "note" d)) "a non-NIL optional slot is written")
    (ok (eq t (gethash "flag" d)))
    (ok (eq :null (gethash "maybe" d)) ":null is a value, not absence"))
  (let ((d (dump (make-instance '%na-base :id nil))))
    (ok (%has-key d "id") "a required slot holding NIL is still written")
    (ok (null (gethash "id" d))))
  (let ((o (make-instance '%na-base :id "a" :note nil)))
    (ok (not (member :note (dump o :as :plist))) ":plist omits it too")
    (ok (not (assoc "note" (dump o :as :alist) :test #'equal)) ":alist omits it too")))

(deftest nil-is-absent-inherited-by-dump
  (%define-na-schemas)
  (let ((d (dump (make-instance '%na-child :id "a" :note nil :extra-note nil))))
    (ok (not (%has-key d "note")) "inherited slot")
    (ok (not (%has-key d "extra-note")) "the child's own slot"))
  (let ((d (dump (make-instance '%na-off :id "a" :other nil))))
    (ok (%has-key d "other") "turned off: NIL is written as false")))

(deftest nil-is-absent-validate-skips-nil-optional-slots
  (%define-na-schemas)
  (ok (validp '%na-base (make-instance '%na-base :id "a" :note nil :tags nil))
      "NIL in an optional string / vector slot is valid")
  (ok (not (validp '%na-base (make-instance '%na-base :id "a" :note 7)))
      "a wrong non-NIL value is still invalid")
  (ok (not (validp '%na-base (make-instance '%na-base :id nil)))
      "a required slot is still type-checked")
  (ok (not (validp '%na-plain (make-instance '%na-plain :id "a" :note nil)))
      "without the option NIL in a string slot stays invalid"))

(deftest nil-is-absent-parse-accepts-nil-optional-fields
  (%define-na-schemas)
  (let ((o (handler-case (parse '%na-base (%ht "id" "a" "note" nil "tags" nil))
             (schema-validation-error () :rejected))))
    (ok (typep o '%na-base) "false for an optional field parses")
    (when (typep o '%na-base)
      (ok (null (slot-value o 'note)) "the slot reads NIL")
      (ok (not (%has-key (dump o) "note")) "and dumps as absent")))
  (ok (eq :rejected (handler-case (parse '%na-base (%ht "id" "a" "note" 7))
                      (schema-validation-error () :rejected)))
      "a wrong non-NIL value is still rejected")
  (ok (eq :rejected (handler-case (parse '%na-plain (%ht "id" "a" "note" nil))
                      (schema-validation-error () :rejected)))
      "without the option false for a string field is rejected"))
