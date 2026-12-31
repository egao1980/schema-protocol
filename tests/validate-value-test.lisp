(in-package #:schema-protocol/tests)

;;; #31: validate one value against a bare type, with slot options, and no
;;; schema class. Same checks, coercion and messages as a slot of that type.

(defun %vv-issues (type value &rest options)
  "Issues of (VALIDATE-VALUE TYPE VALUE . OPTIONS) as (path message value slot), or :NONE."
  (handler-case (progn (apply #'validate-value type value options) :none)
    (schema-validation-error (e)
      (mapcar (lambda (i)
                (list (schema-issue-path i) (schema-issue-message i)
                      (schema-issue-value i) (schema-issue-slot i)))
              (schema-validation-error-issues e)))))

(deftest validate-value-exported
  (ok (eq :external (nth-value 1 (find-symbol "VALIDATE-VALUE" :schema-protocol))))
  (ok (eq :external (nth-value 1 (find-symbol "VALUE-VALID-P" :schema-protocol)))))

(deftest validate-value-returns-the-value
  (ok (equal "x" (validate-value 'string "x")))
  (ok (eql 7 (validate-value '(integer 0 10) 7)))
  (ok (eq :a (validate-value '(member :a :b) :a)))
  (ok (equal '(1 2) (validate-value '(list integer) '(1 2)))))

(deftest validate-value-type-mismatch
  ;; One issue: no path, no slot, the slot message.
  (ok (equal '((nil "expected STRING" 1 nil)) (%vv-issues 'string 1)))
  (ok (equal '((nil "expected (INTEGER 0 10)" 11 nil)) (%vv-issues '(integer 0 10) 11)))
  (ok (signals (validate-value 'string 1) 'schema-validation-error)))

(deftest validate-value-coerce
  (ok (eql 7 (validate-value '(integer 0 10) "7" :coerce t)))
  (ok (equal '((nil "expected (INTEGER 0 10)" "7" nil))
             (%vv-issues '(integer 0 10) "7")))
  (ok (eq :a (validate-value '(member :a :b) "a" :coerce t)))
  (ok (eq :red (validate-value 'keyword "red" :coerce t))))

(deftest validate-value-constraints
  (ok (equal '((nil "string length must be >= 1" "" nil))
             (%vv-issues 'string "" :min-length 1)))
  (ok (equal "abc" (validate-value 'string "abc" :min-length 1 :max-length 3)))
  (ok (equal '((nil "failed pattern" "abc" nil))
             (%vv-issues 'string "abc" :pattern (lambda (s) (char= (char s 0) #\b)))))
  (ok (equal '((nil "failed format :EMAIL" "nope" nil))
             (%vv-issues 'string "nope" :format :email)))
  (ok (equal "ada@ex.com" (validate-value 'string "ada@ex.com" :format :email)))
  (ok (equal '((nil "number must be in [1, 3]" 5 nil))
             (%vv-issues 'integer 5 :minimum 1 :maximum 3)))
  ;; Every broken constraint is reported, in slot order.
  (ok (equal '((nil "string length must be >= 3" "ab" nil)
               (nil "failed pattern" "ab" nil))
             (%vv-issues 'string "ab" :min-length 3
                         :pattern (lambda (s) (declare (ignore s)) nil)))))

;; #56
(deftest validate-value-unknown-format
  (ok (equal "$ev" (validate-value 'string "$ev" :format :mx-event-id)))
  (ok (%vv-issues 'string 5 :format :mx-event-id)))

;; #65
(deftest-parametrize validate-value-literals
    ((type good bad)
     :rows '(((member "x" "y") ("x" :x) ("X" "z" nil))
             ((eql "x") ("x") ("X" :null))
             ((member :click) (:click "click" "CLICK") ("clic" nil))
             ((eql :click) (:click "Click") ("clic"))
             ((member nil) (nil) (t :null "nil" "NIL"))
             ((member "a" nil) ("a" nil) (t "nil"))
             ((eql nil) (nil) (t "nil"))
             ((member t) (t) (nil "t"))
             ((eql :null) (:null) ("null" nil))
             ((member :null) (:null) ("null"))
             ((member "null" "t" "nil") ("null" "t" "nil") (:null t nil))))
  (dolist (value good)
    (ok (value-valid-p type value) (format nil "~S accepts ~S" type value)))
  (dolist (value bad)
    (ok (not (value-valid-p type value)) (format nil "~S refuses ~S" type value))))

(deftest validate-value-sequences
  ;; Lengths apply to the container (#14); element issues carry the index.
  (ok (equal '((nil "sequence length must be >= 3" (1 2) nil))
             (%vv-issues '(list integer) '(1 2) :min-length 3)))
  (ok (equal '(((1) "expected INTEGER" "x" nil))
             (%vv-issues '(list integer) '(1 "x"))))
  (ok (equalp #("a" "") (validate-value '(vector string) #("a" "") :min-length 1))))

(deftest validate-value-nested-schema
  (defschema %pt-31 ()
    (x integer)
    (y integer))
  (let ((p (validate-value '%pt-31 (%ht "x" 1 "y" 2))))
    (ok (typep p '%pt-31))
    (ok (eql 1 (slot-value p 'x))))
  (ok (equal '((("x") "expected INTEGER" "a" x))
             (%vv-issues '%pt-31 (%ht "x" "a" "y" 2)))))

(deftest value-valid-p-answers
  (ok (eq t (value-valid-p 'string "x")))
  (ok (eq nil (value-valid-p 'string 1)))
  (ok (eq nil (value-valid-p '(integer 0 10) "7")))
  (ok (eq t (value-valid-p '(integer 0 10) "7" :coerce t)))
  (ok (eq nil (value-valid-p 'string "" :min-length 1))))

(deftest validate-value-unknown-type
  ;; A type that does not exist is a definition error, not a validation issue.
  (ok (signals (validate-value 'no-such-type-31 1) 'schema-error))
  (ok (eq :schema-error
          (handler-case (progn (validate-value 'no-such-type-31 1) :returned)
            (schema-validation-error () :validation-error)
            (schema-error () :schema-error))))
  (ok (signals (value-valid-p 'no-such-type-31 1) 'schema-error)))

(deftest validate-value-use-value-restart
  ;; USE-VALUE returns its value as is, not checked again.
  (ok (equal "fallback"
             (handler-bind ((schema-validation-error
                              (lambda (c)
                                (declare (ignore c))
                                (invoke-restart 'use-value "fallback"))))
               (validate-value 'integer "nope")))))

(deftest validate-value-inside-parse
  ;; Called from a validate-field method, it answers on its own and adds
  ;; nothing to the outer parse's issues.
  (defschema %wrap-31 ()
    (v t)
    (:validate-field v (value)
                     (if (value-valid-p 'integer value)
                         value
                         (schema-fail 'v "not an integer"))))
  (ok (eql 1 (slot-value (parse '%wrap-31 (%ht "v" 1)) 'v)))
  (ok (equal '("not an integer")
             (mapcar #'schema-issue-message
                     (%issues (lambda () (parse '%wrap-31 (%ht "v" "a"))))))))

(deftest validate-value-registers-no-schema
  (let ((before (length (list-schemas))))
    (validate-value 'string "x" :min-length 1)
    (value-valid-p '(integer 0 10) 11)
    (ok (= before (length (list-schemas))))))
