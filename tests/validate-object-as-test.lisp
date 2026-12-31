(in-package #:schema-protocol/tests)

;;; #58: VALIDATE-OBJECT-AS gets the class the caller named, also when a tagged
;;; union gives an instance of a variant.

(defvar *named-calls* nil "(hook named-class object-class) of each call, last first.")

(defschema %pet-58 ()
  (kind keyword)
  (age integer :optional t)
  (:tag kind))

(defschema %cat-58 (%pet-58)
  (kind (eql :cat) :default :cat))

(defschema %dog-58 (%pet-58)
  (kind (eql :dog) :default :dog))

(defschema %home-58 ()
  (pet %pet-58 :optional t)
  (cat %cat-58 :optional t)
  (pets (vector %pet-58) :optional t)
  (maybe (or :null %pet-58) :optional t))

(defschema %plain-58 ()
  (n integer))

(defun %note-58 (hook named object)
  (push (list hook (class-name named) (type-of object)) *named-calls*))

(defmethod validate-object :after ((object %pet-58))
  (%note-58 :object (class-of object) object))

(defmethod validate-object-as :after ((schema schema-class) (object %pet-58))
  (%note-58 :as schema object))

(defmethod validate-object-as :after ((schema schema-class) (object %home-58))
  (%note-58 :as schema object))

;; a check that belongs to the union only
(defmethod validate-object-as ((schema (eql (find-class '%pet-58))) object)
  (when (and (slot-boundp object 'age) (eql 99 (slot-value object 'age)))
    (schema-issue 'age "too old for a pet")))

(defun %calls-58 (function)
  "The hook calls FUNCTION makes, first one first."
  (let ((*named-calls* nil))
    (funcall function)
    (reverse *named-calls*)))

(deftest validate-object-as-parse
  (testing "a union: the union, once, after VALIDATE-OBJECT"
    (ok (equal '((:object %cat-58 %cat-58) (:as %pet-58 %cat-58))
               (%calls-58 (lambda () (parse '%pet-58 '(:kind :cat)))))))
  (testing "the variant on its own: the variant"
    (ok (equal '((:object %cat-58 %cat-58) (:as %cat-58 %cat-58))
               (%calls-58 (lambda () (parse '%cat-58 '(:kind :cat)))))))
  (testing "a class object as the schema"
    (ok (equal '((:object %dog-58 %dog-58) (:as %pet-58 %dog-58))
               (%calls-58 (lambda () (parse (find-class '%pet-58) '(:kind :dog)))))))
  (testing "a plain class"
    (ok (equal '((:as %home-58 %home-58))
               (%calls-58 (lambda () (parse '%home-58 '())))))))

(deftest validate-object-as-slots
  (testing "the slot's type, for nested values, elements and alternatives"
    (ok (equal '((:object %cat-58 %cat-58) (:as %pet-58 %cat-58)
                 (:object %cat-58 %cat-58) (:as %cat-58 %cat-58)
                 (:object %dog-58 %dog-58) (:as %pet-58 %dog-58)
                 (:object %dog-58 %dog-58) (:as %pet-58 %dog-58)
                 (:as %home-58 %home-58))
               (%calls-58 (lambda ()
                            (parse '%home-58
                                   '(:pet (:kind :cat) :cat (:kind :cat)
                                     :pets #((:kind :dog)) :maybe (:kind :dog)))))))))

(deftest validate-object-as-instances
  (let ((cat (make-instance '%cat-58)))
    (testing "VALIDATE and PARSE of an instance"
      (dolist (function '(validate parse))
        (ok (equal '((:object %cat-58 %cat-58) (:as %pet-58 %cat-58))
                   (%calls-58 (lambda () (funcall function '%pet-58 cat)))))
        (ok (equal '((:object %cat-58 %cat-58) (:as %cat-58 %cat-58))
                   (%calls-58 (lambda () (funcall function '%cat-58 cat)))))))
    (testing "the slots of an instance"
      (ok (equal '((:object %cat-58 %cat-58) (:as %pet-58 %cat-58)
                   (:object %cat-58 %cat-58) (:as %cat-58 %cat-58)
                   (:object %cat-58 %cat-58) (:as %pet-58 %cat-58)
                   (:as %home-58 %home-58))
                 (%calls-58 (lambda ()
                              (validate '%home-58
                                        (make-instance '%home-58 :pet cat :cat cat
                                                                 :pets (vector cat))))))))
    (testing "VALIDATE-VALUE"
      (ok (equal '((:object %dog-58 %dog-58) (:as %pet-58 %dog-58))
                 (%calls-58 (lambda () (validate-value '%pet-58 '(:kind :dog)))))))))

(deftest validate-object-as-check
  (testing "an issue of the union's check rejects a value parsed as the union only"
    (let ((old '(:kind :cat :age 99)))
      (ok (signals (parse '%pet-58 old) 'schema-validation-error))
      (ok (typep (parse '%cat-58 old) '%cat-58))
      (ok (not (validp '%pet-58 (parse '%cat-58 old))))
      (ok (validp '%cat-58 (parse '%cat-58 old)))))
  (testing "the issue has the path of the value"
    (ok (equalp '("pets" 1 "age")
                (mapcar (lambda (step) (if (integerp step) step (string step)))
                        (schema-issue-path
                         (first (%issues (lambda ()
                                           (parse '%home-58
                                                  '(:pets #((:kind :cat)
                                                            (:kind :dog :age 99)))))))))))))

(deftest validate-object-as-default
  (testing "no method: nothing happens"
    (let ((plain (parse '%plain-58 '(:n 1))))
      (ok (typep plain '%plain-58))
      (ok (null (validate-object-as (find-class '%plain-58) plain))))))
