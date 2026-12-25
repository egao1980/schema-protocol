(in-package #:schema-protocol/tests)

;;; #32: defschema without accessors, a functional constructor, removal, and a
;;; type check at definition. New syntax goes through EVAL so that this file
;;; compiles before the feature exists and each test fails on its own.

(defun %type-warnings (thunk)
  "Call THUNK, muffling SCHEMA-TYPE-WARNINGs; their (slot type) pairs in order."
  (let ((seen '()))
    (handler-bind ((schema-type-warning
                     (lambda (w)
                       (push (list (schema-type-warning-slot w)
                                   (schema-type-warning-type w))
                             seen)
                       (muffle-warning w))))
      (funcall thunk))
    (nreverse seen)))

(deftest make-schema-exports
  (dolist (name '("MAKE-SCHEMA" "REMOVE-SCHEMA" "SCHEMA-TYPE-WARNING"
                  "SCHEMA-TYPE-WARNING-SCHEMA" "SCHEMA-TYPE-WARNING-SLOT"
                  "SCHEMA-TYPE-WARNING-TYPE"))
    (ok (eq :external (nth-value 1 (find-symbol name :schema-protocol))) name))
  (ok (subtypep 'schema-type-warning 'style-warning)))

;;; 1. Accessors

(deftest defschema-accessors-off
  ;; A slot named CL:COUNT needs no accessor, so no package lock is hit.
  (eval '(defschema %acc-32a ()
          (count integer)
          (label-32a string)
          (:accessors nil)))
  (ng (fboundp 'label-32a))
  (ng (fboundp '(setf label-32a)))
  (let ((o (parse '%acc-32a (%ht "count" 2 "label-32a" "x"))))
    (ok (eql 2 (slot-value o 'count)))
    (ok (equal "x" (gethash "label-32a" (dump o))))))

(deftest defschema-slot-accessor-nil
  (eval '(defschema %acc-32b ()
          (count integer :accessor nil)
          (label-32b string)))
  (ok (fboundp 'label-32b))
  (ok (eql 4 (slot-value (parse '%acc-32b (%ht "count" 4 "label-32b" "y")) 'count))))

(deftest defschema-accessors-off-keeps-named-accessor
  ;; (:accessors nil) drops the default accessors; an explicit name still counts.
  (eval '(defschema %acc-32c ()
          (label-32c string :accessor get-label-32c)
          (other-32c string)
          (:accessors nil)))
  (ok (fboundp 'get-label-32c))
  (ng (fboundp 'other-32c))
  (ok (equal "z" (funcall 'get-label-32c
                          (parse '%acc-32c (%ht "label-32c" "z" "other-32c" "w"))))))

;;; 2. make-schema

(deftest make-schema-named
  (let ((class (make-schema '%ms-32 '((count integer :minimum 0)
                                      (label-32m string :optional t :min-length 1)))))
    (ok (typep class 'schema-class))
    (ok (eq class (find-schema '%ms-32)))
    (ok (eq class (find-class '%ms-32)))
    (ok (member '%ms-32 (list-schemas)))
    ;; make-schema defines no functions
    (ng (fboundp 'label-32m))
    (let ((o (parse '%ms-32 (%ht "count" 3 "label-32m" "a"))))
      (ok (eql 3 (slot-value o 'count)))
      (ok (equal "a" (gethash "label-32m" (dump o)))))
    ;; slot options are honoured
    (ok (signals (parse '%ms-32 (%ht "count" -1)) 'schema-validation-error))
    (ok (signals (parse '%ms-32 (%ht "count" 1 "label-32m" "")) 'schema-validation-error))
    (ok (signals (parse '%ms-32 (%ht "label-32m" "a")) 'schema-validation-error))))

(deftest make-schema-anonymous
  (let* ((before (length (list-schemas)))
         (class (make-schema nil '((v string)))))
    (ok (typep class 'schema-class))
    (ok (null (class-name class)))
    (ok (= before (length (list-schemas))))
    (let ((o (parse class (%ht "v" "hi"))))
      (ok (typep o class))
      (ok (equal "hi" (gethash "v" (dump o)))))
    (ok (signals (parse class (%ht "v" 1)) 'schema-validation-error))))

(deftest make-schema-options-and-superclasses
  (make-schema '%ms-base-32 '((base-id integer)))
  (let ((class (make-schema '%ms-child-32 '((first-name string))
                            :superclasses '(%ms-base-32)
                            :key-style :camel
                            :extra :allow
                            :documentation "A child.")))
    (ok (subtypep class (find-class '%ms-base-32)))
    (ok (equal "A child." (documentation class t)))
    (let* ((o (parse class (%ht "baseId" 1 "firstName" "Ada" "more" 2)))
           (out (dump o)))
      (ok (eql 1 (slot-value o 'base-id)))
      (ok (equal "Ada" (gethash "firstName" out)))
      (ok (eql 2 (gethash "more" out))))))

(deftest make-schema-nil-is-absent
  ;; #48: the :nil-is-absent keyword, named and anonymous.
  (dolist (name '(%ms-nia-48 nil))
    (let* ((class (make-schema name '((id integer) (note string :optional t))
                               :nil-is-absent t))
           (o (parse class '(:id 1 :note nil))))
      (ok (schema-nil-is-absent-p class))
      (ok (null (slot-value o 'note)))
      (ok (not (nth-value 1 (gethash "note" (dump o)))))
      (ok (validp class o))))
  (ok (not (schema-nil-is-absent-p (make-schema nil '((id integer)))))))

(deftest make-schema-redefines
  (make-schema '%ms-redef-32 '((a integer)))
  (make-schema '%ms-redef-32 '((b string)))
  (let ((o (parse '%ms-redef-32 (%ht "b" "x"))))
    (ok (equal "x" (slot-value o 'b))))
  (ok (signals (parse '%ms-redef-32 (%ht "a" 1)) 'schema-validation-error)))

(deftest make-schema-rejects-bad-slots
  (ok (signals (make-schema '%ms-bad-32 '((v integer :accessor get-v-32))) 'schema-error))
  (ok (signals (make-schema '%ms-bad-32 '((v integer :required t :optional t))) 'schema-error))
  (ok (signals (make-schema '%ms-bad-32 '(("v" integer))) 'schema-error))
  (ng (fboundp 'get-v-32)))

;;; 3. remove-schema

(deftest remove-schema-forgets-the-name
  (eval '(defschema %rm-32 () (v integer)))
  (let ((old (parse '%rm-32 (%ht "v" 1))))
    (ok (eq t (remove-schema '%rm-32)))
    (ok (null (find-schema '%rm-32 nil)))
    (ok (null (find-class '%rm-32 nil)))
    (ng (member '%rm-32 (list-schemas)))
    (ok (signals (parse '%rm-32 (%ht "v" 1)) 'schema-unknown))
    ;; instances made before keep working
    (ok (eql 1 (gethash "v" (dump old)))))
  (ok (eq nil (remove-schema '%rm-32))))

(deftest remove-schema-leaves-other-classes
  (ok (eq nil (remove-schema 'hash-table)))
  (ok (find-class 'hash-table nil))
  (ok (eq nil (remove-schema '%never-defined-32))))

(deftest remove-schema-made-by-make-schema
  (let ((before (length (list-schemas))))
    (make-schema '%rm-ms-32 '((v integer)))
    (ok (= (1+ before) (length (list-schemas))))
    (ok (eq t (remove-schema '%rm-ms-32)))
    (ok (= before (length (list-schemas))))))

(deftest remove-schema-refuses-schema-object
  ;; #47: the root mixin stays; later DEFSCHEMA still works.
  (ok (signals (remove-schema 'schema-object) 'schema-error))
  (ok (eq (find-class 'schema-object) (find-class 'schema-object nil)))
  (ok (find-schema 'schema-object nil))
  (ok (typep (make-schema 'ms-after-47 '((x integer))) 'schema-class)))

;;; 4. Type check at definition

(deftest unknown-slot-type-warns-at-definition
  (ok (equal '((v no-such-type-32a))
             (%type-warnings (lambda () (eval '(defschema %ty-32a () (v no-such-type-32a)))))))
  ;; the class is still defined (the type may be defined later)
  (ok (find-schema '%ty-32a nil))
  (ok (equal '((v (list no-such-type-32b)))
             (%type-warnings (lambda () (make-schema '%ty-32b '((v (list no-such-type-32b))))))))
  (ok (equal '((w (or :null no-such-type-32c)))
             (%type-warnings (lambda () (make-schema '%ty-32c '((w (or :null no-such-type-32c)))))))))

(deftest unknown-slot-type-warning-names-the-schema
  (let ((w (handler-case (progn (make-schema '%ty-32d '((v no-such-type-32d))) nil)
             (schema-type-warning (c) c))))
    (ok (typep w 'schema-type-warning))
    (ok (eq '%ty-32d (schema-type-warning-schema w)))
    (ok (eq 'v (schema-type-warning-slot w)))
    (ok (eq 'no-such-type-32d (schema-type-warning-type w)))))

(deftest known-slot-types-do-not-warn
  (eval '(defenum %color-32 (:red 1) (:blue 2)))
  (eval '(defschema %leaf-32 () (n integer)))
  (ok (null (%type-warnings
             (lambda ()
               (eval '(defschema %known-32 ()
                       (a integer)
                       (b (integer 0 10))
                       (c (list string))
                       (d (vector %leaf-32))
                       (e (or :null string) :optional t)
                       (f (member :x :y))
                       (g %leaf-32)
                       (h %color-32)
                       (i t)
                       (j boolean)
                       (k (list %known-32) :optional t)))))))
  (ok (null (%type-warnings (lambda () (make-schema nil '((v keyword) (w (vector integer)))))))))

(deftest deftype-slot-types-do-not-warn
  ;; #46: DEFTYPE names, plain and with arguments, count as known on every Lisp.
  (eval '(deftype %small-46 () '(integer 0 9)))
  (eval '(deftype %range-46 (lo hi) `(integer ,lo ,hi)))
  (ok (null (%type-warnings
             (lambda ()
               (make-schema nil '((a %small-46) (b (%range-46 1 5)) (c (list %small-46)))))))))

(deftest forward-reference-warns-then-works
  ;; Fresh names, so a rerun in the same image starts from no class.
  (let ((outer (intern (%fresh-name "%FWD-32")))
        (later (intern (%fresh-name "%LATER-32"))))
    (ok (equal `((later ,later))
               (%type-warnings (lambda () (eval `(defschema ,outer () (later ,later)))))))
    (eval `(defschema ,later () (n integer)))
    (let ((o (parse outer (%ht "later" (%ht "n" 5)))))
      (ok (eql 5 (slot-value (slot-value o 'later) 'n))))))
