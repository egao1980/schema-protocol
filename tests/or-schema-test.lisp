(in-package #:schema-protocol/tests)

;;; #59: a value that is no object is an issue of a nested schema type, so the
;;; next alternative of an (or SCHEMA T) gets its turn.

(defschema %or-box-59 ()
  (a integer))

(defschema %or-lid-59 ()
  (b string))

(defschema %or-slot-59 ()
  (v (or %or-box-59 integer)))

(defschema %nested-slot-59 ()
  (box %or-box-59))

(defschema %nested-list-59 ()
  (boxes (list %or-box-59)))

;; Checks of their own that signal at once (SCHEMA-FAIL), one per hook.
(defschema %or-even-59 ()
  (v integer))

(defmethod validate-object :after ((object %or-even-59))
  (when (oddp (slot-value object 'v))
    (schema-fail '("v") "must be even")))

(defschema %or-small-59 ()
  (v integer))

(defmethod validate-field ((schema (eql '%or-small-59)) (slot (eql 'v)) value)
  (when (< 100 value)
    (schema-fail '("v") "must be small")))

(defschema %or-any-59 ()
  (v integer))

(defschema %or-check-slot-59 ()
  (x (or %or-even-59 %or-any-59)))

(deftest-parametrize or-schema-accepts-the-other-type
    ((type value)
     ('integer 3)
     ('(integer 0 5) 3)
     ('number 1.5)
     ('real 1/2)
     ('float 1.5d0)
     ('string "x")
     ('boolean t)
     ('keyword :k)
     ('symbol 'foo)
     ('(member :a :b) :b)
     ('(eql :a) :a)
     ('(satisfies evenp) 2)
     ('null :null)
     (:null :null)
     (t 3)
     ('vector #(1 2))
     ('(vector integer) #(1 2))
     ('(list integer) '(1 2))
     ('(list integer) '(1 2 3))
     ('%or-lid-59 (%ht "b" "x")))
  (dolist (spec (list (list 'or '%or-box-59 type) (list 'or type '%or-box-59)))
    (let ((got (validate-value spec value)))
      (if (hash-table-p value)
          (ok (typep got '%or-lid-59) (format nil "~S" spec))
          (ok (equalp value got) (format nil "~S" spec))))))

(deftest-parametrize or-schema-still-takes-the-object
    ((spec)
     ('(or %or-box-59 integer))
     ('(or integer %or-box-59))
     ('(or :null %or-box-59))
     ('(or (or string %or-box-59) integer)))
  (let ((got (validate-value spec (%ht "a" 1))))
    (ok (typep got '%or-box-59))
    (ok (eql 1 (slot-value got 'a)))))

(deftest-parametrize or-schema-nested-and-null
    ((spec value)
     ('(or %or-box-59 :null integer) 3)
     ('(or %or-box-59 :null integer) :null)
     ('(or :null %or-box-59 integer) 3)
     ('(or (or %or-box-59 string) integer) 3)
     ('(or (or %or-box-59 string) integer) "x")
     ('(or %or-box-59 (or %or-lid-59 integer)) 3))
  (ok (equalp value (validate-value spec value))))

(deftest or-schema-elements
  (let ((got (validate-value '(list (or %or-box-59 integer)) (list 1 (%ht "a" 2) 3))))
    (ok (eql 1 (first got)))
    (ok (typep (second got) '%or-box-59))
    (ok (eql 3 (third got))))
  (ok (equalp #(1 2) (validate-value '(vector (or %or-box-59 integer)) #(1 2))))
  (ok (equal '(1 2) (validate-value '(or (list %or-box-59) (list integer)) '(1 2)))))

(deftest or-schema-coerce
  (ok (eql 3 (validate-value '(or %or-box-59 integer) "3" :coerce t))))

(deftest or-schema-refuses-with-one-issue
  (ok (equal '((nil "expected one of (OR %OR-BOX-59 INTEGER)" "x" nil))
             (%vv-issues '(or %or-box-59 integer) "x")))
  (ok (equal '((nil "expected one of (OR %OR-BOX-59 %OR-LID-59)" 3 nil))
             (%vv-issues '(or %or-box-59 %or-lid-59) 3))))

(deftest or-schema-slot
  (ok (eql 3 (slot-value (parse '%or-slot-59 (%ht "v" 3)) 'v)))
  (ok (validp '%or-slot-59 (%ht "v" (%ht "a" 1))))
  (ng (validp '%or-slot-59 (%ht "v" "x"))))

(deftest-parametrize or-schema-check-that-signals
    ((spec n type)
     ('(or %or-even-59 %or-any-59) 3 '%or-any-59)
     ('(or %or-even-59 %or-any-59) 4 '%or-even-59)
     ('(or %or-any-59 %or-even-59) 3 '%or-any-59)
     ('(or %or-small-59 %or-any-59) 101 '%or-any-59)
     ('(or (or %or-even-59 %or-small-59) %or-any-59) 101 '%or-any-59))
  (ok (typep (validate-value spec (%ht "v" n)) type)))

(deftest or-schema-check-that-signals-slot-and-none
  (ok (typep (slot-value (parse '%or-check-slot-59 (%ht "x" (%ht "v" 3))) 'x)
             '%or-any-59))
  (testing "no alternative left: one issue"
    (ok (equal '((nil "expected one of (OR %OR-EVEN-59 STRING)"))
               (mapcar (lambda (issue) (subseq issue 0 2))
                       (%vv-issues '(or %or-even-59 string) (%ht "v" 3))))))
  (testing "outside an (or ...) the check signals as before"
    (ok (equal '((("v") "must be even" nil nil))
               (%vv-issues '%or-even-59 (%ht "v" 3)))))
  (testing "a mistake in the schema is no mismatch"
    (ok (signals (validate-value '(or %or-any-59 %no-such-type-59) (%ht "v" 3))
                 'schema-unknown-type))))

;; #62: every alternative's check refuses; the issue names the alternatives.
(deftest-parametrize or-schema-every-check-signals
    ((spec message)
     ('(or %or-even-59 %or-small-59)
      "expected one of (OR %OR-EVEN-59 %OR-SMALL-59)")
     ('(or %or-small-59 %or-even-59)
      "expected one of (OR %OR-SMALL-59 %OR-EVEN-59)"))
  (let ((issues (%vv-issues spec (%ht "v" 101))))
    (ok (= 1 (length issues)))
    (ok (equal message (second (first issues))))))

(defun %parse-issues-59 (schema source)
  "Issues of (PARSE SCHEMA SOURCE) as (path message value), or :NONE."
  (handler-case (progn (parse schema source) :none)
    (schema-validation-error (e)
      (mapcar (lambda (i)
                (list (schema-issue-path i) (schema-issue-message i)
                      (schema-issue-value i)))
              (schema-validation-error-issues e)))))

(deftest nested-value-that-is-no-object
  (testing "an issue with its path"
    (ok (equal '((("box") "expected %OR-BOX-59" 3))
               (%parse-issues-59 '%nested-slot-59 (%ht "box" 3))))
    (ok (equal '((("boxes" 1) "expected %OR-BOX-59" 3))
               (%parse-issues-59 '%nested-list-59
                                 (%ht "boxes" (list (%ht "a" 1) 3))))))
  (testing "a bare value"
    (ok (equal '((nil "expected %OR-BOX-59" 3 nil)) (%vv-issues '%or-box-59 3)))
    (ng (value-valid-p '%or-box-59 3)))
  (testing "lists that are neither plist nor alist"
    (dolist (value '((:a) (1 2) (1 . 2) (("a" . 1) 2)))
      (ng (value-valid-p '%or-box-59 value) (format nil "~S" value))))
  (testing "plist, alist and instance are objects as before"
    (dolist (value (list '(:a 1) '(("a" . 1)) (parse '%or-box-59 '(:a 1))))
      (ok (value-valid-p '%or-box-59 value) (format nil "~S" value)))))

(deftest nested-value-that-is-no-object-field-restart
  (let ((got (handler-bind ((schema-field-invalid
                             (lambda (c) (use-value :fixed c))))
               (parse '%nested-slot-59 (%ht "box" 3)))))
    (ok (eq :fixed (slot-value got 'box)))))

(deftest parse-source-that-is-no-object
  (testing "the caller's own source stays a plain schema-error"
    (ok (eq 'schema-error
            (handler-case (parse '%or-box-59 3)
              (schema-error (e) (type-of e)))))))
