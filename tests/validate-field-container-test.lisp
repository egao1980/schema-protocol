(in-package #:schema-protocol/tests)

;;; #41 contract (team-solve): PARSE calls VALIDATE-FIELD once per sequence field
;;; with the whole parsed container, after its elements; never once per element.

(defvar *vfc-calls* '()
  "(slot-name value) for each VALIDATE-FIELD call on the VFC- schemas, newest first.")

(defschema vfc-mark ()
  (label string))

(defschema vfc-post ()
  (title string)
  (tags (list string))
  (scores (vector integer) :optional t)
  (extra list :optional t)
  (marks (list vfc-mark) :optional t))

(defmethod validate-field ((schema (eql 'vfc-post)) slot value)
  (push (list slot value) *vfc-calls*)
  (when (and (eq slot 'tags) (null value))
    (schema-fail '("tags") "at least one tag" :value value :slot 'tags))
  value)

(defmethod validate-field ((schema (eql 'vfc-mark)) slot value)
  (push (list (list 'vfc-mark slot) value) *vfc-calls*)
  value)

(defun %vfc-parse (source)
  "PARSE 'VFC-POST SOURCE; the instance and the hook calls, oldest first."
  (let ((*vfc-calls* '()))
    (values (parse 'vfc-post source) (reverse *vfc-calls*))))

(defun %vfc-calls-for (slot calls)
  (remove-if-not (lambda (c) (equal slot (first c))) calls))

(deftest validate-field-gets-the-whole-list
  (multiple-value-bind (p calls) (%vfc-parse '(:title "t" :tags ("a" "b")))
    (ok (equal '("a" "b") (slot-value p 'tags)))
    (ok (equal '((tags ("a" "b"))) (%vfc-calls-for 'tags calls))
        "one call, with the parsed list")
    (ok (equal '((title "t")) (%vfc-calls-for 'title calls))
        "scalar slots: one call, as before")))

(deftest validate-field-gets-the-whole-vector
  (multiple-value-bind (p calls) (%vfc-parse '(:title "t" :tags ("a") :scores #(1 2)))
    (declare (ignore p))
    (let ((c (%vfc-calls-for 'scores calls)))
      (ok (= 1 (length c)))
      (ok (vectorp (second (first c))))
      (ok (equalp #(1 2) (second (first c)))))))

(deftest validate-field-list-from-a-vector-source
  ;; A JSON array (vector) for a list slot is parsed to a list first (#39).
  (multiple-value-bind (p calls) (%vfc-parse (list :title "t" :tags (vector "a" "b")))
    (declare (ignore p))
    (ok (equal '((tags ("a" "b"))) (%vfc-calls-for 'tags calls)))))

(deftest validate-field-never-sees-elements
  (multiple-value-bind (p calls) (%vfc-parse '(:title "t" :tags ("a" "b") :scores #(1 2)
                                               :extra (1 "x")))
    (declare (ignore p))
    (ok (every (lambda (c) (member (first c) '(title tags scores extra))) calls))
    (ok (notany (lambda (c) (or (stringp (second c)) (integerp (second c))))
                (remove 'title calls :key #'first))
        "no call with a single element")
    (ok (equal '((extra (1 "x"))) (%vfc-calls-for 'extra calls))
        "untyped LIST slot: one call with the list")))

(deftest validate-field-sees-the-empty-list
  (let ((*vfc-calls* '()))
    (let ((err (handler-case (progn (parse 'vfc-post '(:title "t" :tags ())) nil)
                 (schema-validation-error (e) e))))
      (ok (equal '((tags nil)) (%vfc-calls-for 'tags (reverse *vfc-calls*)))
          "the empty list reaches the hook")
      (ok err "the hook rejects it")
      (when err
        (let ((i (first (schema-validation-error-issues err))))
          (ok (equal '("tags") (schema-issue-path i)))
          (ok (equal "at least one tag" (schema-issue-message i))))))))

(deftest validate-field-not-called-when-elements-fail
  (let ((*vfc-calls* '()))
    (let ((err (handler-case (progn (parse 'vfc-post '(:title "t" :tags ("a" 7))) nil)
                 (schema-validation-error (e) e))))
      (ok err)
      (when err
        (ok (equal '(("tags" 1)) (mapcar #'schema-issue-path
                                         (schema-validation-error-issues err)))))
      (ok (null (%vfc-calls-for 'tags *vfc-calls*))
          "no hook call on a container whose elements have issues"))))

(deftest validate-field-not-called-on-a-wrong-container
  (let ((*vfc-calls* '()))
    (ok (signals (parse 'vfc-post '(:title "t" :tags "a")) 'schema-validation-error))
    (ok (null (%vfc-calls-for 'tags *vfc-calls*)))))

(deftest validate-field-nested-elements-keep-their-hooks
  (multiple-value-bind (p calls)
      (%vfc-parse '(:title "t" :tags ("a") :marks ((:label "x") (:label "y"))))
    (declare (ignore p))
    (ok (equal '(((vfc-mark label) "x") ((vfc-mark label) "y"))
               (%vfc-calls-for '(vfc-mark label) calls))
        "each nested instance's own fields")
    (let ((c (%vfc-calls-for 'marks calls)))
      (ok (= 1 (length c)))
      (ok (and (listp (second (first c)))
               (= 2 (length (second (first c))))
               (every (lambda (m) (typep m 'vfc-mark)) (second (first c))))
          "one call on the list of instances"))))

(deftest validate-field-container-use-value-restart
  ;; SCHEMA-FAIL in the container hook: USE-VALUE replaces the whole field.
  (let ((p (handler-bind ((schema-validation-error
                            (lambda (c) (declare (ignore c)) (invoke-restart 'use-value '("x")))))
             (parse 'vfc-post '(:title "t" :tags ())))))
    (ok (equal '("x") (slot-value p 'tags)))))
