(in-package #:schema-protocol/tests)

;;; schema-protocol#34 contract (team-solve): type-directed DUMP and the
;;; DUMP-FIELD generic function (dump-side twin of COERCE-FIELD).
;;; DUMP-FIELD is reached through %DF-FN, so this file compiles before the
;;; export exists.

(defun %df-fn ()
  "DUMP-FIELD exported from SCHEMA-PROTOCOL, or NIL."
  (multiple-value-bind (sym status) (find-symbol "DUMP-FIELD" '#:schema-protocol)
    (and sym (eq status :external) (fboundp sym) sym)))

(defschema %df-kid ()
  (n integer))

(defschema %df-lists ()
  (names (list string))
  (items list :optional t)
  (kids (list %df-kid) :optional t)
  (tags (vector string) :optional t)
  (meta t :optional t))

(defschema %df-role ()
  (role keyword)
  (aliases (list string) :optional t)
  (note string :optional t))

(defvar *df-calls* '()
  "(slot-name value) of each DUMP-FIELD call seen by the recording method.")

(defun %df-define-methods ()
  "Methods on DUMP-FIELD for %DF-ROLE: ROLE maps a keyword to its wire name,
   ALIASES is returned as a list (written as is), NOTE is recorded. True when
   DUMP-FIELD exists."
  (let ((df (%df-fn)))
    (when df
      (eval `(defmethod ,df ((schema (eql '%df-role)) (slot (eql 'role)) value)
               (push (list 'role value) *df-calls*)
               (ecase value (:user "ROLE_USER") (:agent "ROLE_AGENT"))))
      (eval `(defmethod ,df ((schema (eql '%df-role)) (slot (eql 'aliases)) value)
               (push (list 'aliases value) *df-calls*)
               (copy-list value)))
      (eval `(defmethod ,df ((schema (eql '%df-role)) (slot (eql 'note)) value)
               (push (list 'note value) *df-calls*)
               (call-next-method)))
      t)))

(deftest dump-field-is-an-exported-generic-function
  (let ((df (%df-fn)))
    (ok df "dump-field is exported and fbound")
    (ok (and df (typep (fdefinition df) 'generic-function)) "a generic function")))

(deftest dump-writes-list-slots-as-vectors
  (let ((d (dump (make-instance '%df-lists
                                :names '("a" "b")
                                :items '(1 2)
                                :kids (list (make-instance '%df-kid :n 1)
                                            (make-instance '%df-kid :n 2))))))
    (ok (vectorp (gethash "names" d)) "(list string) dumps as a vector")
    (ok (equalp #("a" "b") (gethash "names" d)))
    (ok (vectorp (gethash "items" d)) "list dumps as a vector")
    (ok (equalp #(1 2) (gethash "items" d)))
    (let ((kids (gethash "kids" d)))
      (ok (vectorp kids) "(list schema) dumps as a vector")
      (ok (and (vectorp kids) (= 2 (length kids))
               (every #'hash-table-p kids)
               (equal '(1 2) (map 'list (lambda (h) (gethash "n" h)) kids)))
          "of dumped nested objects"))))

(deftest dump-writes-nil-list-slots-as-empty-vectors
  (let ((d (dump (make-instance '%df-lists :names nil :items nil :kids nil))))
    (dolist (key '("names" "items" "kids"))
      (ok (and (vectorp (gethash key d)) (zerop (length (gethash key d))))
          (format nil "~a: NIL dumps as #() (JSON [])" key)))))

(deftest dump-leaves-other-slots-alone
  (let ((d (dump (make-instance '%df-lists :names '("a") :tags #("x") :meta '(1 2)))))
    (ok (equalp #("x") (gethash "tags" d)) "(vector string) unchanged")
    (ok (equal '(1 2) (gethash "meta" d)) "a list in a T slot stays a list")
    (ok (not (nth-value 1 (gethash "items" d))) "an unbound optional list slot is still omitted")))

(deftest dump-list-slots-in-plist-and-alist
  (let ((o (make-instance '%df-lists :names '("a" "b"))))
    (ok (equalp #("a" "b") (getf (dump o :as :plist) :names)) ":plist")
    (ok (equalp #("a" "b") (cdr (assoc "names" (dump o :as :alist) :test #'equal))) ":alist")))

(deftest dump-field-methods-shape-the-wire
  (setf *df-calls* '())
  (ok (%df-define-methods) "methods on dump-field can be defined")
  (when (%df-fn)
    (let ((d (dump (make-instance '%df-role :role :user :aliases '("u")))))
      (ok (equal "ROLE_USER" (gethash "role" d)) "a keyword mapped to its wire name")
      (ok (equal '("u") (gethash "aliases" d)) "a method's result is written as is")
      (ok (not (nth-value 1 (gethash "note" d))) "an unbound slot is not written")
      (ok (equal '(role :user) (assoc 'role *df-calls*)) "called with the slot's own value")
      (ok (not (assoc 'note *df-calls*)) "not called for an unbound slot"))
    (setf *df-calls* '())
    (let ((d (dump (make-instance '%df-role :role :agent :note "n"))))
      (ok (equal "ROLE_AGENT" (gethash "role" d)))
      (ok (equal "n" (gethash "note" d)) "call-next-method gives the default")
      (ok (equal '(note "n") (assoc 'note *df-calls*))))))

(deftest dump-field-default-method
  (let ((df (%df-fn)))
    (ok (and df (equalp #("a") (funcall df '%df-lists 'names '("a"))))
        "the default for a (list string) slot gives a vector")
    (ok (and df (equal "x" (funcall df '%df-role 'note "x")))
        "the default for a string slot gives the value")))
