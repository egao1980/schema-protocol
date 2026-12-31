(in-package #:schema-protocol)

(defvar *schema-issues* nil)
(defvar *schema-path* nil)
(defvar *schema-collecting* nil)
(defvar *schema-element* nil
  "True while parsing the elements of a sequence field: its length limits are not reapplied.")

(defvar *schema-field-restarts* nil
  "True inside a PARSE field's restarts: RECORD-ISSUE signals SCHEMA-FIELD-INVALID.")

(defvar *schema-trial* nil
  "True while PARSE-OR tries an alternative: its issues are tentative, never signalled.")

(defun slot-is-required-p (slot)
  (cond
    ((not (slot-wire-p slot)) nil)
    ((slot-optional-p slot) nil)
    ((slot-required-p slot) t)
    ((slot-definition-initfunction slot) nil)
    (t t)))

(defun normalize-path (path)
  (cond
    ((null path) nil)
    ((listp path) path)
    (t (list path))))

(defun record-issue (path message &key value slot)
  (let ((issue (make-schema-issue :path (append *schema-path* (normalize-path path))
                                  :message message
                                  :value value
                                  :slot slot)))
    (push issue *schema-issues*)
    (when (and *schema-field-restarts* (not *schema-trial*))
      (signal 'schema-field-invalid :issue issue)))
  nil)

(defun schema-issue (path message &key value slot)
  "Record a validation issue (collected during PARSE/VALIDATE)."
  (record-issue path message :value value :slot slot))

(defun schema-fail (path message &key value slot)
  "Signal immediately with a single issue."
  (error 'schema-validation-error
         :issues (list (make-schema-issue :path (append *schema-path* (normalize-path path))
                                          :message message
                                          :value value
                                          :slot slot))))

(defun %raise-issues ()
  (when *schema-issues*
    (error 'schema-validation-error :issues (nreverse *schema-issues*))))

(defgeneric validate-field (schema-name slot-name value)
  (:documentation "Hook called by PARSE once per field, after its type and constraint checks.
SCHEMA-NAME and SLOT-NAME are symbols; the return value is ignored.
Scalar slot: VALUE is the parsed value (also after a constraint issue).
Sequence slot (list, vector, sequence; #41): one call with the whole parsed
container the slot will hold, after its elements; never with an element; not
called when the field already has an issue (wrong container, length, element).")
  (:method (schema-name slot-name value)
    (declare (ignore schema-name slot-name))
    value))

(defgeneric coerce-field (schema-name slot-name value)
  (:documentation "Optional per-slot coercion. Default returns VALUE.")
  (:method (schema-name slot-name value)
    (declare (ignore schema-name slot-name))
    value))

(defgeneric validate-object (object)
  (:documentation "Model-level checks. Specialize with :AFTER.")
  (:method ((object schema-object))
    object)
  (:method ((object standard-object))
    object))

(defgeneric validate-object-as (schema object)
  (:documentation "Checks of the class the caller named. PARSE and VALIDATE call it once for
each object, right after VALIDATE-OBJECT, with SCHEMA the class object they were
given, or the one of the slot or element type for a nested value. For a tagged
union that is the union, while OBJECT is an instance of a variant; a variant
parsed on its own gets the variant. Report with SCHEMA-ISSUE; the value is
ignored. Specialize SCHEMA on SCHEMA-CLASS or (EQL (FIND-CLASS 'NAME)). The
default does nothing.")
  (:method ((schema schema-class) (object standard-object))
    nil))

(defun stringify-key (key)
  (etypecase key
    (string key)
    (symbol (string-downcase (symbol-name key)))
    (character (string key))))

(defun table-from-source (source)
  (cond
    ((hash-table-p source)
     (let ((out (make-hash-table :test #'equal)))
       (maphash (lambda (k v) (setf (gethash (stringify-key k) out) v)) source)
       out))
    ((null source)
     (make-hash-table :test #'equal))
    ((and (listp source) (consp (first source)))
     (let ((out (make-hash-table :test #'equal)))
       (dolist (pair source out)
         (setf (gethash (stringify-key (car pair)) out) (cdr pair)))))
    ((listp source)
     (unless (evenp (length source))
       (error 'schema-error :message "plist source has odd length"))
     (let ((out (make-hash-table :test #'equal)))
       (loop for (k v) on source by #'cddr
             do (setf (gethash (stringify-key k) out) v))
       out))
    (t
     (error 'schema-error
            :message (format nil "cannot parse ~S as an object" (type-of source))))))

(defun %object-source-p (source)
  "True when TABLE-FROM-SOURCE can read SOURCE: a hash table, plist or alist
   whose keys STRINGIFY-KEY takes."
  (flet ((key-p (key) (typep key '(or string symbol character))))
    (cond
      ((hash-table-p source)
       (loop for key being the hash-keys of source always (key-p key)))
      ((or (not (listp source)) (cdr (last source))) nil)
      ((consp (first source))
       (every (lambda (pair) (and (listp pair) (key-p (car pair)))) source))
      (t
       (and (evenp (length source))
            (loop for (key) on source by #'cddr always (key-p key)))))))

(defun %aliases-list (aliases)
  (cond
    ((null aliases) nil)
    ((and (consp aliases) (eq (first aliases) 'quote))
     (%aliases-list (second aliases)))
    ((and (consp aliases) (or (stringp (first aliases)) (symbolp (first aliases))))
     aliases)
    ((or (stringp aliases) (symbolp aliases))
     (list aliases))
    (t aliases)))

(defun field-lookup-keys (slot schema)
  (remove-duplicates
   (append (when (%slot-key slot) (list (stringify-key (%slot-key slot))))
           (mapcar #'stringify-key (%aliases-list (slot-aliases slot)))
           (list (slot-wire-key slot schema)
                 (string-downcase (symbol-name (slot-definition-name slot)))))
   :test #'equal))

(defun lookup-field (slot table schema)
  (dolist (k (field-lookup-keys slot schema) (values nil nil nil))
    (multiple-value-bind (v ok) (gethash k table)
      (when ok (return (values v t k))))))

(defun %issue-slot (schema slot)
  "Slot name for an issue; NIL for a bare value (no SCHEMA)."
  (and schema slot (slot-definition-name slot)))

(defun parse-or (spec value schema slot path &key coerce)
  (dolist (alt (%type-args spec)
               (progn
                 (record-issue path (format nil "expected one of ~S" spec)
                               :value value
                               :slot (%issue-slot schema slot))
                 value))
    (let ((*schema-issues* nil)
          (*schema-trial* t))
      (handler-case
          (let ((got (parse-value alt value schema slot path :coerce coerce)))
            (unless *schema-issues*
              (return got)))
        ;; A hook's own check that signals (SCHEMA-FAIL): no match either (#59).
        (schema-validation-error () nil)))))

(defun parse-seq (spec value schema slot path &key coerce)
  (let* ((kind (type-kind spec))
         (elt (sequence-element-type spec slot))
         (seq (cond
                ((and (eq kind :list) (listp value)) value)
                ((and (eq kind :vector) (vectorp value) (not (stringp value))) value)
                ((and (eq kind :list) (vectorp value) (not (stringp value)))
                 ;; DUMP writes list slots as vectors (JSON arrays): read them back (#39).
                 (coerce value 'list))
                ((and coerce (eq kind :vector) (listp value))
                 (coerce value 'vector))
                ((and (eq kind :sequence) (typep value 'sequence) (not (stringp value)))
                 value)
                (t
                 (record-issue path (format nil "expected ~S" spec)
                               :value value
                               :slot (%issue-slot schema slot))
                 (return-from parse-seq value)))))
    ;; Field lengths bound the outermost container only.
    (when (and slot (not *schema-element*))
      (dolist (msg (check-constraints slot seq))
        (record-issue path msg :value seq :slot (%issue-slot schema slot))))
    (if (null elt)
        seq
        (let ((*schema-element* t))
          (map (if (eq kind :list) 'list 'vector)
               (lambda (item i)
                 (parse-value elt item schema slot (append path (list i)) :coerce coerce))
               seq
               (loop for i from 0 below (length seq) collect i))))))

(defun schema-tag (class)
  (let ((class (schema-of class)))
    (or (schema-class-tag class)
        (loop for super in (class-direct-superclasses class)
              when (schema-class-p super)
                do (let ((tag (schema-tag super)))
                     (when tag (return tag)))))))

(defun discover-schema-subclasses (class)
  (let ((acc '()))
    (labels ((walk (c)
               (dolist (child (class-direct-subclasses c))
                 (when (schema-class-p child)
                   (walk child)
                   (push child acc)))))
      (walk (finalize-schema class)))
    (nreverse acc)))

(defun schema-variants (class)
  "Tagged variants: explicit :VARIANTS or discovered schema subclasses (deepest first)."
  (let* ((class (schema-of class))
         (explicit (schema-class-variants class)))
    (if explicit
        (mapcar #'find-schema explicit)
        (discover-schema-subclasses class))))

(defun variant-tag-values (variant tag-name)
  (let ((slot (schema-slot variant tag-name)))
    (unless slot
      (return-from variant-tag-values nil))
    (let ((spec (normalize-type-spec (slot-definition-type slot))))
      (case (type-kind spec)
        (:eql (list (second spec)))
        (:member (type-args spec))
        (:enum (enum-members spec))
        (t
         (when (slot-definition-initfunction slot)
           (list (funcall (slot-definition-initfunction slot)))))))))

(defun variant-accepts-tag-p (variant tag-name value)
  (let ((slot (schema-slot variant tag-name)))
    (when slot
      (let ((spec (slot-definition-type slot)))
        (or (schema-typep value spec)
            (find value (variant-tag-values variant tag-name) :test #'tag-matches-p))))))

(defun schema-variant (schema tag-value)
  (let* ((class (schema-of schema))
         (tag (schema-tag class)))
    (and tag
         (find-if (lambda (v) (variant-accepts-tag-p v tag tag-value))
                  (schema-variants class)))))

(defun canonicalize-tag (value spec)
  (let ((spec (normalize-type-spec spec)))
    (case (type-kind spec)
    (:enum (or (enum-canonical spec value) value))
    (:member (or (member-canonical spec value) value))
    (:eql (if (tag-matches-p (second spec) value) (second spec) value))
    (:keyword
     (cond
       ((keywordp value) value)
       ((stringp value)
        ;; Only keywords that already exist: an unknown tag stays a string (#26).
        (multiple-value-bind (kw status) (find-symbol (string-upcase value) :keyword)
          (if status kw value)))
       ((symbolp value) (intern (symbol-name value) :keyword))
       (t value)))
    (t value))))

(defun resolve-tagged-class (class table)
  (let ((tag-name (schema-tag class)))
    (unless tag-name
      (return-from resolve-tagged-class (values class nil)))
    (let ((variants (schema-variants class)))
      (unless variants
        (return-from resolve-tagged-class (values class nil)))
      (let ((slot (schema-slot class tag-name)))
        (unless slot
          (error 'schema-error
                 :message (format nil "tag slot ~S missing on ~S" tag-name (class-name class))))
        (multiple-value-bind (raw found) (lookup-field slot table class)
          (unless found
            (record-issue (list (slot-wire-key slot class)) "missing tag"
                          :slot tag-name)
            (return-from resolve-tagged-class (values nil t)))
          (let ((canonical (canonicalize-tag raw (slot-definition-type slot))))
            (let ((matched (find-if (lambda (v)
                                      (variant-accepts-tag-p v tag-name canonical))
                                    variants)))
              (unless matched
                (record-issue (list (slot-wire-key slot class)) "unknown tag"
                              :value raw :slot tag-name)
                (return-from resolve-tagged-class (values nil t)))
              (values matched nil))))))))

(defun parse-nested (spec value path &key coerce extra)
  (cond
    ((json-null-p value)
     (record-issue path (format nil "expected ~S, got null" spec) :value value)
     value)
    ((and (symbolp spec) (typep value spec))
     (validate spec value)
     value)
    ((not (or (%object-source-p value)
              (schema-class-p (class-of value))))
     ;; An issue, not an error: PARSE-OR goes on to its next alternative (#59).
     (record-issue path (format nil "expected ~S" spec) :value value)
     value)
    (t
     (let ((*schema-path* (append *schema-path* (normalize-path path)))
           (*schema-element* nil))
       (parse spec value :coerce coerce :extra extra)))))

(defun %enum-conjunct (spec)
  (cond
    ((eq (type-kind spec) :enum) spec)
    ((and (consp spec) (eq (first spec) 'and))
     (find-if (lambda (s) (eq (type-kind s) :enum)) (rest spec)))
    (t nil)))

(defun inherited-enum-type (class slot-name)
  "Direct slot type on CLASS or a schema superclass that is an enum."
  (labels ((walk (c)
             (let ((d (find slot-name (class-direct-slots c)
                            :key #'slot-definition-name)))
               (when (and d (eq (type-kind (slot-definition-type d)) :enum))
                 (return-from inherited-enum-type (slot-definition-type d))))
             (dolist (s (class-direct-superclasses c))
               (when (schema-class-p s)
                 (walk s)))))
    (when (and class slot-name)
      (walk (schema-of class)))
    nil))

(defun parse-value (spec value schema slot path &key coerce)
  "SCHEMA NIL is a bare value (VALIDATE-VALUE): SLOT only carries options,
   issues get no slot name and no VALIDATE-FIELD hook runs."
  (let* ((enum-part (or (%enum-conjunct spec)
                        (and schema slot
                             (inherited-enum-type schema
                                                  (slot-definition-name slot)))))
         (spec (normalize-type-spec spec))
         (kind (type-kind spec)))
    (when enum-part
      (let ((canon (enum-canonical enum-part value)))
        (when canon (setf value canon))))
    (when (and coerce (member kind '(:integer :number :real :float :string :boolean :keyword
                                     :vector :list)))
      (multiple-value-bind (coerced ok) (coerce-scalar spec value)
        (when ok (setf value coerced))))
    (case kind
      (:or (return-from parse-value
             (parse-or spec value schema slot path :coerce coerce)))
      ((:vector :list :sequence)
       (return-from parse-value
         (parse-seq spec value schema slot path :coerce coerce)))
      (:nested
       (return-from parse-value
         (parse-nested spec value path :coerce coerce)))
      (:enum
       (let ((canon (enum-canonical spec value)))
         (unless canon
           (record-issue path (format nil "expected ~S" spec)
                         :value value
                         :slot (%issue-slot schema slot))
           (return-from parse-value value))
         (setf value canon)))
      (:member
       (multiple-value-bind (canon found) (member-canonical spec value)
         (unless found
           (record-issue path (format nil "expected ~S" spec)
                         :value value
                         :slot (%issue-slot schema slot))
           (return-from parse-value value))
         (setf value canon)))
      (:eql
       (unless (tag-matches-p (second spec) value)
         (record-issue path (format nil "expected ~S" spec)
                       :value value
                       :slot (%issue-slot schema slot))
         (return-from parse-value value))
       (setf value (second spec))))
    (when (and (not (member kind '(:or :vector :list :sequence :nested :enum :member :eql)))
               (not (schema-typep value spec)))
      (record-issue path (format nil "expected ~S" spec)
                    :value value
                    :slot (%issue-slot schema slot))
      (return-from parse-value value))
    (when (and slot (not (member kind '(:or :vector :list :sequence :nested))))
      (dolist (msg (check-constraints slot value :lengths (not *schema-element*)))
        (record-issue path msg :value value :slot (%issue-slot schema slot)))
      (when (and schema (not *schema-element*))
        ;; #41: an element of a sequence slot is never a field.
        (validate-field (class-name (schema-of schema))
                        (slot-definition-name slot)
                        value)))
    value))

(defun %maybe-decode (source format)
  (if (null format)
      source
      (let* ((pkg (find-package "SERDES-PROTOCOL"))
             (fn (and pkg (find-symbol "DECODE" pkg))))
        (unless fn
          (error 'schema-error :message "load serdes-protocol to use :format"))
        (funcall fn source :format format))))

(defun %maybe-encode (value format)
  (let* ((pkg (find-package "SERDES-PROTOCOL"))
         (fn (and pkg (find-symbol "ENCODE" pkg))))
    (unless fn
      (error 'schema-error :message "load serdes-protocol to use :format"))
    (funcall fn value :format format)))

(defun %sequence-field-p (slot)
  "True when SLOT's declared type is a sequence kind at top level (#41)."
  (member (type-kind (normalize-type-spec (slot-definition-type slot)))
          '(:vector :list :sequence)))

(defun %parse-object (schema source &key coerce extra (named (schema-of schema)))
    (let* ((class (schema-of schema))
         (policy (%class-option (or extra (schema-extra-policy class))))
         (table (table-from-source source))
         (consumed (make-hash-table :test #'equal))
         (initargs '())
         (extras (make-hash-table :test #'equal)))
    (finalize-schema class)
    (multiple-value-bind (resolved tag-error)
        (resolve-tagged-class class table)
      (when tag-error
        (return-from %parse-object (make-instance class)))
      (when (and resolved (not (eq resolved class)))
        (return-from %parse-object
          (%parse-object resolved source :coerce coerce :extra extra :named named)))
      (when resolved
        (setf class resolved)))
    (let ((nil-absent (schema-nil-is-absent-p class)))
      (dolist (slot (schema-slots class))
        (when (slot-wire-p slot)
          (let* ((name (slot-definition-name slot))
                 (path (list (slot-wire-key slot class))))
            (multiple-value-bind (raw found key) (lookup-field slot table class)
              (declare (ignore key))
              (dolist (k (field-lookup-keys slot class))
                (when (nth-value 1 (gethash k table))
                  (setf (gethash k consumed) t)))
              (flet ((store (v)
                       (let ((ia (first (slot-definition-initargs slot))))
                         (if ia
                             (setf initargs (list* ia v initargs))
                             (error 'schema-error
                                    :message (format nil "slot ~S has no initarg" name))))))
                (let ((before *schema-issues*))
                  ;; Each issue of this field is signalled (SCHEMA-FIELD-INVALID) inside these
                  ;; restarts (#43); taking one drops the field's issues.
                  (restart-case
                      (let ((*schema-field-restarts* t))
                        (cond
                          ((not found)
                           (when (slot-is-required-p slot)
                             (record-issue path "required" :slot name)))
                          ((%nil-absent-p nil-absent slot raw)
                           ;; (:nil-is-absent t): a NIL (false) field in an optional slot is
                           ;; absent. No coercion, no type check; the slot reads NIL.
                           (store nil))
                          (t
                           (let ((v (if coerce
                                        (coerce-field (class-name class) name raw)
                                        raw)))
                             (setf v (parse-value (slot-definition-type slot) v class slot path
                                                  :coerce coerce))
                             ;; #41: a sequence field gets one call with the whole value, when clean.
                             (when (and (%sequence-field-p slot)
                                        (eq *schema-issues* before))
                               (validate-field (class-name class) name v))
                             (store v)))))
                    (use-value (value)
                      :report "Use this value for the field"
                      (setf *schema-issues* before)
                      (let ((ia (first (slot-definition-initargs slot))))
                        (setf initargs (list* ia value initargs))))
                    (skip-field ()
                      :report "Leave this field unset"
                      (setf *schema-issues* before))
                    (use-default ()
                      :report "Use the slot initform"
                      (setf *schema-issues* before))))))))))
    (maphash (lambda (k v)
               (unless (gethash k consumed)
                 (ecase policy
                   (:forbid (record-issue (list k) "unexpected field" :value v))
                   (:ignore nil)
                   (:allow (setf (gethash k extras) v)))))
             table)
    (let ((obj (apply #'make-instance class initargs)))
      (when (eq policy :allow)
        (setf (schema-extras obj) extras))
      (validate-object obj)
      (validate-object-as named obj)
      obj)))

(defun parse (schema source &key (coerce nil) (extra nil extra-p) format)
  "SOURCE (hash-table / plist / alist / instance) → schema instance.
   :COERCE T enables scalar coercions. :FORMAT delegates decode to serdes-protocol."
  (let ((source (%maybe-decode source format)))
    (when (and (typep source 'standard-object)
               (schema-class-p (class-of source)))
      (validate schema source)
      (return-from parse source))
    (flet ((body ()
             (%parse-object schema source
                            :coerce coerce
                            :extra (and extra-p extra))))
      (if *schema-collecting*
          (body)
          (let ((*schema-collecting* t)
                (*schema-issues* nil)
                (*schema-path* nil))
            (prog1 (body)
              (%raise-issues)))))))

(defun %validate-instance (object named)
  (let* ((class (schema-of object))
         (nil-absent (schema-nil-is-absent-p class)))
    (finalize-schema class)
    (dolist (slot (schema-slots class))
      (when (slot-wire-p slot)
        (let ((name (slot-definition-name slot))
              (path (list (slot-wire-key slot class))))
          (cond
            ((or (not (slot-boundp object name))
                 (%nil-absent-p nil-absent slot (slot-value object name)))
             (when (slot-is-required-p slot)
               (record-issue path "required" :slot name)))
            (t
             (let ((v (slot-value object name))
                   (spec (slot-definition-type slot)))
               (case (type-kind spec)
                 (:nested
                  (unless (or (json-null-p v) (typep v spec))
                    (record-issue path (format nil "expected ~S" spec) :value v :slot name))
                  (when (typep v spec)
                    (let ((*schema-path* (append *schema-path* path)))
                      (%validate-instance v (schema-of spec)))))
                 ((:vector :list :sequence)
                  (if (schema-typep v spec)
                      (dolist (msg (check-constraints slot v))
                        (record-issue path msg :value v :slot name))
                      (record-issue path (format nil "expected ~S" spec) :value v :slot name))
                  (let ((elt (sequence-element-type spec slot)))
                    (when (and elt (nested-schema-type-p elt))
                      (loop for item across (coerce v 'vector)
                            for i from 0
                            do (when (typep item elt)
                                 (let ((*schema-path* (append *schema-path* path (list i))))
                                   (%validate-instance item (schema-of elt))))))))
                 (t
                  (unless (schema-typep v spec)
                    (record-issue path (format nil "expected ~S" spec) :value v :slot name))
                  (dolist (msg (check-constraints slot v))
                    (record-issue path msg :value v :slot name))))))))))
    (validate-object object)
    (validate-object-as named object)
    object))

(defun validate (schema value &key coerce extra format)
  "Validate VALUE. Tables are parsed. Instances are checked in place.
   With (:nil-is-absent t), NIL in an optional slot is treated as unbound."
  (cond
    ((and (typep value 'standard-object)
          (schema-class-p (class-of value)))
     (flet ((check ()
              ;; An instance must be of SCHEMA or a subclass before its slots count.
              (let ((class (schema-of schema)))
                (if (typep value class)
                    (%validate-instance value class)
                    (progn
                      (record-issue nil (format nil "expected an instance of ~S, got ~S"
                                                (class-name class) (type-of value))
                                    :value value)
                      value)))))
       (if *schema-collecting*
           (check)
           (let ((*schema-collecting* t)
                 (*schema-issues* nil)
                 (*schema-path* nil))
             (prog1 (check)
               (%raise-issues))))))
    (t
     (parse schema value :coerce coerce :extra extra :format format))))

(defun validp (schema value &key coerce extra)
  (handler-case
      (progn (validate schema value :coerce coerce :extra extra) t)
    (schema-validation-error () nil)))

(defun validate-value (type value &key coerce min-length max-length minimum maximum
                                    pattern format)
  "Check VALUE against the schema type TYPE as a slot of TYPE with these
   options would. Return the value that slot would hold after PARSE (coerced
   when COERCE; a nested schema type gives an instance). Otherwise signal
   SCHEMA-VALIDATION-ERROR with every issue, paths relative to VALUE, with a
   USE-VALUE restart that returns its value unchecked. A TYPE that names no
   type signals SCHEMA-UNKNOWN-TYPE. No schema class is made."
  (ensure-known-type type)
  (multiple-value-bind (result issues)
      (let ((options (make-instance 'value-options
                                    :format format :pattern pattern
                                    :min-length min-length :max-length max-length
                                    :minimum minimum :maximum maximum))
            (*schema-collecting* t)
            (*schema-issues* nil)
            (*schema-path* nil)
            (*schema-element* nil)
            (*schema-field-restarts* nil))
        (values (parse-value type value nil options nil :coerce coerce)
                (reverse *schema-issues*)))
    (if issues
        (restart-case (error 'schema-validation-error :issues issues)
          (use-value (new)
            :report "Return a value in its place, unchecked."
            :interactive (lambda ()
                           (format *query-io* "Value (evaluated): ")
                           (force-output *query-io*)
                           (list (eval (read *query-io*))))
            new))
        result)))

(defun value-valid-p (type value &key coerce min-length max-length minimum maximum
                                   pattern format)
  "T when VALIDATE-VALUE accepts VALUE, else NIL. Errors other than
   SCHEMA-VALIDATION-ERROR (an unknown TYPE) pass through."
  (handler-case
      (progn (validate-value type value :coerce coerce
                                        :min-length min-length :max-length max-length
                                        :minimum minimum :maximum maximum
                                        :pattern pattern :format format)
        t)
    (schema-validation-error () nil)))

(defun dump-value (value)
  "VALUE with nested schema instances dumped. Conses keep their shape: an
   alist or a dotted pair in a T slot passes through (#33)."
  (cond
    ((and (typep value 'standard-object) (schema-class-p (class-of value)))
     (dump value :as :hash-table))
    ((and (vectorp value) (not (stringp value)))
     (map 'vector #'dump-value value))
    ((consp value)
     ;; Walk the spine without recursion; a non-NIL atom tail stays dotted.
     (let* ((head (list nil))
            (tail head))
       (loop for rest = value then (cdr rest)
             while (consp rest)
             do (setf tail (setf (cdr tail) (list (dump-value (car rest)))))
             finally (setf (cdr tail) (dump-value rest)))
       (cdr head)))
    (t value)))

(defun %list-slot-p (schema-name slot-name)
  "True when SLOT-NAME of the schema named SCHEMA-NAME is declared LIST or (LIST X)."
  (let* ((class (and schema-name (symbolp schema-name) (find-schema schema-name nil)))
         (slot (and class (schema-slot class slot-name))))
    (and slot (eq (type-kind (slot-definition-type slot)) :list))))

(defgeneric dump-field (schema-name slot-name value)
  (:documentation "Wire value of one slot. DUMP calls it once for each slot it writes
   (wire slot, :DUMP not NIL, bound) and writes the result as is.
   SCHEMA-NAME is the class name of the object, SLOT-NAME the slot name, VALUE the
   slot's value. Default: a LIST or (LIST X) slot gives a simple vector of the dumped
   elements (NIL gives #()); any other slot dumps as DUMP-VALUE does (schema objects
   to hash tables, vectors element-wise). Specialize with EQL on the names;
   CALL-NEXT-METHOD gives the default.")
  (:method (schema-name slot-name value)
    (if (and (listp value) (%list-slot-p schema-name slot-name))
        (map 'vector #'dump-value value)
        (dump-value value))))

(defun compute-field-key (name schema)
  (style-key name (schema-key-style-policy schema)))

(defun dump (object &key (as :hash-table) (include-computed t) format)
  "Instance → hash-table (default), :plist, or :alist. :FORMAT encodes via serdes.
   Each written slot's value comes from DUMP-FIELD (once per slot, result stored as
   is): LIST / (LIST X) slots dump as vectors, NIL as #(). Computed fields and
   extras do not go through it. Unbound slots are omitted, and so is NIL in an
   optional slot when (:nil-is-absent t) is on (DUMP-FIELD is not called for it).
   :plist keys are keywords; an extras key (:extra :allow) with no keyword yet
   stays a string, so outside input never interns symbols."
  (let* ((class (schema-of object))
         (out (make-hash-table :test #'equal))
         (extras-keys (make-hash-table :test #'equal)))
    (finalize-schema class)
    (let ((nil-absent (schema-nil-is-absent-p class)))
      (dolist (slot (schema-slots class))
        (when (and (slot-wire-p slot) (slot-dump-p slot))
          (let ((name (slot-definition-name slot)))
            (when (slot-boundp object name)
              (let ((v (slot-value object name)))
                (unless (%nil-absent-p nil-absent slot v)
                  (setf (gethash (slot-wire-key slot class) out)
                        (dump-field (class-name (class-of object)) name v)))))))))
    (when include-computed
      (dolist (cname (schema-class-computes class))
        (when (fboundp cname)
          (setf (gethash (compute-field-key cname class) out)
                (dump-value (funcall cname object))))))
    (when (eq (schema-extra-policy class) :allow)
      (let ((bag (schema-extras object)))
        (when bag
          (maphash (lambda (k v)
                     (unless (nth-value 1 (gethash k out))
                       (setf (gethash k out) v
                             (gethash k extras-keys) t)))
                   bag))))
    (let ((shaped (ecase as
                    (:hash-table out)
                    (:plist
                     ;; Schema keys become keywords. Extras keys come from outside input
                     ;; and are never interned (#28): an existing keyword, else the string.
                     (let ((acc '()))
                       (maphash (lambda (k v)
                                  (setf acc (list* v (if (nth-value 1 (gethash k extras-keys))
                                                         (or (find-symbol (string-upcase k) :keyword) k)
                                                         (intern (string-upcase k) :keyword))
                                                   acc)))
                                out)
                       (nreverse acc)))
                    (:alist
                     (let ((acc '()))
                       (maphash (lambda (k v) (push (cons k v) acc)) out)
                       (nreverse acc))))))
      (if format
          (%maybe-encode shaped format)
          shaped))))

(defgeneric json-schema (schema &key draft)
  (:documentation "Emit a JSON Schema document. Wrapper for (EMIT-SCHEMA SCHEMA :FORMAT :JSON).")
  (:method (schema &key (draft :draft-07))
    (emit-schema schema :format :json :draft draft)))

(defgeneric xsd-schema (schema &key version)
  (:documentation "Emit an XSD document. Wrapper for (EMIT-SCHEMA SCHEMA :FORMAT :XSD).")
  (:method (schema &key (version :1.0))
    (emit-schema schema :format :xsd :version version)))

(defgeneric arrow-schema (schema &key)
  (:documentation "Emit an Arrow schema. Wrapper for (EMIT-SCHEMA SCHEMA :FORMAT :ARROW).")
  (:method (schema &key)
    (emit-schema schema :format :arrow)))

(defgeneric avro-schema (schema &key)
  (:documentation "Emit an Avro schema. Wrapper for (EMIT-SCHEMA SCHEMA :FORMAT :AVRO).")
  (:method (schema &key)
    (emit-schema schema :format :avro)))
