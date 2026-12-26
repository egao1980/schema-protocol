(in-package #:schema-protocol)

(defvar *schema-registry* (make-hash-table :test #'eq)
  "Map schema class names to schema-class metaobjects.")

(defclass schema-direct-slot-definition (standard-direct-slot-definition)
  ((required :initarg :required :initform nil :reader slot-required-p)
   (optional :initarg :optional :initform nil :reader slot-optional-p)
   (key :initarg :key :initform nil :reader %slot-key)
   (aliases :initarg :aliases :initform nil :reader slot-aliases)
   (format :initarg :format :initform nil :reader slot-format)
   (pattern :initarg :pattern :initform nil :reader slot-pattern)
   (min-length :initarg :min-length :initform nil :reader slot-min-length)
   (max-length :initarg :max-length :initform nil :reader slot-max-length)
   (minimum :initarg :minimum :initform nil :reader slot-minimum)
   (maximum :initarg :maximum :initform nil :reader slot-maximum)
   (element-type :initarg :element-type :initform nil :reader slot-element-type)
   (description :initarg :description :initform nil :reader slot-description)
   (dump :initarg :dump :initform t :reader slot-dump-p)
   (wire :initarg :wire :initform t :reader slot-wire-p)
   (annotations :initarg :annotations :initform nil :reader slot-annotations
                :documentation "Format-specific facts, a plist keyed by format:
(:proto (:number 3 :encoding :sint32)). Shape stays in the other options.")))

(defclass schema-effective-slot-definition (standard-effective-slot-definition)
  ((required :initarg :required :initform nil :accessor slot-required-p)
   (optional :initarg :optional :initform nil :accessor slot-optional-p)
   (key :initarg :key :initform nil :accessor %slot-key)
   (aliases :initarg :aliases :initform nil :accessor slot-aliases)
   (format :initarg :format :initform nil :accessor slot-format)
   (pattern :initarg :pattern :initform nil :accessor slot-pattern)
   (min-length :initarg :min-length :initform nil :accessor slot-min-length)
   (max-length :initarg :max-length :initform nil :accessor slot-max-length)
   (minimum :initarg :minimum :initform nil :accessor slot-minimum)
   (maximum :initarg :maximum :initform nil :accessor slot-maximum)
   (element-type :initarg :element-type :initform nil :accessor slot-element-type)
   (description :initarg :description :initform nil :accessor slot-description)
   (dump :initarg :dump :initform t :accessor slot-dump-p)
   (wire :initarg :wire :initform t :accessor slot-wire-p)
   (annotations :initarg :annotations :initform nil :accessor slot-annotations)
   (schema-type
    :documentation "The schema spec SLOT-DEFINITION-TYPE returns. Set after
the implementation's own initialization, which keeps CL slot type T.")))

(defclass value-options ()
  ((format :initarg :format :initform nil :reader slot-format)
   (pattern :initarg :pattern :initform nil :reader slot-pattern)
   (min-length :initarg :min-length :initform nil :reader slot-min-length)
   (max-length :initarg :max-length :initform nil :reader slot-max-length)
   (minimum :initarg :minimum :initform nil :reader slot-minimum)
   (maximum :initarg :maximum :initform nil :reader slot-maximum)
   (element-type :initform nil :reader slot-element-type))
  (:documentation "Slot options for VALIDATE-VALUE: the constraint readers of a slot, with no class behind them."))

(defclass schema-class (standard-class)
  ((extra :initarg :extra :initform nil :accessor schema-class-extra)
   (key-style :initarg :key-style :initform nil :accessor schema-class-key-style)
   (nil-is-absent :initform :inherit :accessor schema-class-nil-is-absent)
   (computes :initarg :computes :initform nil :accessor schema-class-computes)
   (tag :initarg :tag :initform nil :accessor schema-class-tag)
   (variants :initarg :variants :initform nil :accessor schema-class-variants)
   (annotations :initarg :annotations :initform nil :accessor schema-class-annotations))
  (:documentation "Metaclass for interchange schemas. Slot options carry wire metadata.
   :TAG names the discriminator slot; subclasses (or :VARIANTS) are the union.
   :EXTRA is inherited; NIL means take the parent policy, else default :FORBID.
   :KEY-STYLE is inherited the same way; NIL means take the parent, else :DOWNCASE.
   :NIL-IS-ABSENT (T or NIL) is inherited; not given means take the parent, else NIL.
   When on, NIL in an optional slot is absent (see SCHEMA-NIL-IS-ABSENT-P)."))

(defmethod validate-superclass ((class schema-class) (super standard-class))
  t)

(defmethod validate-superclass ((class schema-class) (super schema-class))
  t)

(defmethod direct-slot-definition-class ((class schema-class) &rest initargs)
  (declare (ignore initargs))
  (find-class 'schema-direct-slot-definition))

(defmethod effective-slot-definition-class ((class schema-class) &rest initargs)
  (declare (ignore initargs))
  (find-class 'schema-effective-slot-definition))

(defparameter *slot-option-names*
  '(required optional key aliases format pattern
    min-length max-length minimum maximum element-type
    description dump wire annotations)
  "Schema options carried by both slot definition classes.")

(defun %copy-slot-options (from to)
  (dolist (slot *slot-option-names*)
    (when (and (slot-exists-p from slot) (slot-boundp from slot)
               (slot-exists-p to slot))
      (setf (slot-value to slot) (slot-value from slot))))
  to)

(defun %init-unbound-slot-options (slot slot-names initargs)
  "Standard slot initialization for the schema options still unbound.
ABCL 1.9's SHARED-INITIALIZE method on SLOT-DEFINITION passes the wrong
arguments to CALL-NEXT-METHOD, so subclass slots get neither initargs nor
initforms. Elsewhere every option is bound already and this does nothing."
  (dolist (def (class-slots (class-of slot)))
    (let ((name (slot-definition-name def)))
      (when (and (member name *slot-option-names*)
                 (not (slot-boundp slot name)))
        (multiple-value-bind (key value foundp)
            (get-properties initargs (slot-definition-initargs def))
          (declare (ignore key))
          (let ((initfunction (slot-definition-initfunction def)))
            (cond
              (foundp
               (setf (slot-value slot name) value))
              ((and initfunction
                    (or (eq slot-names t) (member name slot-names)))
               (setf (slot-value slot name) (funcall initfunction))))))))))

(defmethod shared-initialize :after ((slot schema-direct-slot-definition)
                                     slot-names &rest initargs)
  (%init-unbound-slot-options slot slot-names initargs))

(defmethod initialize-instance :around ((slot schema-direct-slot-definition)
                                        &rest initargs
                                        &key (schema-type nil schema-type-p))
  "DEFSCHEMA writes a slot's type as :SCHEMA-TYPE; the slot keeps it as its :TYPE."
  (if schema-type-p
      (apply #'call-next-method slot :type schema-type initargs)
      (call-next-method)))

(defmethod shared-initialize :after ((slot schema-effective-slot-definition)
                                     slot-names &rest initargs)
  (%init-unbound-slot-options slot slot-names initargs))

(defvar *effective-slot-type* nil
  "Schema spec for the effective slot being made, bound by
COMPUTE-EFFECTIVE-SLOT-DEFINITION. NIL keeps the implementation's type.")

(defmethod initialize-instance :around ((slot schema-effective-slot-definition)
                                        &rest initargs)
  ;; The MOP has no portable (SETF SLOT-DEFINITION-TYPE). Give the
  ;; implementation type T: schema specs are not always CL types, and
  ;; validation is this protocol's job (CCL checks slot types itself).
  (if *effective-slot-type*
      (apply #'call-next-method slot :type t initargs)
      (call-next-method)))

(defmethod initialize-instance :after ((slot schema-effective-slot-definition)
                                       &key &allow-other-keys)
  ;; Runs after every less specific :AFTER method, so the implementation
  ;; has already derived its own type check from T.
  (when *effective-slot-type*
    (setf (slot-value slot 'schema-type) *effective-slot-type*)))

(defmethod slot-definition-type ((slot schema-effective-slot-definition))
  (if (slot-boundp slot 'schema-type)
      (slot-value slot 'schema-type)
      (call-next-method)))

(defmethod compute-effective-slot-definition ((class schema-class) name direct-slots)
  (declare (ignore name))
  (let* ((source (find-if (lambda (d) (typep d 'schema-direct-slot-definition))
                          direct-slots))
         ;; Prefer the most specific direct type. CLOS intersection of
         ;; KEYWORD with (EQL "circ") is empty — useless for tagged slots.
         (effective (let ((*effective-slot-type*
                            (and source (slot-definition-type source))))
                      (call-next-method))))
    (when source
      (%copy-slot-options source effective))
    effective))

(defun finalize-schema (class)
  (unless (class-finalized-p class)
    (finalize-inheritance class))
  class)

(defun %class-option (value)
  "DEFCLASS custom options arrive as the remaining forms (often a 1-list)."
  (if (and (consp value) (null (rest value)))
      (first value)
      value))

(defun %nil-is-absent-option (value)
  "(:NIL-IS-ABSENT …) option VALUE → T or NIL. DEFCLASS passes (T) / (NIL),
   ENSURE-CLASS a bare T / NIL. Anything else is a SCHEMA-ERROR."
  (cond ((and (consp value) (null (rest value)) (member (first value) '(t nil)))
         (first value))
        ((member value '(t nil)) value)
        (t (error 'schema-error
                  :message (format nil ":nil-is-absent takes T or NIL, not ~S" value)))))

(defun %apply-tag-option (class value)
  (let ((v value))
    (when (and (consp v) (null (rest v)) (symbolp (first v)))
      (setf v (first v)))
    (cond
      ((null v) nil)
      ((symbolp v)
       (setf (schema-class-tag class) v))
      ((and (consp v) (symbolp (first v)))
       (setf (schema-class-tag class) (first v))
       (when (rest v)
         (setf (schema-class-variants class) (rest v))))
      (t
       (error 'schema-error
              :message (format nil "bad :tag option ~S" value))))))

;;; Type check at definition (#32). ENUM-OF (enum.lisp) and
;;; %LISP-TYPE-KNOWN-P (types.lisp) load later: late binding is safe, as the
;;; only schema class defined before them (SCHEMA-OBJECT) has a T slot,
;;; decided before either is called.

(defun %type-known-p (spec self)
  "Every type SPEC names is known now. SELF is the class's own name."
  (cond
    ((or (eq spec t) (keywordp spec) (and self (eq spec self))) t)
    ((typep spec 'class) t)
    ((symbolp spec)
     (or (and (enum-of spec) t)
         (and (find-class spec nil) t)
         (%lisp-type-known-p spec)))
    ((consp spec)
     (case (first spec)
       ((or and not)
        (every (lambda (s) (%type-known-p s self)) (rest spec)))
       ((list vector sequence)
        (or (null (rest spec))
            (eq (second spec) '*)
            (%type-known-p (second spec) self)))
       ((member eql satisfies enum function values) t)
       (t (%lisp-type-known-p spec))))
    (t nil)))

(defun %warn-unknown-slot-types (class)
  "One SCHEMA-TYPE-WARNING per direct slot of CLASS with an unknown type, in order."
  (let ((self (class-name class)))
    (dolist (slot (class-direct-slots class))
      (let ((spec (slot-definition-type slot)))
        (unless (%type-known-p spec self)
          (warn 'schema-type-warning
                :schema self
                :slot (slot-definition-name slot)
                :type spec))))))

(defun %apply-class-options (class name extra key-style tag variants
                             annotations annotations-p
                             nil-is-absent nil-is-absent-p check-types)
  "Shared body of the two :AFTER methods: options, type check, registry."
  (when annotations-p
    (setf (schema-class-annotations class) annotations))
  (when extra
    (setf (schema-class-extra class) (%class-option extra)))
  (when key-style
    (setf (schema-class-key-style class) (%class-option key-style)))
  (when nil-is-absent-p
    (setf (schema-class-nil-is-absent class) (%nil-is-absent-option nil-is-absent)))
  (when tag
    (%apply-tag-option class tag))
  (when variants
    (setf (schema-class-variants class) (%class-option variants)))
  ;; Before the registry write: a handler that exits leaves a first
  ;; definition unregistered.
  (when check-types
    (%warn-unknown-slot-types class))
  (when name
    (setf (gethash name *schema-registry*) class)))

(defmethod initialize-instance :after ((class schema-class) &key name extra key-style tag variants (annotations nil annotations-p) (nil-is-absent nil nil-is-absent-p) &allow-other-keys)
  (%apply-class-options class name extra key-style tag variants
                        annotations annotations-p
                        nil-is-absent nil-is-absent-p t))

(defmethod reinitialize-instance :after ((class schema-class) &key name extra key-style tag variants (annotations nil annotations-p) (nil-is-absent nil nil-is-absent-p) (direct-slots nil direct-slots-p) &allow-other-keys)
  (declare (ignore direct-slots))
  (%apply-class-options class name extra key-style tag variants
                        annotations annotations-p
                        nil-is-absent nil-is-absent-p direct-slots-p))

(defclass schema-object ()
  ((%extras :initform nil :initarg :extras :wire nil :dump nil :optional t))
  (:metaclass schema-class)
  (:documentation "Mixin. %EXTRAS is the leftover-field bag when :EXTRA :ALLOW."))

(defun schema-class-p (object)
  (typep object 'schema-class))

(defun schema-name-p (name)
  (let ((class (and (symbolp name) (find-class name nil))))
    (and class (schema-class-p class))))

(defun find-schema (name &optional (errorp t))
  (let ((class (or (gethash name *schema-registry*)
                   (let ((c (find-class name nil)))
                     (and c (schema-class-p c) c)))))
    (cond
      (class class)
      (errorp (error 'schema-unknown :name name :message "not a schema-class"))
      (t nil))))

(defun remove-schema (name)
  "Forget the schema NAME: drop its registry entry and unbind (FIND-CLASS NAME).
T when NAME named a schema, else NIL and nothing changes. Instances made
before keep working; methods specialised on NAME stay. SCHEMA-OBJECT, the
root every schema inherits, signals SCHEMA-ERROR."
  (when (eq name 'schema-object)
    (error 'schema-error :message "remove-schema: SCHEMA-OBJECT is the root of every schema"))
  (let ((class (and name (symbolp name) (find-schema name nil))))
    (when class
      (remhash name *schema-registry*)
      (when (eq (find-class name nil) class)
        (setf (find-class name) nil))
      t)))

(defun list-schemas ()
  (loop for name being the hash-keys of *schema-registry*
        collect name))

(defgeneric schema-of (designator)
  (:documentation "Return the schema-class for a class, name, or instance."))

(defmethod schema-of ((designator schema-class))
  designator)

(defmethod schema-of ((designator symbol))
  (find-schema designator))

(defmethod schema-of ((designator schema-object))
  (class-of designator))

(defmethod schema-of ((designator standard-object))
  (let ((class (class-of designator)))
    (if (schema-class-p class)
        class
        (error 'schema-unknown :name (class-name class)
                               :message "instance is not a schema-class"))))

(defun schema-extra-policy (schema)
  "Resolved :EXTRA policy: :FORBID (default), :IGNORE, or :ALLOW.
   Walks schema superclasses when the class did not set :EXTRA."
  (labels ((walk (class)
             (let ((raw (%class-option (schema-class-extra class))))
               (if raw
                   raw
                   (loop for super in (class-direct-superclasses class)
                         when (schema-class-p super)
                           do (let ((p (walk super)))
                                (when p (return p))))))))
    (or (walk (schema-of schema)) :forbid)))

(defun schema-key-style-policy (schema)
  "Resolved :KEY-STYLE: :DOWNCASE (default), :KEBAB, :SNAKE, :CAMEL, or :PRESERVE.
   Walks schema superclasses when the class did not set :KEY-STYLE."
  (labels ((walk (class)
             (let ((raw (%class-option (schema-class-key-style class))))
               (if raw
                   raw
                   (loop for super in (class-direct-superclasses class)
                         when (schema-class-p super)
                           do (let ((p (walk super)))
                                (when p (return p))))))))
    (or (walk (schema-of schema)) :downcase)))

(defun schema-nil-is-absent-p (schema)
  "Resolved (:NIL-IS-ABSENT …) option of SCHEMA (a name, class or instance): T or NIL.
   Walks schema superclasses when the class did not give the option; an explicit
   NIL turns it off for the class and its children. Default NIL. When T, NIL in an
   optional slot is absent: DUMP omits it, VALIDATE does not check it, PARSE of a
   NIL field stores NIL."
  (labels ((walk (class)
             (let ((raw (schema-class-nil-is-absent class)))
               (if (eq raw :inherit)
                   (loop for super in (class-direct-superclasses class)
                         when (schema-class-p super)
                           do (let ((p (walk super)))
                                (unless (eq p :inherit) (return p)))
                         finally (return :inherit))
                   raw))))
    (eq t (walk (schema-of schema)))))

(defun %nil-absent-p (policy slot value)
  "True when VALUE in SLOT counts as absent under the resolved POLICY
   (SCHEMA-NIL-IS-ABSENT-P of the class): policy on, VALUE is NIL, SLOT optional."
  (and policy (null value) (slot-optional-p slot) t))

(defun extras-table (value)
  "Hash-table / alist / plist → equal hash-table with string keys. NIL → empty table."
  (cond
    ((null value)
     (make-hash-table :test #'equal))
    ((hash-table-p value)
     (let ((out (make-hash-table :test #'equal)))
       (maphash (lambda (k v) (setf (gethash (stringify-key k) out) v)) value)
       out))
    ((and (listp value) (consp (first value)))
     (let ((out (make-hash-table :test #'equal)))
       (dolist (pair value out)
         (setf (gethash (stringify-key (car pair)) out) (cdr pair)))))
    ((listp value)
     (unless (evenp (length value))
       (error 'schema-error :message "extras plist has odd length"))
     (let ((out (make-hash-table :test #'equal)))
       (loop for (k v) on value by #'cddr
             do (setf (gethash (stringify-key k) out) v))
       out))
    (t
     (error 'schema-error
            :message (format nil "extras must be a hash-table, alist, or plist, got ~S"
                             (type-of value))))))

(defun extras-alist (table)
  (let ((acc '()))
    (maphash (lambda (k v) (push (cons k v) acc)) table)
    (nreverse acc)))

(defun schema-extras (object &key (as :hash-table))
  "Leftover fields (Pydantic model_extra). :AS is :HASH-TABLE or :ALIST.
   :ALLOW schemas lazily allocate an empty table. :FORBID/:IGNORE return NIL."
  (unless (slot-exists-p object '%extras)
    (return-from schema-extras nil))
  (let ((raw (if (slot-boundp object '%extras)
                 (slot-value object '%extras)
                 nil)))
    (when (and (null raw) (eq (schema-extra-policy object) :allow))
      (setf raw (make-hash-table :test #'equal)
            (slot-value object '%extras) raw))
    (ecase as
      (:hash-table raw)
      (:alist (and raw (extras-alist raw))))))

(defun (setf schema-extras) (new object)
  (unless (slot-exists-p object '%extras)
    (error 'schema-error :message "object has no extras bag"))
  (setf (slot-value object '%extras)
        (if (null new) nil (extras-table new))))

(defun %known-initargs (class)
  (let ((keys '(:extras :allow-other-keys)))
    (dolist (slot (class-slots (finalize-schema class)) keys)
      (dolist (ia (slot-definition-initargs slot))
        (pushnew ia keys)))))

(defmethod make-instance ((class schema-class) &rest initargs)
  (finalize-schema class)
  (let ((policy (schema-extra-policy class)))
    (if (eq policy :forbid)
        (apply #'call-next-method class initargs)
        (let ((known (%known-initargs class))
              (kept '())
              (bag (make-hash-table :test #'equal))
              (explicit nil)
              (explicit-p nil))
          (loop for (k v) on initargs by #'cddr
                do (cond
                     ((eq k :extras)
                      (setf explicit v explicit-p t))
                     ((eq k :allow-other-keys) nil)
                     ((member k known)
                      (setf kept (list* k v kept)))
                     ((eq policy :allow)
                      (setf (gethash (stringify-key k) bag) v))
                     (t nil)))
          (when (or explicit-p (plusp (hash-table-count bag)))
            (let ((merged (extras-table (if explicit-p explicit nil))))
              (maphash (lambda (k v) (setf (gethash k merged) v)) bag)
              (when (eq policy :allow)
                (setf kept (list* :extras merged kept)))))
          (apply #'call-next-method class kept)))))

(defun schema-slots (schema)
  (class-slots (finalize-schema (schema-of schema))))

(defun schema-slot (schema name)
  (find name (schema-slots schema) :key #'slot-definition-name))

(defun %to-camel (string)
  (let ((parts (uiop:split-string string :separator "-_")))
    (if (null parts)
        string
        (apply #'concatenate 'string
               (first parts)
               (mapcar #'string-capitalize (rest parts))))))

(defun style-key (name style)
  (let ((s (string-downcase (string name))))
    (ecase style
      ((:downcase :kebab) (substitute #\- #\_ s))
      (:snake (substitute #\_ #\- s))
      (:camel (%to-camel s))
      (:preserve (string name)))))

(defun slot-wire-key (slot schema)
  (or (%slot-key slot)
      (style-key (slot-definition-name slot)
                 (schema-key-style-policy schema))))

(defun slot-annotation (slot format &optional (key nil key-p))
  "FORMAT's plist in SLOT's :annotations (an effective or direct slot
definition), or with KEY that plist's value."
  (let ((plist (getf (slot-annotations slot) format)))
    (if key-p (getf plist key) plist)))

(defun schema-annotation (class format &optional (key nil key-p))
  "FORMAT's plist in CLASS's (:annotations …) option, or with KEY its value.
CLASS is a schema-class or its name."
  (let* ((class (if (symbolp class) (find-class class) class))
         (plist (getf (schema-class-annotations class) format)))
    (if key-p (getf plist key) plist)))
