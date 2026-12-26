(in-package #:schema-protocol)

;;; (defschema user (person)
;;;   "Interchange user."
;;;   (name string :min-length 1)
;;;   (age (integer 0) :default 0 :optional t)
;;;   (email string :format :email :optional t)
;;;   (address address)
;;;   (tags (vector string))
;;;   (:compute display-name (self)
;;;     (format nil "~A (~A)" (name self) (age self)))
;;;   (:validate (self)
;;;     (unless (plusp (age self))
;;;       (schema-issue 'age "age must be positive")))
;;;   (:validate-field email (value)
;;;     (unless (find #\@ value) (schema-issue 'email "need @"))
;;;     value)
;;;   (:extra :forbid)
;;;   (:key-style :kebab))

(defun %parse-defschema-body (body)
  (let ((doc nil)
        (slots '())
        (options '()))
    (dolist (form body)
      (cond
        ((stringp form)
         (setf doc form))
        ((and (consp form) (keywordp (first form)))
         (push form options))
        ((consp form)
         (push form slots))
        (t
         (error 'schema-error
                :message (format nil "defschema: bad form ~S" form)))))
    (values doc (nreverse slots) (nreverse options))))

(defun %slot-initarg (name)
  (intern (symbol-name name) :keyword))

(defun %expand-slot (form &optional (accessors t) (who "defschema"))
  "FORM as a DEFCLASS slot spec. ACCESSORS NIL: no default accessor; an
explicit :ACCESSOR NAME still counts, :ACCESSOR NIL never defines one."
  (unless (and (consp form) (consp (rest form)))
    (error 'schema-error :message (format nil "~A: bad slot form ~S" who form)))
  (destructuring-bind (name type &rest keys) form
    (unless (symbolp name)
      (error 'schema-error :message (format nil "~A: slot name must be a symbol, got ~S" who name)))
    (let* ((accessor (getf keys :accessor (and accessors name)))
           (initarg (getf keys :initarg (%slot-initarg name)))
           (has-default (not (eq (getf keys :default '%missing) '%missing)))
           (default (getf keys :default))
           (has-initform (not (eq (getf keys :initform '%missing) '%missing)))
           (required (getf keys :required))
           (optional (getf keys :optional))
           (filtered (copy-list keys)))
      (dolist (k '(:accessor :initarg :default))
        (remf filtered k))
      (when (and required optional)
        (error 'schema-error
               :message (format nil "~A: ~S is both :required and :optional" who name)))
      (when (and has-default (not optional) (not required))
        (setf optional t
              filtered (list* :optional t filtered)))
      ;; :SCHEMA-TYPE, not :TYPE: CCL warns at expansion about a :TYPE that is
      ;; no CL type, such as (list string) (#53).
      `(,name :schema-type ,type
        :initarg ,initarg
        ,@(when accessor `(:accessor ,accessor))
        ,@(cond
            (has-initform nil)
            (has-default `(:initform ',default)))
        ,@filtered))))

(defun %specialize-lambda-list (lambda-list class-name)
  (cond
    ((null lambda-list)
     `((,(gensym "SELF") ,class-name)))
    ((member (first lambda-list) '(&optional &key &rest &aux))
     (error 'schema-error :message "defschema :compute needs a required parameter"))
    ((and (consp (first lambda-list)) (symbolp (first (first lambda-list))))
     lambda-list)
    ((symbolp (first lambda-list))
     (cons `(,(first lambda-list) ,class-name) (rest lambda-list)))
    (t
     (error 'schema-error
            :message (format nil "bad :compute lambda-list ~S" lambda-list)))))

(defun %ensure-schema-supers (supers)
  (if (or (null supers)
          (not (some (lambda (s)
                       (let ((c (find-class s nil)))
                         (and c (schema-class-p c))))
                     supers)))
      (append supers '(schema-object))
      supers))

(defun %initfunction (form)
  ;; Null lexical environment, as DEFCLASS gives an initform.
  (if (constantp form)
      (constantly (eval form))
      (lambda () (eval form))))

(defun %canonical-slot (spec)
  "A DEFCLASS slot spec from %EXPAND-SLOT as a canonical direct-slot plist."
  (destructuring-bind (name &rest plist) spec
    (let ((initargs '())
          (initform-p nil)
          (initform nil)
          (other '()))
      (loop for (key value) on plist by #'cddr
            do (case key
                 (:initarg (push value initargs))
                 (:initform (unless initform-p
                              (setf initform-p t
                                    initform value)))
                 (t (push key other)
                    (push value other))))
      (append (list :name name)
              (when initargs
                (list :initargs (nreverse initargs)))
              (when initform-p
                (list :initform initform
                      :initfunction (%initfunction initform)))
              (nreverse other)))))

(defun %make-schema-slot (form)
  (when (and (consp form) (consp (rest form)))
    (loop for key in '(:accessor :reader :writer)
          unless (eq (getf (cddr form) key '%missing) '%missing)
            do (error 'schema-error
                      :message (format nil "make-schema: ~S defines no functions; ~S in ~S"
                                       (first form) key form))))
  (%canonical-slot (%expand-slot form nil "make-schema")))

(defun make-schema (name slots &key superclasses documentation extra key-style tag annotations (nil-is-absent nil nil-is-absent-p))
  "Define a schema class at run time and return it. Defines no functions.
SLOTS: DEFSCHEMA slot forms (slot-name type &rest slot-options), checked as
there; :ACCESSOR (or :READER / :WRITER) signals SCHEMA-ERROR.
NAME a symbol: defines or redefines the class NAME, as DEFSCHEMA with
(:ACCESSORS NIL) would. NAME NIL: an anonymous class, not registered;
PARSE / VALIDATE / DUMP take the class object.
SUPERCLASSES: class names; SCHEMA-OBJECT is added as in DEFSCHEMA.
EXTRA, KEY-STYLE, TAG, ANNOTATIONS, NIL-IS-ABSENT: the DEFSCHEMA class
options' values (:TAG 'kind or '(kind variant ...); :ANNOTATIONS
'(:format plist ...); :NIL-IS-ABSENT T or NIL).
As in DEFSCHEMA, an option left out keeps its value on redefinition."
  (check-type name symbol)
  (let* ((direct-slots (mapcar #'%make-schema-slot slots))
         (supers (mapcar (lambda (s)
                           (or (find-class s nil)
                               (error 'schema-error
                                      :message (format nil "make-schema: superclass ~S is not a class" s))))
                         (%ensure-schema-supers superclasses)))
         (existing (and name (find-class name nil))))
    (when (and existing (not (schema-class-p existing)))
      (error 'schema-error
             :message (format nil "make-schema: ~S names a class that is not a schema" name)))
    (let* ((initargs (list* :direct-superclasses supers
                            :direct-slots direct-slots
                            :documentation documentation
                            (append (when extra (list :extra extra))
                                    (when key-style (list :key-style key-style))
                                    (when tag (list :tag tag))
                                    (when annotations (list :annotations annotations))
                                    (when nil-is-absent-p (list :nil-is-absent nil-is-absent)))))
           (class (if name
                      (apply #'ensure-class name :metaclass 'schema-class initargs)
                      (apply #'make-instance 'schema-class :name nil initargs))))
      (setf (schema-class-computes class) '())
      class)))

(defmacro defschema (name direct-superclasses &body body)
  "Define a CLOS interchange schema (metaclass SCHEMA-CLASS).

Slot forms: (name type &key required optional default initform initarg accessor
                           key aliases format pattern min-length max-length
                           minimum maximum description dump wire)
TYPE is a Lisp type specifier or nested schema class name. A type not known
at definition signals SCHEMA-TYPE-WARNING (a style warning).
:ACCESSOR NIL defines no accessor for that slot.
Options:
  (:accessors t|nil)                — NIL: no default accessors (an explicit
                                      :ACCESSOR NAME still counts); default T
  (:extra :forbid|:ignore|:allow)  — inherited; leftover keys in SCHEMA-EXTRAS (:allow)
  (:key-style :downcase|:kebab|:snake|:camel|:preserve) — inherited; default :downcase
  (:nil-is-absent t|nil)           — inherited; default nil. When t, NIL in an :optional
                                     slot is absent: DUMP omits it, VALIDATE skips it,
                                     PARSE of a NIL (false) field stores NIL
  (:tag slot-name &optional variant*) — discriminator; subclasses (or VARIANT*)
  (:annotations format plist …)       — format-specific class facts (not inherited)
Slot option :annotations (format plist …) carries format-specific slot facts.
  (:compute name lambda-list . body)
  (:validate (self) . body)           — VALIDATE-OBJECT :after
  (:validate-field slot (value) . body)"
  (multiple-value-bind (doc slots options)
      (%parse-defschema-body body)
    (let ((clos-slots (let ((option (assoc :accessors options)))
                        (mapcar (lambda (slot)
                                  (%expand-slot slot (if option (second option) t)))
                                slots)))
          (extra nil)
          (key-style nil)
          (nil-is-absent nil)
          (tag nil)
          (annotations nil)
          (computes '())
          (compute-forms '())
          (validate-forms '())
          (supers (%ensure-schema-supers direct-superclasses)))
      (dolist (opt options)
        (ecase (first opt)
          (:accessors nil)
          (:extra (setf extra (second opt)))
          (:key-style (setf key-style (second opt)))
          (:nil-is-absent
           (unless (and (consp (rest opt))
                        (null (cddr opt))
                        (member (second opt) '(t nil)))
             (error 'schema-error
                    :message (format nil "~S: (:nil-is-absent t) or (:nil-is-absent nil) expected, got ~S"
                                     name opt)))
           (setf nil-is-absent (rest opt)))
          (:tag (setf tag (rest opt)))
          (:annotations (setf annotations (rest opt)))
          (:compute
           (destructuring-bind (cname lambda-list &body cbody) (rest opt)
             (push cname computes)
             (push `(defmethod ,cname ,(%specialize-lambda-list lambda-list name)
                      ,@cbody)
                   compute-forms)))
          (:validate
           (destructuring-bind (lambda-list &body vbody) (rest opt)
             (push `(defmethod validate-object :after
                      ,(%specialize-lambda-list lambda-list name)
                      ,@vbody)
                   validate-forms)))
          (:validate-field
           (destructuring-bind (slot-name lambda-list &body fbody) (rest opt)
             (push `(defmethod validate-field ((schema (eql ',name))
                                               (slot (eql ',slot-name))
                                               ,@(if (and (consp lambda-list)
                                                          (eq (first lambda-list) 'value)
                                                          (null (rest lambda-list)))
                                                     '(value)
                                                     lambda-list))
                      ,@fbody)
                   validate-forms)))))
      `(progn
         (defclass ,name ,supers
           ,clos-slots
           (:metaclass schema-class)
           ,@(when extra `((:extra ,extra)))
           ,@(when key-style `((:key-style ,key-style)))
           ,@(when nil-is-absent `((:nil-is-absent ,@nil-is-absent)))
           ,@(when tag `((:tag ,@tag)))
           ,@(when annotations `((:annotations ,@annotations)))
           ,@(when doc `((:documentation ,doc))))
         (setf (schema-class-computes (find-class ',name))
               ',(nreverse computes))
         ,@(nreverse compute-forms)
         ,@(nreverse validate-forms)
         (find-class ',name)))))
