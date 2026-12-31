(in-package #:schema-protocol)

;;; Schema types are Lisp type specifiers plus a small interchange set:
;;;   string integer number real float boolean keyword symbol hash-table t :any :null
;;;   (integer lo hi) (or ...) (member ...) (eql ...) (satisfies pred)
;;;   (vector element-type) (list element-type)
;;;   class-name → nested schema
;;;
;;; `null` is treated as JSON null (:null), not the Lisp NIL type.
;;; JSON false is Lisp NIL and uses BOOLEAN.

(defun %type-head (spec)
  (if (consp spec) (first spec) spec))

(defun %type-args (spec)
  (if (consp spec) (rest spec) nil))

(defun normalize-type-spec (spec)
  "SBCL intersects inherited slot types: (and (member :click) event-kind).
   Prefer the most specific conjunct we understand."
  (if (and (consp spec) (eq (first spec) 'and))
      (let ((parts (rest spec)))
        (or (find-if (lambda (s) (and (consp s) (eq (first s) 'eql))) parts)
            (find-if (lambda (s) (and (consp s) (eq (first s) 'member))) parts)
            (find-if (lambda (s)
                       (or (and (symbolp s) (enum-of s))
                           (and (consp s) (eq (first s) 'enum))))
                     parts)
            spec))
      spec))

(defun type-args (spec)
  "Components of a compound schema type specifier."
  (%type-args (normalize-type-spec spec)))

(defun nested-schema-type-p (spec)
  (let ((name (if (consp spec) nil spec)))
    (and (symbolp name) (schema-name-p name))))

(defun type-kind (spec)
  (let* ((spec (normalize-type-spec spec))
         (head (%type-head spec)))
    (cond
      ((member head '(t :any)) :any)
      ((member head '(:null null)) :null)
      ((eq head 'string) :string)
      ((eq head 'integer) :integer)
      ((eq head 'number) :number)
      ((eq head 'real) :real)
      ((eq head 'float) :float)
      ((eq head 'boolean) :boolean)
      ((eq head 'keyword) :keyword)
      ((eq head 'symbol) :symbol)
      ((eq head 'hash-table) :hash-table)
      ((eq head 'or) :or)
      ((eq head 'member) :member)
      ((eq head 'eql) :eql)
      ((eq head 'vector) :vector)
      ((eq head 'list) :list)
      ((eq head 'sequence) :sequence)
      ((eq head 'satisfies) :satisfies)
      ((eq head 'enum) :enum)
      ((and (symbolp head) (enum-of head)) :enum)
      ((and (symbolp head) (schema-name-p head)) :nested)
      (t :lisp))))

(defun json-null-p (value)
  (eq value :null))

(defun schema-boolean-p (value)
  (or (eq value t) (null value)))

(defun %in-range (value minimum maximum)
  (and (or (null minimum) (>= value minimum))
       (or (null maximum) (<= value maximum))))

(defun %bound-message (what low high)
  "\"WHAT must be >= LOW\", \"<= HIGH\" or \"in [LOW, HIGH]\" (#16)."
  (cond ((and low high) (format nil "~A must be in [~A, ~A]" what low high))
        (low (format nil "~A must be >= ~A" what low))
        (t (format nil "~A must be <= ~A" what high))))

(defun %length-ok (value min-length max-length)
  (let ((n (length value)))
    (and (or (null min-length) (>= n min-length))
         (or (null max-length) (<= n max-length)))))

(defun %valid-email-p (string)
  (let ((at (position #\@ string)))
    (and at
         (plusp at)
         (< at (1- (length string)))
         (position #\. string :start (1+ at)))))

(defun %valid-uri-p (string)
  (let ((colon (position #\: string)))
    (and colon (plusp colon) (< colon (1- (length string))))))

(defun %valid-uuid-p (string)
  (and (= 36 (length string))
       (char= #\- (char string 8))
       (char= #\- (char string 13))
       (char= #\- (char string 18))
       (char= #\- (char string 23))
       (every (lambda (c)
                (or (digit-char-p c 16) (char= c #\-)))
              string)))

(defun %valid-date-time-p (string)
  (and (>= (length string) 19)
       (digit-char-p (char string 0))
       (char= #\- (char string 4))
       (or (find #\T string) (find #\Space string))))

(defun check-format (format value)
  "Whether VALUE is a string in FORMAT. A format not known here is an annotation,
as in JSON Schema: any string has it (#56)."
  (if (null format)
      t
      (and (stringp value)
           (case format
             (:email (%valid-email-p value))
             (:uri (%valid-uri-p value))
             (:uuid (%valid-uuid-p value))
             ((:date-time :datetime) (%valid-date-time-p value))
             (t t)))))

(defun check-pattern (pattern value)
  (cond
    ((null pattern) t)
    ((functionp pattern) (not (null (funcall pattern value))))
    ((and (symbolp pattern) (fboundp pattern))
     (not (null (funcall pattern value))))
    (t (error 'schema-error
              :message (format nil ":pattern must be a function designator, got ~S" pattern)))))

(defun check-constraints (slot value &key (lengths t))
  "Messages for SLOT constraints VALUE breaks. LENGTHS NIL skips :MIN-LENGTH / :MAX-LENGTH
   (they belong to the container of a sequence field, not its elements)."
  (let ((issues '()))
    (flet ((fail (msg)
             (push msg issues)))
      (when (stringp value)
        (unless (or (not lengths) (%length-ok value (slot-min-length slot) (slot-max-length slot)))
          (fail (%bound-message "string length"
                                (slot-min-length slot) (slot-max-length slot))))
        (unless (check-format (slot-format slot) value)
          (fail (format nil "failed format ~S" (slot-format slot))))
        (unless (check-pattern (slot-pattern slot) value)
          (fail "failed pattern")))
      (when (and lengths (or (vectorp value) (listp value)))
        (unless (stringp value)
          (unless (%length-ok value (slot-min-length slot) (slot-max-length slot))
            (fail (%bound-message "sequence length"
                                  (slot-min-length slot) (slot-max-length slot))))))
      (when (realp value)
        (unless (%in-range value (slot-minimum slot) (slot-maximum slot))
          (fail (%bound-message "number" (slot-minimum slot) (slot-maximum slot)))))
      (nreverse issues))))

(defun lisp-type-for (spec)
  "Best-effort CL type for TYPEP of non-nested scalars."
  (let* ((spec (normalize-type-spec spec))
         (kind (type-kind spec)))
    (case kind
      (:any t)
      (:null '(eql :null))
      (:string 'string)
      (:integer 'integer)
      (:number 'number)
      (:real 'real)
      (:float 'float)
      (:boolean t) ; checked separately
      (:keyword 'keyword)
      (:symbol 'symbol)
      (:hash-table 'hash-table)
      (:member spec)
      (:enum 'keyword)
      (:eql spec)
      (:satisfies spec)
      (:lisp spec)
      (t t))))

(defun schema-typep (value spec)
  (let* ((spec (normalize-type-spec spec))
         (kind (type-kind spec)))
    (ecase kind
      (:any t)
      (:null (json-null-p value))
      (:string (stringp value))
      (:integer (and (integerp value) (or (atom spec) (typep value spec))))
      (:number (and (numberp value) (or (atom spec) (typep value spec))))
      (:real (and (realp value) (or (atom spec) (typep value spec))))
      (:float (and (floatp value) (or (atom spec) (typep value spec))))
      (:boolean (schema-boolean-p value))
      (:keyword (keywordp value))
      (:symbol (symbolp value))
      (:hash-table (hash-table-p value))
      (:member (nth-value 1 (member-canonical spec value)))
      (:enum (not (null (enum-canonical spec value))))
      (:eql (or (typep value spec)
                (tag-matches-p (second spec) value)))
      (:satisfies (typep value spec))
      (:lisp (typep value spec))
      (:or (some (lambda (s) (schema-typep value s)) (%type-args spec)))
      (:vector (and (vectorp value) (not (stringp value))))
      (:list (listp value))
      (:sequence (typep value 'sequence))
      (:nested (or (json-null-p value)
                   (typep value spec)
                   (hash-table-p value)
                   (and (listp value) (or (null value) (consp (first value)) (keywordp (first value)))))))))

;;; Coercion of outside text (#26): never the Lisp reader, never INTERN.
;;; Numbers are ASCII decimal (JSON style, plus a leading + and bare . forms),
;;; independent of *READ-BASE* and *READ-DEFAULT-FLOAT-FORMAT*.

(defconstant +max-number-text-length+ 4300
  "Longest number text :COERCE accepts (Python's int() digit limit).")

(defun %ascii-digits-p (string start end)
  (and (< start end)
       (loop for i from start below end
             always (char<= #\0 (char string i) #\9))))

(defun %parse-integer-text (string)
  "[+-]digits → integer, or NIL."
  (let* ((n (length string))
         (start (if (and (plusp n) (find (char string 0) "+-")) 1 0)))
    (when (and (<= n +max-number-text-length+)
               (%ascii-digits-p string start n))
      (let ((v (parse-integer string :start start :radix 10)))
        (if (char= (char string 0) #\-) (- v) v)))))

(defun %rational-to-double (r)
  "Positive rational R below double range → the nearest double-float, ties to even."
  ;; Not COERCE: ABCL 1.9.3 Ratio.doubleValue is often 1 ulp off and gives
  ;; 0 for most subnormals (#50). Round once to an integer of 53 bits
  ;; (fewer for subnormals: units of 2^-1074), then scale exactly.
  (let* ((n (numerator r))
         (d (denominator r))
         ;; 2^(e-1) < R < 2^(e+1), so R * 2^(53-e) is in (2^52, 2^54).
         (shift (- 53 (- (integer-length n) (integer-length d)))))
    (flet ((scaled (s)
             ;; R * 2^S as integers (numerator, denominator).
             (if (minusp s)
                 (values n (ash d (- s)))
                 (values (ash n s) d))))
      (multiple-value-bind (num den) (scaled shift)
        (when (>= num (ash den 53))
          (decf shift)))
      (setf shift (min shift 1074))
      (multiple-value-bind (num den) (scaled shift)
        (scale-float (float (round num den) 1d0) (- shift))))))

(defun %parse-decimal-text (string &key float)
  "[+-]digits[.digits][(e|E)[+-]digits] → number, or NIL.
No point and no exponent gives an integer (FLOAT true: a double-float),
anything else a correctly rounded double-float. NIL beyond double range."
  (let ((n (length string)))
    (when (or (zerop n) (> n +max-number-text-length+))
      (return-from %parse-decimal-text nil))
    (flet ((digits-end (from)
             (or (position-if-not (lambda (c) (char<= #\0 c #\9)) string :start from) n)))
      (let* ((negative (char= (char string 0) #\-))
             (int-start (if (find (char string 0) "+-") 1 0))
             (int-end (digits-end int-start))
             (point (and (< int-end n) (char= (char string int-end) #\.)))
             (frac-start (if point (1+ int-end) int-end))
             (frac-end (if point (digits-end frac-start) frac-start))
             (exp-mark (and (< frac-end n) (char-equal (char string frac-end) #\e)))
             (exp-start (if exp-mark (1+ frac-end) frac-end))
             (exp-digits (if (and exp-mark (< exp-start n) (find (char string exp-start) "+-"))
                             (1+ exp-start)
                             exp-start))
             (exp-end (if exp-mark (digits-end exp-digits) exp-start)))
        (unless (and (= exp-end n)
                     (plusp (+ (- int-end int-start) (- frac-end frac-start)))
                     (or (not exp-mark) (< exp-digits exp-end)))
          (return-from %parse-decimal-text nil))
        (let* ((mantissa (+ (if (< int-start int-end)
                                (* (parse-integer string :start int-start :end int-end :radix 10)
                                   (expt 10 (- frac-end frac-start)))
                                0)
                            (if (< frac-start frac-end)
                                (parse-integer string :start frac-start :end frac-end :radix 10)
                                0)))
               (exponent (if exp-mark
                             (* (if (char= (char string exp-start) #\-) -1 1)
                                (parse-integer string :start exp-digits :end exp-end :radix 10))
                             0))
               (scale (- exponent (- frac-end frac-start))))
          (flet ((signed (v) (if negative (- v) v)))
            (cond
              ((and (not point) (not exp-mark) (not float))
               (signed mantissa))
              ((zerop mantissa) (signed 0d0))
              (t
               ;; Order of magnitude: digits of MANTISSA + SCALE - 1.
               (let ((order (+ (length (format nil "~D" mantissa)) scale -1)))
                 (cond
                   ((> order 308) nil)
                   ((< order -343) (signed 0d0))
                   (t
                    (let ((r (* mantissa (expt 10 scale))))
                      (if
                       ;; Past MAX + half an ulp (2^970) rounds to infinity.
                       (>= r (+ (rational most-positive-double-float) (expt 2 970)))
                          nil
                          (signed (%rational-to-double r)))))))))))))))

(defun coerce-scalar (spec value)
  "Return (values new-value t) or (values value nil)."
  (let* ((spec (normalize-type-spec spec))
         (kind (type-kind spec)))
    (cond
      ((schema-typep value spec) (values value t))
      ((eq kind :integer)
       (cond
         ((stringp value)
          (let ((n (%parse-integer-text value)))
            (if n (values n t) (values value nil))))
         ((and (realp value) (= value (truncate value)))
          (values (truncate value) t))
         (t (values value nil))))
      ((member kind '(:number :real :float))
       (let ((n (and (stringp value)
                     (%parse-decimal-text value :float (eq kind :float)))))
         (if n (values n t) (values value nil))))
      ((eq kind :string)
       (cond
         ((symbolp value) (values (string-downcase (symbol-name value)) t))
         ((numberp value) (values (princ-to-string value) t))
         (t (values value nil))))
      ((eq kind :boolean)
       (cond
         ((stringp value)
          (let ((x (string-downcase value)))
            (cond
              ((member x '("true" "1" "yes" "on") :test #'string=) (values t t))
              ((member x '("false" "0" "no" "off") :test #'string=) (values nil t))
              (t (values value nil)))))
         ((integerp value) (values (not (zerop value)) t))
         (t (values value nil))))
      ((eq kind :keyword)
       (cond
         ((stringp value)
          ;; Only keywords that already exist: outside text never interns.
          (multiple-value-bind (kw status) (find-symbol (string-upcase value) :keyword)
            (if status (values kw t) (values value nil))))
         ((and (symbolp value) (not (keywordp value)))
          (values (intern (symbol-name value) :keyword) t))
         (t (values value nil))))
      ((eq kind :member)
       (multiple-value-bind (canon found) (member-canonical spec value)
         (if found (values canon t) (values value nil))))
      ((eq kind :enum)
       (let ((canon (enum-canonical spec value)))
         (if canon (values canon t) (values value nil))))
      ((eq kind :eql)
       (if (tag-matches-p (second spec) value)
           (values (second spec) t)
           (values value nil)))
      ((eq kind :vector)
       (if (listp value)
           (values (coerce value 'vector) t)
           (values value nil)))
      ((eq kind :list)
       (if (and (vectorp value) (not (stringp value)))
           (values (coerce value 'list) t)
           (values value nil)))
      (t (values value nil)))))

(defun member-canonical (spec value)
  "VALUE → the matching MEMBER element and T, or NIL and NIL. An equal element
   first, then the one TAG-MATCHES-P takes: keywords accept any-case names."
  (let* ((members (type-args spec))
         (found (or (member value members :test #'equal)
                    (member value members :test (lambda (v m) (tag-matches-p m v))))))
    (values (first found) (and found t))))

(defun tag-matches-p (expected got)
  "True when GOT names EXPECTED. Equal values match, and a symbol matches a symbol
   or string with its name in any case. Two strings match only when equal; NIL, T
   and :NULL are false, true and null, not names (#65)."
  (flet ((name-p (x) (and (symbolp x) (not (member x '(nil t :null))))))
    (or (equal expected got)
        (and (or (name-p expected) (name-p got))
             (or (name-p expected) (stringp expected))
             (or (name-p got) (stringp got))
             (string-equal expected got)))))

(defun sequence-element-type (spec slot)
  (or (and slot (slot-element-type slot))
      (let ((args (%type-args spec)))
        (when args (first args)))))

(defun %lisp-type-known-p (spec)
  "True when SPEC is a valid Lisp type specifier."
  #+sbcl (sb-ext:valid-type-specifier-p spec)
  #+ccl (and (ccl:type-specifier-p spec) t)
  #+abcl
  ;; TYPEP does not signal on an unknown type here (#46). SYS:NORMALIZE-TYPE
  ;; (exported) expands DEFTYPEs: known when the head left is a CL type or a class.
  (handler-case
      (let* ((n (sys:normalize-type spec))
             (head (if (consp n) (first n) n)))
        (and (symbolp head)
             (or (eq (symbol-package head) (find-package '#:common-lisp))
                 (find-class head nil))
             t))
    (error () nil))
  #-(or sbcl ccl abcl)
  ;; Probe: may misjudge a DEFTYPE whose SATISFIES predicate errors on NIL.
  (handler-case (progn (typep nil spec) t)
    (error () nil)))

(defun ensure-known-type (spec)
  "Signal SCHEMA-UNKNOWN-TYPE unless SPEC names a schema type.
   Walks OR alternatives and sequence element types."
  (let* ((norm (normalize-type-spec spec))
         (kind (type-kind norm)))
    (case kind
      (:or (mapc #'ensure-known-type (%type-args norm)))
      ((:vector :list :sequence)
       (let ((elt (first (%type-args norm))))
         (when (and elt (not (eq elt '*)))
           (ensure-known-type elt))))
      ((:lisp :integer :number :real :float)
       (unless (%lisp-type-known-p norm)
         (error 'schema-unknown-type :spec spec))))
    spec))
