(defpackage #:schema-protocol
  (:use #:cl)
  (:nicknames #:stack-schema)
  (:import-from #:closer-mop
                #:class-slots
                #:class-direct-subclasses
                #:class-direct-superclasses
                #:class-direct-slots
                #:slot-definition-name
                #:slot-definition-type
                #:slot-definition-initargs
                #:slot-definition-initform
                #:slot-definition-initfunction
                #:class-finalized-p
                #:finalize-inheritance
                #:validate-superclass
                #:direct-slot-definition-class
                #:effective-slot-definition-class
                #:compute-effective-slot-definition
                #:standard-direct-slot-definition
                #:standard-effective-slot-definition)
  (:export
   ;; metaclass / objects
   #:schema-class
   #:schema-object
   #:schema-class-p
   #:schema-class-extra
   #:schema-extra-policy
   #:schema-class-key-style
   #:schema-key-style-policy
   #:schema-nil-is-absent-p
   #:schema-class-computes
   #:schema-class-tag
   #:schema-class-variants
   #:schema-class-annotations
   #:schema-annotation
   #:schema-tag
   #:schema-variants
   #:schema-variant
   #:variant-tag-values
   #:schema-extras
   #:schema-of
   #:find-schema
   #:list-schemas
   #:schema-slots
   #:schema-slot
   #:finalize-schema
   #:type-kind
   #:type-args
   #:normalize-type-spec
   #:sequence-element-type
   #:nested-schema-type-p
   #:slot-is-required-p
   #:style-key
   #:slot-required-p
   #:slot-optional-p
   #:slot-wire-p
   #:slot-annotations
   #:slot-annotation
   #:slot-dump-p
   #:slot-wire-key
   #:slot-aliases
   #:slot-format
   #:slot-pattern
   #:slot-min-length
   #:slot-max-length
   #:slot-minimum
   #:slot-maximum
   #:slot-description
   #:slot-element-type

   ;; definition
   #:defschema
   #:defenum
   #:find-enum
   #:register-enum
   #:schema-enum
   #:schema-enum-p
   #:enum-of
   #:enum-members
   #:enum-canonical
   #:enum-number
   #:proto-enum-alias
   #:member-canonical
   #:tag-matches-p

   ;; protocol
   #:validate
   #:validp
   #:parse
   #:dump
   #:*schema-format*
   #:*schema-backend*
   #:*schema-formats*
   #:schema-format-backend
   #:register-schema-format
   #:find-schema-backend
   #:backend-emit-schema
   #:backend-parse-schema
   #:emit-schema
   #:parse-schema
   #:json-schema
   #:xsd-schema
   #:arrow-schema
   #:avro-schema
   #:validate-object
   #:validate-field
   #:coerce-field
   #:schema-issue
   #:schema-fail

   ;; conditions
   #:schema-error
   #:schema-error-message
   #:schema-validation-error
   #:schema-validation-error-issues
   #:schema-unknown
   #:schema-unknown-name
   #:schema-unknown-format
   #:schema-unknown-format-format
   #:schema-issue-path
   #:schema-issue-message
   #:schema-issue-value
   #:schema-issue-slot
   #:make-schema-issue
   #:dump-field
   #:validate-value
   #:value-valid-p
   #:schema-unknown-type
   #:schema-unknown-type-spec))

(in-package #:schema-protocol)
