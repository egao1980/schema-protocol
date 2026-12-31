# schema-protocol

CLOS **interchange schema** protocol for [cl-stack](https://github.com/egao1980/cl-stack) — models, validation, nested schemas, computed fields.

JSON Schema parse/emit lives in [`schema-protocol-json`](https://github.com/egao1980/schema-protocol-json) (`stack-schema-json`). XSD is [`schema-protocol-xsd`](https://github.com/egao1980/schema-protocol-xsd) (`stack-schema-xsd`).

| System | Role | OCI |
|--------|------|-----|
| `schema-protocol` (`stack-schema`) | Metaclass + `defschema` + parse/validate/dump | **0.10.3** |

Wire codecs stay in [`serdes-protocol`](https://github.com/egao1980/serdes-protocol) / [`json-protocol`](https://github.com/egao1980/json-protocol). This package owns **shape + constraints**, not bytes.

**Not** [`sql-orm`](https://github.com/egao1980/sql-orm) `defmodel` (persistence). Use `defschema` for API / config / RPC payloads.

```lisp
(asdf:load-system "schema-protocol")

(stack-schema:defschema address ()
  (city string)
  (country string :default "GB"))

(stack-schema:defschema user ()
  "API user."
  (name string :min-length 1)
  (age (integer 0) :optional t)
  (email string :format :email :optional t)
  (address address)
  (tags (vector string))
  (:compute display-name (self)
    (format nil "~A" (slot-value self 'name)))
  (:extra :forbid))

(let ((u (stack-schema:parse 'user '(:name "Ada"
                                     :address (:city "London")
                                     :tags #("lisp" "clos")))))
  (stack-schema:dump u))
```

Discriminated unions are CLOS subclasses plus a `:tag` slot. Enums carry proto-style aliases (name / `TYPE_MEMBER` / number / `allow_alias`).

```lisp
(stack-schema:defenum color
  (:red 1)
  (:blue 2)
  (:azure 2))                       ; proto allow_alias — 2 stays :blue

(stack-schema:defschema shape ()
  (kind color)
  (:tag kind))

(stack-schema:defschema circ (shape)
  (kind (eql :red) :default :red)
  (r number))

(stack-schema:parse 'shape '(:kind "COLOR_RED" :r 1.5))  ; => circ
```

## Prior art — take / leave

Pydantic is the *feature checklist* (nested models, validators, computed fields, JSON Schema). It is **not** the API.

| Source | Take | Leave |
|--------|------|-------|
| **CLOS / MOP** | `schema-class` metaclass; slot options; GF hooks; `validate-object :after` | God `BaseModel` |
| **CL type specifiers** | `string`, `(integer 0 120)`, `(or :null string)`, `(member :a :b)`, `(vector user)` | Python `Annotated[]` / `Field()` |
| **sql-orm `defmodel`** | defclass-shaped `defschema`, `:compute` as methods | Tables / PK / relations |
| **sanity-clause** | Metaclass + Lisp `:type`; load from alist | Parallel `integer-field` zoo; JSON-library coupling |
| **json-mop / json-clos** | Slot metadata; extras bag | Hard yason; `:json-key` as the model |
| **fisxoj/json-schema** | — | Validator for foreign docs. See `schema-protocol-json` |
| **Pydantic** | Nested / computed / extra policy / `loc` paths | Implicit coercion default; `model_validate`; decorators; `model_config` |
| **cl-stack-config** | Env/TOML settings | Typed interchange models (this package) |

**JSON null** is `:null` (same as `json-protocol`). Lisp `nil` is JSON **false** (`boolean`). Do not write CL `null` and expect “missing key”.

**Coercion is opt-in** (`:coerce t`) plus `coerce-field` methods. Restarts: `use-value`, `skip-field`, `use-default` around each field.

**Field restarts (0.8.0, #43):** `parse` signals `schema-field-invalid` (a plain condition, not an error; reader `schema-field-invalid-issue`) for each field issue: type mismatch, constraint, missing required field. The field's restarts are active then. Taking one drops that field's issues; declining collects them into the `schema-validation-error` raised after all fields, as before. Alternatives of an `(or …)` type do not signal.

```lisp
(stack-schema:defschema person ()
  (name string)
  (age integer :optional t))

(handler-bind ((stack-schema:schema-field-invalid
                 (lambda (c) (declare (ignore c)) (invoke-restart 'stack-schema:skip-field))))
  (stack-schema:parse 'person '(:name "Ada" :age "old")))   ; age left unset
```

Coerced strings never go through the Lisp reader or `intern`:
- `integer`: `[+-]digits` (ASCII, at most 4300 characters).
- `number` / `real` / `float`: ASCII decimal, `[+-]digits[.digits][e[+-]digits]` (also `.5`, `5.`). No point and no exponent → integer (`float` → double); otherwise a correctly rounded `double-float`, whatever `*read-default-float-format*` says. Past the double range → rejected; below it → `0d0`.
- `keyword` (and keyword tags): only keywords that already exist (`find-symbol`); an unknown word is rejected.

**Pattern** is a function designator, not a regex string.

**Sequence fields:** `:min-length` / `:max-length` bound the container (JSON Schema `minItems` / `maxItems`). `:pattern`, `:format`, `:minimum` / `:maximum` apply to each element.

**Instances:** `validate` / `validp` / `parse` accept an instance only if it is of the requested schema class or a subclass.

**Field hook on sequences (0.9.0, #41):** `parse` calls `(validate-field schema-name slot-name value)` once per field. For a `list`, `vector` or `sequence` slot (with or without an element type) VALUE is the whole parsed container the slot will hold, after its elements: `()` included, never a single element. No call when the field already has an issue (wrong container, length constraint, an element). Elements that are schema instances keep their own fields' hooks. `schema-fail` in the hook reports at the field's path, under the field's restarts. Breaking: methods that expected one element per call now get the container.

**Checks of the named class (0.10.0, #58):** `validate-object` sees the object only. For a tagged union that is an instance of the variant, so a check that belongs to the union cannot live there: it would also run for a variant parsed on its own. `parse` and `validate` therefore call `(validate-object-as schema object)` once per object, right after `validate-object`. SCHEMA is the class object the caller named, or the one of the slot / element type for a nested value: the union for a value parsed as the union, the variant for a variant parsed on its own. Only the named class is passed, not unions in between. Report with `schema-issue`; the value is ignored; the default does nothing.

```lisp
(defmethod stack-schema:validate-object-as :after
    ((schema (eql (find-class 'shape))) object)
  (when (and (typep object 'circ) (minusp (slot-value object 'r)))
    (stack-schema:schema-issue 'r "a shape has no negative radius")))
```

A second generic and not a second argument of `validate-object`: another lambda list breaks every method that exists. SCHEMA is the class and not its name, as in `validate-field`, because an anonymous class (`make-schema nil`) has no name.

**One value, no schema (0.6.0, #31):** `(validate-value type value &key coerce min-length max-length minimum maximum pattern format)` checks VALUE as a slot of TYPE with those options would: same checks, coercion and messages. It returns the parsed value (an instance for a schema type) or signals `schema-validation-error`; issue paths are relative to the value (`nil`, `(1)`, `("x")`) and the slot is `nil` outside a nested schema. A `use-value` restart returns its value unchecked. `value-valid-p` (same arguments) answers `t` / `nil`. A TYPE that names no type signals `schema-unknown-type` (a `schema-error`). No schema class is made and no `validate-field` hook runs for the value itself.

**`t` slots:** `dump` passes conses through with their shape, so an alist or dotted pair reaches the JSON layer as is (0.3.7).

**Extras** (`:extra :allow`, inherited): leftover keys live in `schema-extras` as an equal hash-table (or `:as :alist`). Same bag is merged back on `dump`; with `:as :plist` an extras key that has no keyword yet stays a string key (outside input never interns, 0.3.6). `:ignore` drops them; `:forbid` (default) errors. `make-instance` leftover initargs go in the bag. Slot `:aliases` are consumed and never leak into extras.

**`:key-style`** (`:downcase` default, also `:kebab` `:snake` `:camel` `:preserve`) is inherited the same way as `:extra`. A child that omits `:key-style` uses the parent policy (`schema-key-style-policy`). Explicit child `:key-style` still wins.

**`(:nil-is-absent t)`** (0.5.0, #35; default off, inherited like `:extra`): Lisp `nil` in an `:optional` slot (or a slot with a `:default`) counts as absent. `dump` leaves the key out (`:hash-table`, `:plist`, `:alist`, `:format`); `validate` / `validp` do not type-check or constrain it, as for an unbound optional slot; `parse` of a field holding `nil` (JSON `false`) stores `nil` in the slot, and `dump` then omits it. A child that omits the option takes the parent's (`schema-nil-is-absent-p`); an explicit `(:nil-is-absent nil)` turns it off for that class and its children. Notes:
- An `:optional` boolean holding `nil` is omitted too: with the option on, false reads as absent.
- `()` is `nil`, so an optional list slot holding the empty list is omitted (`dump-field` is not called), where the option off writes `#()`. Store `#()` to write `[]`.
- JSON null (`:null`) is a value: still written and validated.
- Required slots are unchanged: `nil` there is written by `dump` and type-checked by `validate`.

**Accessors (0.7.0, #32):** `(:accessors nil)` in `defschema` defines no default accessors; an explicit `:accessor name` still counts. Slot option `:accessor nil` drops one accessor. A slot without an accessor may be named by a locked symbol (`cl:count`).

**Run-time schemas (0.7.0, #32):** `(make-schema name slots &key superclasses documentation extra key-style tag annotations nil-is-absent)` takes `defschema` slot forms and returns the class; it defines no functions (`:accessor` signals `schema-error`). NAME NIL makes an anonymous class, not in `list-schemas`; pass the class object to `parse` / `dump`. `(remove-schema name)` drops a registered schema and its `find-class` name, `T` or `NIL`; old instances keep working. `(remove-schema 'schema-object)` signals `schema-error` (0.8.0, #47).

**Type check (0.7.0, #32):** a slot type not known at definition (`defschema`, `defclass … (:metaclass schema-class)`, `make-schema`) signals `schema-type-warning`, a `style-warning` (readers `-schema`, `-slot`, `-type`), once per slot. Forward references stay legal: the class works once the type exists. A handler keeps the definition with `muffle-warning`. SBCL, CCL and ABCL (0.8.0, #46) detect unknown types; other Lisps probe with `typep`.

## Protocol

```lisp
(defgeneric schema-of (designator))
(defgeneric validate (schema value &key coerce extra format))
(defun validate-value (type value &key coerce min-length max-length minimum maximum pattern format))
(defun value-valid-p (type value &key …))       ; same keys
(defgeneric parse (schema source &key coerce extra format))
(defgeneric dump (object &key as include-computed format))
(defun emit-schema (schema &key format …))     ; JSON Schema / XSD / Arrow / Avro
(defun parse-schema (source &key format …))    ; document → schema-class
(defgeneric json-schema (schema &key draft))   ; (emit-schema schema :format :json)
(defgeneric xsd-schema (schema &key version))  ; (emit-schema schema :format :xsd)
(defgeneric arrow-schema (schema &key))        ; (emit-schema schema :format :arrow)
(defgeneric avro-schema (schema &key))         ; (emit-schema schema :format :avro)
(defgeneric validate-object (object))          ; :after methods
(defgeneric validate-object-as (schema object)) ; checks of the class the caller named
(defgeneric validate-field (schema-name slot-name value))
(defgeneric coerce-field (schema-name slot-name value))
(defgeneric dump-field (schema-name slot-name value)) ; one call per slot DUMP writes

(defmacro defenum (name &body members))
```

`parse` / `dump` `:format` decodes/encodes **instance** values via `serdes-protocol` when that system is loaded. Default `dump` / `parse` speak hash-tables, plists, alists.

`emit-schema` / `parse-schema` `:format` is the **schema document** kind (`:json`, `:xsd`, `:arrow`, `:avro`). Implementors register with `register-schema-format`. Unknown format → `schema-unknown-format`. Default `*schema-format*` is `:json`.

**`dump-field`** (0.4.0, #34) is the dump-side twin of `coerce-field`. `dump` calls it once for each slot it writes (wire slot, `:dump` not NIL, bound) with the object's class name, the slot name and the slot value, and writes the result as is. Computed fields and extras do not go through it. The default is type-directed: a `list` or `(list X)` slot dumps as a simple vector of the dumped elements, NIL as `#()` (JSON `[]`); every other slot dumps as before (nested schema objects to hash tables, vectors element-wise, a list in a `t` slot stays a list). `:as :plist` / `:alist` carry the same values. Specialize with `eql` on the names; `call-next-method` gives the default.

Bound messages (0.2.4, #16): `number must be >= 1`, `number must be <= 10`, `number must be in [1, 10]`; the same for `string length` and `sequence length`.

## Changes

- 0.10.3 (#65): `(member "x")` and `(eql "x")` take only the string `"x"`, not `"X"`; a keyword or symbol member still takes its name in any case. `nil`, `t` and `:null` match only themselves, not the strings `nil`, `t`, `null`, and `(member nil)` accepts `nil`. `member-canonical` returns a second value, true when it found a member.
- 0.10.2 (#59): an alternative of `(or …)` whose own check signals `schema-validation-error` (`schema-fail` in `validate-object` or `validate-field`) does not match; the next one is tried. It used to end the parse.
- 0.10.1 (#59): a nested value that is no object is an issue with its path, no longer a `schema-error` that ends the parse. `(or SCHEMA integer)` accepts `3`; `validate-value` of a schema type signals `schema-validation-error` for it and `value-valid-p` answers NIL.
- 0.10.0 (#58): new generic `validate-object-as`: checks of the class the caller named, for example of a tagged union.
- 0.9.3 (#56): an unknown `:format` is an annotation; it used to signal `case-failure` in `parse`.
- 0.9.1 (#50): `:coerce t` rounds subnormal decimals correctly on ABCL (`"4.9e-324"` was `0.0d0`).
- 0.9.0 (#41): `validate-field` runs once per sequence field with the whole container, never per element. Breaking for methods that expected elements.
- 0.8.0 (#43, #46, #47, #48): `parse` signals `schema-field-invalid` inside the field restarts; `skip-field` and `use-default` exported; `remove-schema` refuses `schema-object`; ABCL detects unknown slot types.
- 0.7.0 (#32): `defschema` option `(:accessors nil)` and slot `:accessor nil`; `make-schema`, `remove-schema`; `schema-type-warning` for unknown slot types at definition.
- 0.6.0 (#31): `validate-value`, `value-valid-p` and `schema-unknown-type`: check one value against a bare type.
- 0.5.0 (#35): class option `(:nil-is-absent t|nil)` and export `schema-nil-is-absent-p`.
- 0.4.1 (#39): `parse` takes a vector for a `list` / `(list X)` slot without `:coerce`, so `dump` output parses back.
- 0.4.0 (#34): new `dump-field` generic function; `list` / `(list X)` slots dump as vectors, NIL as `#()` (was a Lisp list, and NIL). Breaking for callers that expected lists.

## Non-goals (0.1.0)

- JSON Schema parse / generate (→ `schema-protocol-json`)
- XSD parse / generate (→ `schema-protocol-xsd`)
- Settings/env overlay (stay on `cl-stack-config`)
- ORM / persistence
- Aggressive implicit coercion

## License

MIT — see [LICENSE](LICENSE).

## Format annotations (0.3.0)

Facts one format needs beside the shape (protobuf field numbers and encodings, …) go in `:annotations`, a plist keyed by format. Physical numeric types use the [`buffer-protocol`](https://github.com/egao1980/buffer-protocol) names (`:i32 :u64 :f64 …`).

```lisp
(defschema point ()
  (x integer :annotations (:proto (:number 1 :type :i32 :encoding :zigzag)))
  (:annotations :proto (:package "geo.v1")))

(slot-annotation slot :proto :number)       ; => 1   (slot definition)
(schema-annotation 'point :proto :package)  ; => "geo.v1"
```

Slot annotations are inherited with the slot; class annotations are not.
