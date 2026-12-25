---
system: schema-protocol
test-system: schema-protocol/tests
---

# schema-protocol#32: `(:accessors nil)`, `make-schema`, `remove-schema`, type check at definition

Issue: https://github.com/egao1980/schema-protocol/issues/32. Contract: `tests/make-schema-test.lisp` (failing, 16 tests) plus every existing test in `tests/` (green now, must stay green).

Why: command-protocol 0.1.0 makes one schema per declared command at run time. It works around the missing pieces with `make-instance` on `schema-class` and uninterned slot names (AMOP, SBCL only), and its schemas pile up in `list-schemas`.

## Slice

1. Accessors.
   - `defschema` class option `(:accessors nil)`: no accessor is defined for a slot that does not name one. `(:accessors t)` is the default (today's behaviour).
   - Slot option `:accessor nil` is honoured: no accessor for that slot. An explicit `:accessor name` is always defined, also under `(:accessors nil)`.
   - With no accessor, a slot may be named by a locked symbol (`cl:count`, `cl:type`) without a package-lock error.
   - `:accessors` is a `defschema` option only; it is not passed to `defclass` or stored on the class.
2. `(make-schema name slots &key superclasses documentation extra key-style tag annotations)` → the `schema-class`.
   - SLOTS: a list of `defschema` slot forms `(slot-name type &rest slot-options)`, same options and checks as `defschema`. `:accessor` in a slot form signals `schema-error`: `make-schema` defines no functions at all. A slot name that is not a symbol signals `schema-error`. Both `:required` and `:optional` signal `schema-error`, as in `defschema`.
   - NAME a symbol: defines or redefines the class NAME (`find-class`, `find-schema`, `list-schemas` see it), as `defschema` would with `(:accessors nil)`.
   - NAME NIL: an anonymous schema class, not registered and not in `list-schemas`; `parse` / `validate` / `dump` take the class object.
   - SUPERCLASSES: class names; `schema-object` is added as in `defschema`. Keyword options mean what the `defschema` class options mean.
   - No `:compute`, `:validate` or `:validate-field` (those are methods; out of scope).
3. `(remove-schema name)`: when NAME names a registered schema, removes it from the registry and unbinds `(find-class name)`, returns `T`. Otherwise (unknown name, a class that is not a schema such as `hash-table`, already removed) returns `NIL` and changes nothing.
   - Afterwards `find-schema` with ERRORP NIL gives NIL and `parse` of the name signals `schema-unknown`. Instances made before keep working (`dump` uses the instance's class).
   - Methods specialised on the name (`validate-field`, computes) stay; out of scope.
4. Type check at definition: new export `schema-type-warning`, a subclass of `style-warning`, readers `schema-type-warning-schema` (class name, NIL for an anonymous class), `schema-type-warning-slot`, `schema-type-warning-type` (the slot's whole type spec as written).
   - Signalled once per direct slot whose type spec mentions a type that is not known when the class is defined or redefined (`defschema`, `defclass … (:metaclass schema-class)`, `make-schema`), in slot order.
   - Known: Common Lisp types and type specifiers, defined classes (schema or not), `defenum` names, the class's own name (self-reference), `t`, keywords (as `:null` in `(or :null string)`), `member` / `eql` arguments. The element types of `list` / `vector` and the branches of `or` / `and` are checked.
   - A warning, not an error: forward references stay legal; the class is defined and works once the type exists.
5. Docstrings; the new option in the `defschema` docstring Options list; README paragraphs; a Changes line. Version 0.4.0. A short section in `cl-stack/docs/capabilities/schema.md` (separate docs PR on egao1980/cl-stack).

## Locked decisions

- Existing behaviour is unchanged without the new option and calls, apart from the new warning.
- The warning is a `style-warning`, so it does not fail a build. Before the release, check the dependents (a2a-protocol, ag-ui-protocol, acp-protocol, openapi-protocol, command-protocol, schema-protocol-* backends) for new warnings; a real unknown type there is a bug to file on that repo.
- New exports: `make-schema`, `remove-schema`, `schema-type-warning`, `schema-type-warning-schema`, `schema-type-warning-slot`, `schema-type-warning-type`. Version 0.4.0 (minor). command-protocol moves to `make-schema` after the release (file it there).
- Out of scope: #31 (`validate-value`, own contract `agent/validate-value-contract-3b71`), #34, #35. All four target 0.4.0; whoever lands second rebases and keeps one minor bump.

## Checked in the live image (contract author, 2026-12-25)

- Before: 33 existing tests pass, the 16 new tests fail (`(:accessors nil)` is a CASE-FAILURE in `defschema`; `make-schema`, `remove-schema`, `schema-type-warning` undefined and not exported).
- A throwaway prototype in the test package (not committed: a `defschema` wrapper plus a patched `%expand-slot` for accessors; `make-schema` through `defschema` for a name and `make-instance 'schema-class` for NIL; `remove-schema` through the registry and `(setf find-class)`; `:around` methods on `initialize-instance` / `reinitialize-instance` of `schema-class` for the type check, using `sb-ext:valid-type-specifier-p`) made 15 of the 16 pass, twice in the same image; the 16th checks the exports, which a prototype in the test package cannot give. No existing test triggers the new warning.
- Traps met by the prototype: an `:after` method with the same specialisers as the existing `initialize-instance :after` on `schema-class` replaces it and the class stops registering; `sb-ext:valid-type-specifier-p` is SBCL-only, so the real check needs a portable route (CCL, ABCL) or a per-Lisp shim.
- Note for the solver: `rove:run` on the test system reloads the systems; run single tests with `rove:run-test` while patching the image.
