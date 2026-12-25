---
system: schema-protocol
test-system: schema-protocol/tests
---

# schema-protocol#31: `validate-value`, check one value against a bare type

Issue: https://github.com/egao1980/schema-protocol/issues/31. Contract: `tests/validate-value-test.lisp` (failing, 12 tests) plus every existing test in `tests/` (green now, must stay green).

Why: command-protocol 0.1.0 builds a one-slot schema class per argument to check one value (`validate-argument-value` in `src/invocation.lisp`) and cannot check a result against `:returns`. This export replaces that.

## Slice

1. New export `(validate-value type value &key coerce min-length max-length minimum maximum pattern format)`. Returns the value as a slot of TYPE with those slot options would hold it after `parse` (coerced when COERCE is true; a nested schema type gives an instance). Otherwise signals `schema-validation-error` with every issue found.
2. New export `(value-valid-p type value &key coerce min-length max-length minimum maximum pattern format)`: `T` or `NIL`.
3. Docstrings; a README paragraph next to `validate` / `validp`; a Changes line. Version 0.4.0. A short section in `cl-stack/docs/capabilities/schema.md` (separate docs PR on egao1980/cl-stack).

## Locked decisions

- Same checks, coercion and issue messages as a slot of TYPE with the same options (`parse` of a one-slot schema is the oracle). Options mean what they mean on a slot: `:pattern` is a predicate function designator, `:format` a registered format keyword, `:min-length` / `:max-length` apply to the container of a sequence type (#14).
- Issues: `schema-issue-path` is relative to the value, so NIL for the value itself, `(1)` for element 1 of a sequence, `("x")` for field x of a nested schema. `schema-issue-slot` is NIL for the value itself and its elements; inside a nested schema it is that schema's slot.
- No `validate-field` hook runs for the value itself (there is no schema or slot); hooks of a nested schema still run.
- A TYPE that does not name a type signals `schema-error` that is not a `schema-validation-error`; `value-valid-p` lets it through too.
- Restart `use-value` around the `schema-validation-error`: the value given is returned as is, not checked again.
- Each call collects and signals its own issues, also when called inside a `parse` / `validate` (for example from a `validate-field` method).
- No schema class is created or registered: `list-schemas` does not grow.
- Existing public API keeps its shape. New exports only: version 0.4.0 (minor). command-protocol moves to the export after the release (file it there).
- Out of scope: #32 (`make-schema`, `remove-schema`), #34, #35.

## Checked in the live image (contract author, 2026-12-25)

- Before: 33 existing tests pass, the 12 new tests fail (`validate-value` / `value-valid-p` undefined and not exported).
- A throwaway prototype in the test package (one-slot `defschema` per call, its own issue collection, issue paths and slots rewritten, `use-value` restart; not committed) made 10 of the 12 pass. The other two need a real implementation by design: `validate-value-exported` (a test-package prototype exports nothing) and `validate-value-registers-no-schema` (the prototype defines a schema per call). Every expected value is reachable.
- Hint for the no-registration part, checked: a standalone `schema-direct-slot-definition` (`make-instance` with `:type` and the options) answers `slot-min-length` etc. and registers nothing; a standalone effective slot definition does not initialize on SBCL. `parse-value` calls `validate-field` with the schema's name whenever it has a slot, so it needs a path without that call.
- Note for the solver: `rove:run` on the test system reloads the systems; run single tests with `rove:run-test` while patching the image.
