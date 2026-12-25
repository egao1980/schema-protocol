---
system: schema-protocol
test-system: schema-protocol/tests
---

# schema-protocol#41: `validate-field` sees the whole sequence value

Issue: https://github.com/egao1980/schema-protocol/issues/41. Contract: `tests/validate-field-container-test.lisp` (9 tests, 8 fail now) plus every existing test in `tests/` (86, green now, must stay green).

Why: `parse-value` calls `validate-field` once per element of a sequence slot (same slot name), never with the list or vector. A `(list string)` slot cannot be checked as a whole ("at least one tag"), and an empty list never reaches the hook. Found in the cl-stack-demos `harness/schema-dump` demo.

## Slice (brief section)

1. For a wire slot whose type is a sequence (`list`, `vector`, `sequence`, with or without an element type: `(list string)`, `(vector integer)`, `(list some-schema)`), `parse` calls `(validate-field schema-name slot-name value)` **once**, with VALUE the parsed container the slot will hold: a list for a list slot (also when the source gave a vector, #39), a vector for a vector slot. The call comes after the elements are parsed and checked.
2. The hook is **never** called with a single element of a sequence slot.
3. The empty container reaches the hook (`()` for a list slot). `schema-fail` there gives an issue at the field's path (`("tags")`), with the field's restarts (`use-value` replaces the whole field).
4. No call when the field already has an issue: the value is not a container of the declared kind (`"a"` for `(list string)`), or an element failed its check (`("a" 7)` gives the issue at `("tags" 1)` and no hook call).
5. Elements that are schema instances keep their own fields' hooks (each nested `vfc-mark` gets its `label` call); the sequence slot then gets one call with the list of instances.
6. Scalar slots are unchanged: one call per field with the value, as today.
7. Docstring of `validate-field` says it: one call per field, with the whole value for a sequence slot. README paragraph and a Changes line. Version 0.9.0 (behaviour change). A short line in `cl-stack/docs/capabilities/schema.md` (separate docs PR on egao1980/cl-stack).

## Locked decisions

- Signature of `validate-field` stays `(schema-name slot-name value)`; no new hook, no new export.
- Breaking on purpose (no backward compat for now, user rule 2026-12-18): methods that expected one element per call now get the container. Search the dependents before the release (`gh search code validate-field --owner egao1980`; on 2026-12-25 only schema-protocol's own tests and the cl-stack-demos `schema-dump` demo, which checks a scalar slot) and fix any own dependent in the same work.
- The hook's return value stays ignored, as for scalars.
- `validate` of an instance and `validate-value` keep calling no hook (out of scope).
- A `(:nil-is-absent t)` NIL in an optional sequence slot is absent: no hook call (unchanged).
- Out of scope: hook calls during `(or …)` alternatives (they run inside the tentative parse today; file separately if it matters).

## Checked in the live image (contract author, 2026-12-25, SBCL 2.6.11, schema-protocol 0.8.0)

- Before: 86 existing tests pass; 8 of the 9 new tests fail on their own assertions (per-element calls seen, no container call, empty list never reaches the hook). `validate-field-not-called-on-a-wrong-container` passes now and guards point 4.
- A throwaway prototype (not committed): `parse-seq` wrapped to call `validate-field` on its result when the container kind was right, it is the outer container (`*schema-element*` false) and no issue was recorded while parsing it; plus an `:around` method on `validate-field` that skips the call while `*schema-element*` is true. With it all 95 tests passed. Removed again; the image was back to 8 failures.
- Note for the solver: `parse-nested` binds `*schema-element*` to NIL, which is why nested instances keep their own hooks under that prototype.
