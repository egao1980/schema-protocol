---
system: schema-protocol
test-system: schema-protocol/tests
---

# schema-protocol#34: type-directed `dump` of list slots; `dump-field` generic function

Issue: https://github.com/egao1980/schema-protocol/issues/34. Contract: `tests/dump-field-test.lisp` (failing, 6 of 7 tests; `dump-leaves-other-slots-alone` is a guard and passes now) plus every existing test in `tests/` (green now, must stay green).

Why: a2a-protocol 0.8.0 dumps list slots with `:dump nil` + `(:compute …)` pairs and copies the result through `%wire` (lists to vectors), because `dump` leaves a list slot as a Lisp list and NIL as `false`, and has no per-slot hook (a2a-protocol#39).

## Slice

1. New exported generic function `dump-field (schema-name slot-name value)`, the dump-side twin of `coerce-field`. `dump` calls it once for each slot it writes (wire slot, `:dump` not NIL, bound), with `(class-name (class-of object))`, the slot name and the slot's own value, and writes the result as is (no further conversion).
2. The default method is type-directed: a slot whose type is `list` or `(list X)` dumps as a simple vector of the dumped elements; NIL in it dumps as `#()` (JSON `[]`). Every other slot dumps as today (`dump-value`: nested schema objects to hash tables, vectors element-wise, a list in a `t` slot stays a list).
3. `:as :plist` / `:alist` carry the same values (only the outer shape differs).
4. Docs: `dump-field` in the Protocol block of the README and the `dump` docstring; a Changes line.

## Locked decisions

- `schema-name` is the class name of the object being dumped (as for `coerce-field`), so a method on a parent schema's name does not fire for a child instance.
- A method's result is final: `dump` does not convert it again. `call-next-method` gives the default.
- `dump-field` is not called for unbound slots or `:dump nil` slots. Computed fields (`:compute`) and extras are not routed through it.
- `(vector X)` slots and `t` slots are unchanged.
- This changes `dump` output for list slots (vector instead of list, `#()` instead of NIL). No compatibility shim (owner's rule): check the other `dump` callers in the same work, on the released version: `ag-ui-protocol` (src/json.lisp, events.lisp, capabilities.lisp), `acp-protocol` (src/codec.lisp), `openapi-protocol` (src/binding.lisp), `a2a-protocol` (#39). File and fix what breaks in their repos.
- Version: minor (0.4.0; 0.5.0 if #35 ships first).
- Out of scope: #35 (`:nil-is-absent`, contract on branch `agent/omit-nil-contract-5c19`). If #35 lands first, an absent NIL is omitted before `dump-field` would be called.

## Checked in the live image (contract author, 2026-12-25)

- Before: 32 existing tests pass; 6 new tests fail (no `dump-field` export; list slots dump as lists, NIL as NIL); the guard test passes.
- A throwaway prototype (not committed: `dump-field` GF with the type-directed default, `dump` calling it) made all 39 pass, so every expected value is reachable.
- Note for the solver: `rove:run` on the test system reloads the systems; run single tests with `rove:run-test` while patching the image.
