---
system: schema-protocol
test-system: schema-protocol/tests
---

# schema-protocol#35: `(:nil-is-absent t)`, NIL in an `:optional` slot counts as absent

Issue: https://github.com/egao1980/schema-protocol/issues/35. Contract: `tests/nil-is-absent-test.lisp` (failing, 6 tests) plus every existing test in `tests/` (green now, must stay green).

Why: a2a-protocol 0.8.0 writes NIL for "absent" in optional wire slots and carries a `(setf c2mop:slot-value-using-class) :after` hook plus a `closer-mop` dependency to unbind them (a2a-protocol#39). This option replaces that hook.

## Slice

1. `defschema` accepts the class option `(:nil-is-absent t)` and `(:nil-is-absent nil)` (and `defclass … (:metaclass schema-class) (:nil-is-absent t)` the same way).
2. New export `schema-nil-is-absent-p (schema)`: `T` or `NIL`. Inherited like `:extra` / `:key-style`: a class that does not give the option takes its nearest schema superclass's value; an explicit `(:nil-is-absent nil)` turns it off for that class and its children; default `NIL`.
3. When the policy is on, NIL in an `:optional` slot is absent:
   - `dump` omits the key, for `:as :hash-table`, `:plist` and `:alist` (and `:format`, which encodes that).
   - `validate` / `validp` / `parse` on an instance do not type-check or constrain it, as for an unbound optional slot.
   - `parse` of a source whose field is NIL (JSON `false`) for an optional slot accepts it and stores NIL in the slot (the reader returns NIL; `dump` then omits it).
4. README: the option in the Options list of the `defschema` docstring and a README paragraph next to `:extra` / `:key-style`; a Changes line.

## Locked decisions

- One class option, no per-slot option for now.
- Only Lisp `NIL` counts. JSON `null` (`:null`) is a value and is still written.
- Required slots are unchanged: NIL in a required slot is written by `dump` and type-checked by `validate`.
- With the option off, behaviour is exactly the current one (an `:optional` string slot holding NIL is invalid; `parse` of `false` for it is rejected).
- An `:optional` boolean slot holding NIL is omitted too when the option is on (false reads as absent). That is the point of the option; say so in the README.
- Existing public API keeps its shape. New export only: version 0.4.0 (minor).
- Out of scope: #34 (type-directed dump of lists, `dump-field`), the a2a-protocol change (#39, done after the release).

## Checked in the live image (contract author, 2026-12-25)

- Before: 32 existing tests pass, the 6 new tests fail (`defschema` rejects the option with CASE-FAILURE; `schema-nil-is-absent-p` not exported; the schemas are undefined).
- A throwaway prototype (not committed: class-option `:around` methods, a `defschema` wrapper, wrappers around `dump`, `%validate-instance`, `parse-value`) made all 38 pass, so every expected value is reachable.
- Note for the solver: `rove:run` on the test system reloads the systems; run single tests with `rove:run-test` while patching the image.
