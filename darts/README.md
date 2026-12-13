# Darts checkout enumerator

Given a target score, enumerate the ways a player can finish a leg of darts in
a single round of three darts. A checkout must reach exactly zero, and the last
dart must land on a double (or the inner bull, worth 50).

The project implements the two tasks from the assignment:

- **`task1`** — every legal sequence, including permutations of the same darts.
- **`task2`** — one representative per equivalence class: checkouts with the
  same darts in a different order count once, but the final dart still matters.

## Technical highlights

- Throws are modelled as a sum type (`S of int | D of int | T of int`), with
  scoring and weight helpers in `lib/types.ml`.
- The search is a depth-bounded backtracking enumeration. The first dart is
  drawn from `double_throws`, so the last dart of the generated sequence is
  always a valid checkout dart.
- `task2` removes duplicates with a domain-specific comparator: it compares the
  final dart first, then treats the two leading darts as an unordered multiset,
  and finally sorts/deduplicates with `List.sort_uniq`.
- Fifteen expected-output fixtures cover the edge cases (1, 2, 3, 4, 5, 6, 8,
  25, 42, 64, 73, 81, 164, 169, 170) and are checked by an OUnit2 harness.

## Build and run

```bash
dune build
dune exec bullseye -- task1 42
dune exec bullseye -- task2 42
```

Each output line is one checkout, e.g. `T20 T20 D25` for 170.

## Tests

```bash
dune test                 # both tasks
dune build @runtest_task1 # task 1 only
dune build @runtest_task2 # task 2 only
```

## Layout

```
bin/     CLI entry point
lib/     throw types, task1 and task2 implementations
test/    OUnit2 harness and expected outputs
```
