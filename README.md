# LAP — OCaml projects: darts checkouts and Petri nets

Two OCaml projects built around the same idea: model a small domain with
algebraic data types, then implement the search or simulation over it in a
purely functional style.

| Project | Focus | Stack |
| --- | --- | --- |
| [`darts/`](darts/) | Enumerating and canonicalising three-dart checkout sequences for a target score | OCaml, Dune, OUnit2 |
| [`petri-nets/`](petri-nets/) | Persistent Petri-net library with capacities, weighted arcs and firing rules | OCaml, Dune, OUnit2 |

## Technical highlights

- **Exhaustive search with typing discipline** — darts throws are a sum type
  (`S`/`D`/`T`), and checkout generation is a depth-bounded backtracking search
  whose seed set guarantees that the last dart is always a valid double.
- **Canonicalisation instead of brute-force deduplication** — the second darts
  task defines checkout equivalence with a custom comparator that ignores the
  order of the first two darts while keeping the final dart significant, then
  deduplicates with `List.sort_uniq`.
- **Persistent data structures** — the Petri-net library returns a new net from
  every operation; `add_arc`/`fire`/`fire_all` signal failure through `option`
  values instead of exceptions.
- **Weighted, capacity-aware semantics** — arcs carry weights, places carry
  capacities, and enabling checks both token availability and destination
  capacity before a transition may fire.
- **Case-study test suites** — the Petri-net project exercises the API through a
  coffee-machine model (including a place that requires two tokens) and a
  production-line model, in addition to unit tests for every operation.

## Build and test

Both projects target OCaml 4.14 with Dune. Install the test dependency once:

```bash
opam install ounit2
```

Then, inside either project directory:

```bash
dune build
dune test
```

The darts project also exposes a CLI:

```bash
cd darts
dune exec bullseye -- task1 42   # every sequence
dune exec bullseye -- task2 42   # unique checkouts
```

## Coursework

Developed for the Programming Languages and Environments course (LAP 2024/25)
at NOVA FCT. The Petri-nets project was built with Sara P. Martins. Course lab
notebooks and assignment PDFs are intentionally not included.
