# Petri nets in OCaml

A small, purely functional Petri-net library. Nets are immutable values: every
operation returns a new net, and operations that cannot be applied return
`None` rather than raising.

## Model

- **Places** hold a number of tokens and have a capacity.
- **Transitions** consume tokens from their input places and produce tokens in
  their output places.
- **Arcs** connect a place to a transition (outgoing) or a transition to a place
  (incoming) and carry a weight.
- A transition is **enabled** when every input place has enough tokens and every
  output place has enough free capacity for the arc weights.

The public interface is documented in [`lib/petrinets.mli`](lib/petrinets.mli):

```ocaml
val empty : petri_net
val add_place : place -> int -> int -> petri_net -> petri_net
val add_transition : transition -> petri_net -> petri_net
val add_arc : arc -> petri_net -> petri_net option
val is_enabled : transition -> petri_net -> bool
val fire : transition -> petri_net -> petri_net option
val fire_all : transition list -> petri_net -> petri_net option
val is_stuck : petri_net -> bool
```

Building a net is written as a pipeline, using the `|>>` helper for the
`option`-returning steps:

```ocaml
let net =
  empty
  |> add_place idle 1 1
  |> add_place coin_inserted 1 0
  |> add_transition insert_coin
  |> add_arc (mk_outgoing_arc idle insert_coin 1)
  |>> add_arc (mk_incoming_arc insert_coin coin_inserted 1)
```

## Case studies

`test/coffeemachine.ml` models a coffee machine: inserting a coin, choosing a
drink, heating water and grinding grain in parallel, then brewing. The
`Choice Made` place has capacity 2 and the brewing transition consumes two
tokens, which exercises weighted arcs and capacity checks. `test/buildfire.ml`
covers incremental net construction, firing with several tokens, and refused
firing when capacity is exhausted.

## Build, run and test

```bash
dune build
dune exec petrinets   # runs the coffee-machine demo
dune test             # 66 OUnit2 tests across the API and both case studies
```

The per-project test aliases are `@test_project_2` and `@test_project_3`.

## Layout

```
bin/     executable demo
lib/     net representation, operations and .mli interface
test/    unit tests plus the coffee-machine and buildfire models
```
