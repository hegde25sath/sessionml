# SessionML

Experimental functional language implemented in OCaml, exploring what should
happen when a program stops using a communcation channel before its protocol
is finished.

Session types help specify the order as well as types of messages that
are exchanged over a channel. They help catch protocol mistakes, however,
they are not sufficient in and of themselves to explain what a waiting
process should do if the channel is abandoned. Here, we explore a potential
resolution: *automatic cancellation of unfinished channel endpoints whenever
they leave lexical scope*.

We compare two modes of the same language:

1. **Strict linear**: endpoint MUST be used according to protocol, or transferred to another owner. Unfinished endpoints cannot just be dropped.
2. **Affine**: endpoint still cannot be copied, however, may be left unused. When owned endpoint goes out of scope, compiler will insert an explicit cancellation opereation.

Our ultimate goal here is to make the abandonment of channels observable,
without having to rely on things like garbage collection, or destructors.

Written for Purdue's Fall 2026 CS456 (Programming Languages) class taught
by Prof. Suresh Jaganathan.

## Example

Let's say a sender needs to adhere to the below protocol:

```text
!Int.!Int.!Bool.End
```

Correspondingly the receiver follows the dual protocol `?Int.?Int.?Bool.End`.

Now, let's say we have this code:

```ocaml
let sender c =
  let c1 = send(c, 10) in
  let c2 = send(c1, 20) in
  () (* c2 still owned here *)
```

strict linear mode would reject this function since we are leaving the session
unfinished. Affine mode on the other hand would accept it, and insert
`cancel(c2)` when the function returns. This means that the receiver is able
to read `10`, `20` in that order, and on the next receive will see `Cancelled`
instead of waiting forever for a `Bool`.

## Features (Current & Planned)

- finite binary session types & duality
- first order functional exprs with explicit function types
- linear & affine ownership checking
- transfer of ownership through vars, pairs, function calls
- type directed insertion of cancellation operations
- drain then cancel semantics
- asynchronous FIFO communication
- non-failing sends after peer cancellation
- small step eval with a deterministic 2 process scheduler

Lean mechanization is planned for future.

## Building & Testing

Using Nix to provide OCaml, Dune, QCheck, etc. opam NOT required.

```bash
nix develop
dune build @all
dune runtest --force
```

if `direnv` installed, `direnv allow` can be run once in the project directory,
and from then on `.envrc` loads the Nix development env automatically whenever
this directory is entered.

## Examples/Demonstrations

1. A normally completed session:
`dune exec ./bin/main.exe -- --example normal --mode linear --trace`
2. Unfinished session rejected in linear mode
`dune exec ./bin/main.exe -- --example abandon --mode linear`
3. Same program as above accepted in affine mode
`dune exec ./bin/main.exe -- --example abandon --mode affine --show-core --trace`
4. Messages delivered after sender cancellation
`dune exec ./bin/main.exe -- --example drain --mode affine --trace`
5. Non-failing sends to a cancelled peer:
`dune exec ./bin/main.exe -- --example discard --mode linear --trace`

## Implementation

Source program is firstly checked under the selected ownership discipline
(linear or affine). Affine checking inserts explicit cancellation operations
for unused resources at scope exit. The resulting core program checked under
strict linear discipline and then passed on to the interpreter.

Interpreter uses explicit continuation stack, as well as a simple round robin
scheduler. Communication happens through 2 directional FIFO queues.

### Cancellation

Cancelling an endpoint throws away messages addressed to it, but preserves
any messages that were already sent to its peer.

Peer, therefore, can continue receiving queued messages. Once the queue is
empty, an attempted receive reports cancellation.

Sends to an abandoned endpoint discard their payloads and advance the protocol
normally. Closing against an abandoned peer also reports cancellation.

### Evaluation

Test suite has handwritten regression tests, as well as property based tests
for protocol typing, resource ownership, elaboration, FIFO Communication,
and cancellation.

Generated finite protocols used to make complete and abandoning session
programs. Runtime protocol consistency is checked after individual evaluation
transitions.

### Limitations

At the moment, only supports a restricted 2 process single session model.
Things like recursive protocols, recursive functions, multiparty sessions,
higher order functions, etc, not in scope.

Programs made directly from an AST, instead of being parsed from source files.

Documentation has only restricted soundness argument; OCaml implementation
not fully formally verified as of yet.

### Documentation

- `docs/semantics.md`: static and dynamic semantics
- `docs/soundness.md`: elaboration, preservation and progress arguments

## Background

Relevant work:
- Mostrous and Vasconcelos, [*Affine Sessions*](https://doi.org/10.23638/LMCS-14(4:14)2018) (2018).
- Fowler et al., [*Exceptional Asynchronous Session Types: Session Types Without Tiers*](https://doi.org/10.1145/3290341) (2019).
- Kokke, [*Rusty Variation: Deadlock-Free Sessions with Failure in Rust*](https://doi.org/10.4204/EPTCS.304.4) (2019).
- Wadler, [*Propositions as Sessions*](https://doi.org/10.1145/2364527.2364568) (2012).
