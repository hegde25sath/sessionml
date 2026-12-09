# SessionML: Soundness Argument

This document gives the main soundness arguments for the restricted SessionML core. It establishes the principal queue-preservation cases and cancellation-aware progress at the communication level, and describes the remaining obligations for a full language proof. The OCaml implementation is tested with QCheck; it is not mechanically verified.

## 1. Scope and statement

We consider programs accepted by the strict linear core checker, including successfully elaborated affine programs. Each program starts exactly two processes with dual endpoints of a single finite binary session. Functions are first-order and nonrecursive; messages contain no endpoints. Conditional branches must leave identical ownership environments. There is no general exception handler or nested session creation.

Write a configuration as

$$C=\langle P_A,P_B,S_A,S_B,Q_A,Q_B,L_A,L_B\rangle,$$

where $P_i$ is a CEK machine state, $S_i$ its endpoint's remaining protocol, $Q_i$ its inbox, and $L_i$ its lifecycle. The initial configuration has dual protocols, empty queues and open endpoints. The relation $C\longrightarrow C'$ denotes a successful local machine or communication step by either process; a blocked attempt is not a step.

The intended full preservation result is

$$\operatorname{WT}(C)\ \land\ C\longrightarrow C'\quad\Longrightarrow\quad\operatorname{WT}(C'),$$

where $\operatorname{WT}$ includes ownership, machine-state typing, lifecycle and queue consistency. Preservation, iterated over steps, would establish well-typedness of every reachable configuration. A full progress theorem would also show that a well-typed reachable configuration is terminal or can take a step. Here we prove the main communication invariant cases and the narrower cancellation-progress property; we do not supply a complete CEK typing relation and induction over its rules.

## 2. Static ownership and elaboration

### Duality

**Lemma.** For every finite session type $S$, $\overline{\overline S}=S$.

**Argument.** Induct on $S$. The `End` case is immediate. In the send case, duality changes send to receive and back:

$$\overline{\overline{!B.S}}=\overline{?B.\overline S}=!B.\overline{\overline S}=!B.S.$$

The receive case is symmetric. Hence the initial protocols describe the same sequence of communications from opposite sides.

### Resource accounting

The checker tracks availability of each lexical resource binding. Lookup marks an owned binding as consumed; repeated lookup of that binding fails. Sequential subexpressions thread the residual environment, so an endpoint cannot be made available twice by evaluating both subexpressions. A pair containing an endpoint is itself a resource. A call or returned endpoint transfers ownership rather than copying it. For conditionals, both alternatives are checked from the same post-condition environment and must leave the same residual environment; at runtime only one executes.

The runtime may retain old endpoint references in environments or continuation frames. The invariant is therefore **logical ownership**, not uniqueness of raw OCaml references: only the current owner may use the endpoint. A complete dynamic proof would need to relate the checker to the resources accessible through the CEK control and its saved continuations.

### Elaboration postcondition

**Lemma.** If affine elaboration returns a core program, that program passes the strict linear checker:

$$\operatorname{elaborate}_A(P)=\operatorname{Ok}(E)\quad\Longrightarrow\quad
\operatorname{check}_L(E)=\operatorname{Ok}(()).$$

Here $\operatorname{check}_L$ is the program checker applied to the unwrapped core. This is enforced directly by the implementation: `Typing.elaborate Affine` runs `check_program` on its output before returning success. It is a postcondition of successful elaboration, not an independent proof that every intended affine input elaborates successfully.

The key structural argument concerns cleanup. If a scope still owns $x:\tau$ after checking its body, the elaborator inserts

$$\mathsf{let}\ r=E\ \mathsf{in}\ \mathsf{let}\ u=\operatorname{dispose}_{\tau}(x)\ \mathsf{in}\ r.$$

For an endpoint, disposal consumes it through explicit `cancel`. For a resource pair, destructuring transfers ownership to its components and disposal recursively consumes every resource component; unrestricted components require no operation. Thus the cleanup consumes the unused binding without consuming the body result or any other outer binding. Fresh names avoid variable capture. If the original body transfers or returns $x$, its binding is already consumed, so no cleanup is inserted for it. This gives the essential scope-exit case of an inductive elaboration proof. A full proof would also formalize the environment, freshness and function cases.

## 3. Queue-aware consistency

Ordinary duality is not sufficient for asynchronous execution: a sender can advance before its peer receives. Define $\operatorname{strip}(S,Q)$ to remove the receive prefix represented by the inbox:

$$
\begin{aligned}
\operatorname{strip}(S,[]) &= S,\\
\operatorname{strip}(?B.S,v::Q) &= \operatorname{strip}(S,Q)\quad(v:B).
\end{aligned}
$$

It is undefined in all other nonempty queue cases. Write $\operatorname{pref}(Q,S)$ for the reverse construction: prepend a receive constructor for the type of each queued message, in FIFO order. Thus $\operatorname{strip}(T,Q)=S$ exactly when $T=\operatorname{pref}(Q,S)$.

The runtime invariant checked by the property tests consists of:

1. A closing or closed endpoint has protocol `End` and an empty inbox. An abandoned endpoint has an empty inbox.
2. If neither endpoint is abandoned, at least one inbox is empty, both strip operations are defined, and

   $$\operatorname{strip}(S_A,Q_A)=\overline{\operatorname{strip}(S_B,Q_B)}.$$

3. If exactly one endpoint is abandoned, the surviving endpoint's strip operation is defined. If both are abandoned, both inboxes are empty. No residual duality is required after abandonment.

The initial session satisfies these conditions. In the live case the one-empty-queue condition follows from sequential dual protocols: a process must consume its pending receive prefix before it can reverse the communication direction. This is not a general property of multiparty or branching asynchronous protocols.

For example, after A sends an integer but before B receives it, $S_A=!\mathsf{Bool}.\mathsf{End}$, $S_B=?\mathsf{Int}.?\mathsf{Bool}.\mathsf{End}$, and $Q_B=[42]$. Stripping $Q_B$ gives $?\mathsf{Bool}.\mathsf{End}$, dual to $S_A$.

## 4. Preservation of the communication invariant

We show that each successful runtime operation preserves the invariant, assuming its local protocol and lifecycle preconditions. Let $i$ be the acting endpoint and $j$ its peer. The reverse direction follows by symmetry.

### Send to an open peer

Suppose neither endpoint is abandoned and $S_i=!B.S$. Because the local protocol begins with send, $Q_i$ must be empty (a nonempty typed inbox requires a receive prefix). The invariant therefore gives

$$S_j=\operatorname{pref}(Q_j,\overline{!B.S})=\operatorname{pref}(Q_j,?B.\overline S).$$

Sending $v:B$ appends $v$ to $Q_j$ and advances the local protocol to $S$. By the definition of $\operatorname{pref}$,

$$S_j=\operatorname{pref}(Q_j\cdot v,\overline S).$$

So the new adjusted protocols are dual, and only the peer's queue can be nonempty. The lifecycle fields are unchanged. A live peer in `Closing` or `Closed` could not have this required receive prefix, so sending to such a peer is not a valid consistent live-session operation.

### Receive a queued message

If $Q_i=v::Q$ and $S_i=?B.S$, the typed-prefix invariant implies $v:B$. The operation removes $v$ and advances $S_i$ to $S$. In particular,

$$\operatorname{strip}(?B.S,v::Q)=\operatorname{strip}(S,Q).$$

Thus the adjusted protocol is unchanged, and the queue can only shrink. This preserves live duality when neither endpoint has abandoned, and preserves the weaker typed-prefix condition when the peer has abandoned.

### Cancellation and sends to an abandoned peer

Explicit cancellation retires the local open endpoint: $L_i:=\mathsf{Abandoned}$ and $Q_i:=[]$. The other queue and protocol are untouched, so the surviving endpoint retains its typed receive prefix. If the peer was already abandoned, both queues are now empty.

A valid send to an abandoned peer advances the local send protocol and discards the payload. Its local inbox is necessarily empty because its current protocol begins with send. The abandoned inbox remains empty and the surviving prefix condition remains true. No duality with an abandoned endpoint is required.

An empty receive that observes peer cancellation retires the local endpoint as well. Both inboxes are then empty, satisfying the invariant.

### Closing

A closing operation requires local `End`. The invariant implies its inbox is empty: `End` has no receive prefix. Initiating the handshake changes only the lifecycle to `Closing`, and completion changes it to `Closed`. The lifecycle condition holds in either case and the adjusted protocols and queues are unchanged. A close against an abandoned peer retires the local endpoint, leaving both queues empty. Blocked attempts change no state.

These cases establish preservation of the **runtime communication invariant**, not of all expression and machine-state typing. Local computation steps that do not call a runtime operation leave this invariant unchanged. Since the invariant holds initially, it follows by induction on successful runtime transitions that it holds throughout executions satisfying the operation preconditions.

## 5. FIFO cancellation and progress

### Drain-then-cancel

**Lemma.** Suppose the peer has abandoned and the surviving endpoint has inbox $[v_1,\ldots,v_n]$. If the surviving process performs the corresponding $n$ receive operations and then another valid receive, it obtains $v_1,\ldots,v_n$ in order, then `Cancelled`.

**Argument.** Induct on $n$. For an empty inbox, receive observes the abandoned peer and reports cancellation. Otherwise, the receive rule checks the queue before peer status: it removes and returns the head, advances the protocol, and leaves the remaining queue intact. The abandoned peer cannot send new messages. Applying the induction hypothesis to the remaining queue yields the claim. If the protocol instead reaches `End` after the queue drains, cancellation is observed by `close`.

The lemma is conditional on the survivor performing those operations. A survivor that explicitly cancels may discard unread messages. Nor does a successful send guarantee delivery: a send to an abandoned peer discards its payload.

### Cancellation-aware progress

**Claim (communication level).** A valid scheduled receive or close cannot remain blocked solely because the peer has abandoned. A receive either returns its queued head or, on an empty queue, returns `Cancelled`. A close returns `Cancelled`. A valid send never blocks because of abandonment. In all cancellation-observation cases the affected endpoint is retired and the evaluator terminates that process; it does not fabricate a value of the expected payload type.

For the stronger, restricted two-process progress argument, suppose both processes are nonterminal or one is still active. A local computation can step unless it is waiting on communication. If neither endpoint is abandoned and a queue is nonempty, the destination's next protocol action is a matching receive. If both queues are empty, the adjusted protocols are dual: the next actions are complementary send/receive or both `End`. A waiting close can initiate or complete its handshake when the peer reaches it. If the peer is abandoned, the cancellation rules above remove that source of blocking.

To conclude global progress from these cases, one must show that well-typed CEK states reach the communication operations dictated by their current protocol, that a normally finished process has retired its endpoint, and that the scheduler executes enabled transitions. These are proof obligations beyond the queue invariant. The deterministic scheduler distinguishes a changing `Pending` close from a genuinely blocked operation and stops when no process makes progress.

## 6. Evaluation and limits

The implementation contains regression tests of protocol mismatches, use after consumption, shadowing, conditional joins, ownership transfers, cleanup, normal closure, FIFO ordering and cancellation. End-to-end tests compare implicit and explicit cancellation using per-process communication events and terminal outcomes rather than identical internal step counts.

The generated-program suite (`test/test_properties.ml`) uses QCheck to sample finite protocols of length 0–12, with four payload types and both communication directions. It checks 200 generated inputs for each of three properties: normal execution, abandonment at every position by either endpoint, and linear/affine agreement on complete programs. Each abandonment input of length $n$ yields $2(n+1)$ candidate executions. The invariant is checked initially and after each successful machine step in the execution properties. These are configured test counts, not an independently measured final run report.

The tests exercise the actual OCaml implementation, but cannot establish a universally quantified theorem. They explore generated protocol-shaped programs under one deterministic scheduler, not all possible expressions or interleavings. Likewise, the recheck of elaborated code establishes acceptance by the checker, not correctness of the checker itself. We do not claim a full proof of language soundness, general deadlock freedom, guaranteed delivery or termination. A round limit is an execution safeguard, not a theorem.

A useful next step is to mechanize duality, the typed-queue invariant and drain-then-cancel in Lean or Rocq. A complete mechanized soundness proof would additionally require a formal resource-typing and CEK transition system, and a separate correspondence argument to connect it to the OCaml interpreter.

## Implementation reference

The argument follows `lib/typing.ml`, `lib/runtime.ml`, `lib/eval.ml`, and `test/test_properties.ml` in the [SessionML repository](https://github.com/hegde25sath/sessionml). The related language and runtime rules are defined in `semantics.md`.
