# SessionML: Static and Dynamic Semantics

SessionML is a small functional language with linear and affine session typing. Its main feature is automatic cancellation of endpoints that are still owned when a lexical scope ends. Both modes compile to the same core language and use the same interpreter.

## 1. Language

A program consists of a list of explicitly typed, first-order functions, an initial session type, and two entry functions. The interpreter starts the two entry functions with dual endpoints of one binary session. There is no general `fork` expression, recursion, endpoint delegation, or higher-order function support.

The payload types, session types and expression types are

$$
\begin{aligned}
B &::= \mathsf{Int}\mid\mathsf{Bool}\mid\mathsf{String}\mid\mathsf{Unit},\\
S &::= \mathsf{End}\mid !B.S\mid ?B.S,\\
\tau &::= B\mid \tau\times\tau\mid \operatorname{Chan}(S).
\end{aligned}
$$

The type $!B.S$ means send a value of type $B$, then follow $S$; $?B.S$ means receive a value of type $B$, then follow $S$. Duality reverses the directions:

$$
\overline{\mathsf{End}}=\mathsf{End},\qquad
\overline{!B.S}=?B.\overline S,\qquad
\overline{?B.S}=!B.\overline S.
$$

The expression grammar is as follows, with $\ell$ ranging over primitive literals (including unit), $x,y$ over variables, and $f$ over function names:

$$
\begin{aligned}
e ::= {}& \ell\mid x\mid(e,e)\mid \mathsf{let}\ x=e\ \mathsf{in}\ e\\
 &\mid\mathsf{let}\ (x,y)=e\ \mathsf{in}\ e\\
 &\mid\mathsf{if}\ e\ \mathsf{then}\ e\ \mathsf{else}\ e\mid f(e)\\
 &\mid\mathsf{send}(e,e)\mid\mathsf{receive}(e)\mid\mathsf{close}(e)\mid\mathsf{cancel}(e).
\end{aligned}
$$

An endpoint is a resource, as is any pair containing a resource. Primitive values and pairs containing only unrestricted values may be copied or discarded. Messages contain primitive values only.

## 2. Typing and ownership

Let $\Sigma$ be the table of function signatures. The checker uses the judgment

$$\Sigma;\Gamma;\Delta\vdash_m e\leadsto E:\tau\dashv\Delta',$$

where $m\in\{L,A\}$ selects linear or affine mode, $\Gamma$ contains unrestricted bindings, $\Delta$ contains available resource bindings, $\Delta'$ contains those still available after checking $e$, and $E$ is the elaborated expression. The result of type $\tau$ may itself carry ownership; it is not included in $\Delta'$ until bound to a variable.

In the implementation these contexts are represented by a single ordered lexical environment. Bindings are `Unrestricted`, `Owned`, or `Consumed`. The consumed binding remains in the environment so a use cannot accidentally resolve to a shadowed outer variable. Below, contexts refer to binding identities rather than just names. We omit $\Sigma$ where it is unchanged.

### Variables and sequencing

$$
\frac{x:\tau\in\Gamma}{\Gamma;\Delta\vdash_m x\leadsto x:\tau\dashv\Delta}
\qquad
\frac{x:\tau\in\Delta}{\Gamma;\Delta\vdash_m x\leadsto x:\tau\dashv\Delta\setminus\{x\}}
$$

Both rules require that the binding is the one visible at the use site. A consumed resource cannot be used again. Literals leave the ownership context unchanged. A pair checks its left component before its right component:

$$
\frac{\Gamma;\Delta\vdash_m e_1\leadsto E_1:\tau_1\dashv\Delta_1\quad
\Gamma;\Delta_1\vdash_m e_2\leadsto E_2:\tau_2\dashv\Delta_2}
{\Gamma;\Delta\vdash_m(e_1,e_2)\leadsto(E_1,E_2):\tau_1\times\tau_2\dashv\Delta_2}
$$

This threading of ownership also applies to `let` and function arguments. Binding a result gives its resource ownership to the new binding; destructuring a pair transfers ownership to its components. A `let` checks the initializer, extends the environment, checks the body, and applies the scope-exit rule in Section 3. `let`-pair applies the rule to both component bindings in reverse binding order (right, then left).

### Conditionals and functions

$$
\frac{\begin{gathered}
\Gamma;\Delta\vdash_m e_c\leadsto E_c:\mathsf{Bool}\dashv\Delta_1\\
\Gamma;\Delta_1\vdash_m e_1\leadsto E_1:\tau\dashv\Delta_2\\
\Gamma;\Delta_1\vdash_m e_2\leadsto E_2:\tau\dashv\Delta_2
\end{gathered}}
{\Gamma;\Delta\vdash_m\mathsf{if}\ e_c\ \mathsf{then}\ e_1\ \mathsf{else}\ e_2
\leadsto\mathsf{if}\ E_c\ \mathsf{then}\ E_1\ \mathsf{else}\ E_2:\tau\dashv\Delta_2}
$$

Both branches start with the ownership left by the condition and must agree on their result type and residual bindings. The implementation requires equality of residual environments in both modes; it does not automatically reconcile differing branches.

A call checks its argument against the declared parameter type and returns the declared result type. The callee receives ownership of any resource in the argument. Each function body is checked separately, starting with its parameter alone; its result must match the annotation and its parameter is subject to the scope-exit rule. Function names must be unique and the call graph acyclic.

### Communication operations

The following rules give the normal result types. An operation consumes its input endpoint because checking that resource expression transfers ownership out of its binding.

$$
\frac{\begin{gathered}
\Gamma;\Delta\vdash_m c\leadsto C:\operatorname{Chan}(!B.S)\dashv\Delta_1\\
\Gamma;\Delta_1\vdash_m v\leadsto V:B\dashv\Delta_2
\end{gathered}}
{\Gamma;\Delta\vdash_m\mathsf{send}(c,v)\leadsto\mathsf{send}(C,V):\operatorname{Chan}(S)\dashv\Delta_2}
$$

$$
\frac{\Gamma;\Delta\vdash_m c\leadsto C:\operatorname{Chan}(?B.S)\dashv\Delta'}
{\Gamma;\Delta\vdash_m\mathsf{receive}(c)\leadsto\mathsf{receive}(C):B\times\operatorname{Chan}(S)\dashv\Delta'}
$$

$$
\frac{\Gamma;\Delta\vdash_m c\leadsto C:\operatorname{Chan}(\mathsf{End})\dashv\Delta'}
{\Gamma;\Delta\vdash_m\mathsf{close}(c)\leadsto\mathsf{close}(C):\mathsf{Unit}\dashv\Delta'}
$$

$$
\frac{\Gamma;\Delta\vdash_m c\leadsto C:\operatorname{Chan}(S)\dashv\Delta'}
{\Gamma;\Delta\vdash_m\mathsf{cancel}(c)\leadsto\mathsf{cancel}(C):\mathsf{Unit}\dashv\Delta'}
$$

Explicit `cancel` is allowed in both modes at any protocol position, including `End`. It consumes the resource rather than silently discarding it. `Cancelled`, the terminal runtime outcome, is distinct from the normal result type of `receive` or `close`.

## 3. Scope exit and elaboration

At the end of a binding's scope, the checker removes that binding. Unrestricted and consumed bindings require no action. If a resource is still owned, linear mode rejects the program; affine mode inserts cleanup. The same rule applies to function parameters.

For a body $E$ and an unused resource $x:\tau$, the inserted expression is

$$\operatorname{cleanup}(x,\tau,E)=\mathsf{let}\ r=E\ \mathsf{in}\ \mathsf{let}\ u=\operatorname{dispose}_{\tau}(x)\ \mathsf{in}\ r,$$

where $r,u$ are fresh. Disposal is defined by the type:

$$
\begin{aligned}
\operatorname{dispose}_{\operatorname{Chan}(S)}(x)&=\mathsf{cancel}(x),\\
\operatorname{dispose}_{\tau_1\times\tau_2}(x)&=\mathsf{let}\ (a,b)=x\ \mathsf{in}\\
 &\quad\mathsf{let}\ u=\operatorname{dispose}_{\tau_1}(a)\ \mathsf{in}\ \operatorname{dispose}_{\tau_2}(b),\\
\operatorname{dispose}_{\tau}(x)&=()\quad\text{if $\tau$ is unrestricted}.
\end{aligned}
$$

The pair case applies only to resource-containing pairs; all introduced binders are fresh. The original body evaluates before cleanup, and its result is preserved. No cleanup is inserted for an endpoint that has been returned or transferred. This is lexical cleanup on normal exit, not garbage collection or a general exception-unwinding mechanism.

For example, let the sender initially own $!\mathsf{Int}.!\mathsf{Int}.!\mathsf{Bool}.\mathsf{End}$:

```ocaml
let c1 = send(c, 10) in
let c2 = send(c1, 20) in
()
```

Linear mode rejects the unused `c2`. Affine mode elaborates its body to the following (with simplified fresh names):

```ocaml
let c1 = send(c, 10) in
let c2 = send(c1, 20) in
let r = () in
let u = cancel(c2) in
r
```

The source and core share an expression grammar. The core must account for all resources explicitly. Affine elaboration is followed by a strict linear check of the generated program; both entry functions must accept dual endpoints and return unit.

## 4. Dynamic semantics

A session has two endpoints, indexed by $i\in\{A,B\}$, with peer $j\ne i$. Endpoint $i$ has residual protocol $S_i$, incoming FIFO queue $Q_i$, and lifecycle $L_i\in\{\mathsf{Open},\mathsf{Closing},\mathsf{Closed},\mathsf{Abandoned}\}$. Initially $S_A=S$, $S_B=\overline S$, both queues are empty, and both endpoints are open. A send appends to the *peer's* queue; a receive removes from the *local* queue.

Write $Q\cdot v$ for appending $v$, and $v::Q$ for a queue with head $v$. The rules below apply to well-formed operations. Fields not mentioned are unchanged; invalid local states or protocol mismatches are defensive interpreter errors, not language-level cancellation.

| Operation and precondition | State change and outcome |
|:---|:---|
| Send, local open with $!B.S$, $v:B$, peer open | $Q_j:=Q_j\cdot v$; $S_i:=S$; return continuation |
| Send, same local conditions, peer abandoned | Drop $v$; $S_i:=S$; return continuation |
| Receive, local open with $?B.S$, $Q_i=v::Q$, $v:B$ | $Q_i:=Q$; $S_i:=S$; return value and continuation |
| Receive, local open with $?B.S$, empty queue, peer not abandoned | `Blocked`; no state change |
| Receive, same local conditions, empty queue, peer abandoned | Retire $i$; `Cancelled` |
| Cancel, local open | Retire $i$; return unit |
| Close, local open at `End`, peer open | $L_i:=\mathsf{Closing}$; `Pending` |
| Close, local closing at `End`, peer open | `Blocked`; no state change |
| Close, local open or closing at `End`, peer closing or closed | $L_i:=\mathsf{Closed}$; return unit |
| Close, local open or closing at `End`, peer abandoned | Retire $i$; `Cancelled` |

Retiring $i$ sets $L_i:=\mathsf{Abandoned}$ and $Q_i:=[]$, leaving its peer's queue intact. A send to an abandoned peer never fails because of the cancellation; it advances the sender's protocol but does not guarantee delivery. A receive checks its own queue before the peer's status, which gives drain-then-cancel behavior. Closing normally requires a handshake. `Pending` indicates a state change, whereas `Blocked` does not.

## 5. Evaluation and scheduling

The interpreter uses a CEK-style machine: control, an environment of runtime values, and a continuation stack. Expressions evaluate left to right. A call evaluates its argument and enters the callee with a fresh environment containing only its parameter; the stack preserves the caller's continuation. Endpoints are represented by their side, not by a new physical channel for every protocol position.

A blocked receive or close preserves the waiting control state and stack. Retrying the operation does not reevaluate its argument. When a receive or close observes cancellation, the runtime retires the endpoint and the machine discards the stack, ending that process with `Cancelled`. Explicit `cancel`, in contrast, returns unit and execution can continue.

The scheduler steps A and then B each round. A run is `Completed` when both processes have returned or been cancelled, `Stuck` when neither can advance in a nonterminal round, or `RoundLimit` if the configured bound is reached. The implementation records communication events and exposes a hook to inspect the session after successful steps.

For the preceding sender, if the receiver is delayed until after cancellation, its incoming queue is `[10, 20]`. Its first two receives return those values in order. Its third receive (expecting a Boolean) finds an empty queue and an abandoned peer, so it terminates with `Cancelled`. The sender returns unit. This is a completed run, not a deadlock.

## Implementation reference

The definitions follow `lib/syntax.ml`, `lib/session_type.ml`, `lib/typing.ml`, `lib/core.ml`, `lib/runtime.ml` and `lib/eval.ml` in the [SessionML repository](https://github.com/hegde25sath/sessionml). See `soundness.md` for the preservation argument and its limitations.
