# ATS3 functional-language capability audit

This is broader than the [ox0.uk native-adoption decision](ats3-feasibility.md). It audits common and advanced functional-language capabilities on a pinned ATS3 JavaScript toolchain, not all features of all functional languages. Judgments are examples on this pipeline, not claims about every backend or future version. The native/proof verdict is unchanged.

## Scope and evidence

- Upstream [ATS-Xanadu 01d993ea](https://github.com/githwxi/ATS-Xanadu/tree/01d993ea9772de76d6c7e1edcdd2e14a5deeb242), source-built gen-1 checker/emitter, Ubuntu 26.04 and Node. Additional workflows restore the exact existing cache and log compiler hashes. See [upstream syntax guide](https://github.com/githwxi/ATS-Xanadu/blob/01d993ea9772de76d6c7e1edcdd2e14a5deeb242/docgenx/SYNTAX/ATS3-ConcreteSyntax.md).
- [Core/advanced matrix](https://github.com/luceat-lux-vestra/ox0-uk/actions/runs/49733493860/job/153204920298), [initial abstraction controls](https://github.com/luceat-lux-vestra/ox0-uk/actions/runs/49733636256/job/153205393839), [paired follow-up](https://github.com/luceat-lux-vestra/ox0-uk/actions/runs/49733764148).
- A tool exit of 0 without inspecting diagnostics is insufficient. A happy-path failure makes a negative control insufficient to prove enforcement. A green diagnostic workflow only records that the harness ran.

| Feature | Disposition on tested path |
| --- | --- |
| First-class functions, closure capture, higher-order composition | Pass: map/apply, capturable closure and composition; branch-specific local data is usable. |
| Currying / partial application | Explicit closure-returning formulation passes (42,10), including the partial application passed to a higher-order function. The consecutive argument-group form built without diagnostics but raised a TypeError both when used as a value and when directly applied to both arguments. This is a JS backend/path result, not absence of currying expressibility. |
| Records/tuples and immutable data | Tuple patterns exercised; a pure custom persistent list update preserves the prior list (41,42,41). This does not establish structural-sharing complexity of an arbitrary collection or support for row polymorphism. |
| ADTs, nested matching and guards | Pass for typed examples and ordered guards. Exhaustiveness did not fail until execution for the negative example on this JS path. |
| Ordinary and mutual recursion | Pass for bounded cases, including mutually recursive even/odd. |
| Tail-call optimization | The same 100,000-step tail loop overflows the Node stack with both ordinary `fun` and documented tail-recursive `fnx` form; emitted self-calls visible in the trace. No tested JS TCO guarantee. |
| Lazy evaluation and streams | Pass: the same stream cell forced three times logged its producer once; advancing to the next cell logged that producer once. Before-force marker is first, then forces at 20 and 21, and values 20,20,21. Tested prefix of an infinite producer, complementing the official prime-stream run. |
| Parametric polymorphism and inference | Explicit type-parameter templates and inference at their use sites pass. Unannotated `val ident = lam(x) => x` became monomorphic after the integer use and rejected the string use. Do not assume ML-style let-generalization or infer a general value-restriction rule from this probe. |
| Abstract representation | `#abstype` plus local `#absimpl` works; returning the opaque counter as `sint` outside the implementation produces diagnostics. |
| Modules / namespaces | Named static loading and template lookup pass the frontend; the two-file named-template example fails at JS execution with a non-function call, including with the tested anonymous implementation loads. This is not a verdict on ML module functors, dynamic module linking or first-class modules. |
| Type-directed and contextual dispatch | Template specialization for unrelated types and scoped override pass; missing implementation is diagnosed. This is not proof of automatic Haskell-style typeclass dictionary resolution. |
| Higher-kinded generics | Explicit operations work with constructor-polymorphic map/apply/pure/bind. Direct/transparent prelude List as the constructor fails in the tested bind; a nominal wrapper over that List works. |
| Prelude Option and List algebra | Concrete map/apply and pure/bind pass with success and empty cases. Example-level Option/List monad law checks are finite, not proofs. |
| Higher-rank function values | The quantified function-argument syntax reaches type checking, but both the typed polymorphic binding and direct polymorphic lambda fail with a function-type mismatch in these fixtures. Rank-2 execution is not demonstrated. A monomorphic negative also fails, which cannot validate the feature without a passing positive. |
| Constructor-refining pattern matches (GADT-style) | The datatype declaration is read; the positive polymorphic evaluator is rejected at constructor pattern type checking (no narrowing from the abstract result type to the matched constructor type in this probe). The negative variant is therefore not evidence of enforcement. Do not say that all GADT variants are universally absent. |
| Explicit effects | Direct mutation and exceptions run. The tested pure annotation does not prevent an output side effect; no algebraic effects or effect-row inference were established. |
| Linear ownership / dependent proofs / native | See the linked adoption audit for duplicate and discard detection versus the branch hole, false proof accepted and erased, and the XC runtime/ABI blocker. |
| Further research, not verified | Full HM/value restriction, polymorphic recursion, rank-n generality, ML functors and separate linkage, continuation operators, effect handlers and row polymorphism, and broader representation/performance guarantees. Ordinary expressibility with a hand-built dictionary is not a claim of built-in support. |

No changes to main, deployment, or PR #5.
