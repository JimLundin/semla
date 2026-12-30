# A codebase of definitions

The design is a database of definitions. Its graph is the codebase. A definition is a value, type or effect together with its resolved references. A namespace gives it a name. One definition can have several names, several presentations and many checked calls.

Text is an editable view. An editor can ask for a function, its callers and the types they use, then display those definitions together. The same definition can appear in another view. The formatter chooses a spelling and records how each range maps back to the definition. A reader can also navigate directly from a call to its target without opening a document.

Today Rostfri loads documents into memory and rebuilds its indexes on each run. The checker and linker already follow graphs. [The definition experiment](definitions.fri) builds a third graph for a subset of values. There is no persistent database or reuse between builds yet.

## The data model

Suppose `double = n -> n + n` is published as `prices.double`. A second namespace could bind `twice` to the same definition. A rename changes a binding. Changing the body creates a new definition. Each caller that adopts the change gets a new version because its resolved reference changed. Other callers can keep using the previous version.

The database owns history. A revision records its parents and the namespace bindings visible together. An edit resolves names against a chosen revision, writes the new definitions and advances those bindings in one transaction. Old revisions still reach the old definitions. Two edits to the same name can be compared by following their targets. An export to text is optional. Reading, comparing, restoring and sharing revisions must work without a Git checkout.

Keep the information needed to recreate a view, including names, comments and documentation, separately from the identity of a definition. A check can be recomputed from a revision and its entry points. Discarding inferred results or generated Wasm must leave the complete codebase and its history intact.

| Record | What it relates | How long it matters |
| --- | --- | --- |
| Definition | A kind and a body with ordered references to other definitions. Local uses point to binders. | As long as the body and its resolved dependencies agree |
| Revision | Parent revisions and a snapshot of namespace bindings | While retained in history |
| Namespace binding | A namespace revision, name and visibility to a definition | Until a rename, move, export change or edit |
| Source occurrence | A document revision and span to a definition and a position in its body | Until that document changes |
| Entry point | A role such as `main` or a test, a definition and input types | For the requested check or build |
| Checked call | A definition with captured and argument types to a result type, failures and effects | Within a check today |
| Pattern and body | A subject, a result channel, disjoint tests, bindings and a body | Part of the semantic definition, proposed for the identity model |
| Coverage check | A checked call and arm group, the alternatives tested and any missing case | While the patterns and the possible inputs agree |
| Dispatch plan | Checked patterns and input types to tests, projections and targets | Derived for a particular backend |
| Call edge | A caller, call site and callee, each call with its own types | Within the final reachable calls |
| Lint finding | A rule and an occurrence, with evidence from the checked calls | For these entry points and rules |
| Wasm piece | A generated function and the symbols, layouts and imports it needs | For the selected backend and runtime |

These are the relationships a store would need to preserve. The current importer still uses module names derived from paths. The current checker uses them in type and call keys too. A move is safe for identity only when name resolution still finds the same definitions.

## Inspect a definition

[Unison keeps names separate from content](https://www.unison-lang.org/docs/language-reference/hashes/). Rostfri's first experiment compares rooted, ordered graphs. It runs after name validation, before any call needs a type. It can inspect a function that nobody calls, even in a namespace without a `main`.

After [building the tools](../README.md#bootstrapping), run this from the project root.

```sh
cd compiler
printf '../test/wasm/fib\nfib\n' | "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref \
  ../host/run.mjs ../_build/bootstrap/identity.wasm
```

The first line selects a source to import. The second selects a definition, defaulting to `main`. Here is the result for `fib = n -> if n < 2 then n else fib(n - 1) + fib(n - 2)`.

```text
rostfri-terms-v1
@0 = (fn 1 (if (< $0 2) $0 (+ (call @0 (- $0 1)) (call @0 (- $0 2)))))
```

- `$0` is the first binding in scope. Renaming `n` leaves it alone. Changing which variable a closure captures can change the binding number.
- `@0` is the selected definition. Each target gets a number the first time a reference mentions it, before its body is visited. Both recursive calls point back to the same node. This also allows two functions to refer to each other.
- The identity under test is the entire graph rooted at `@0`. Numbers are local to this view. Node sharing matters, so splitting one helper into two identical copies can change the graph. This experiment makes no claim that two programs with the same behavior have the same identity.

[The tests](../host/identity.sh) compare edits within the current model. Layout, comments, unrelated declarations, import spelling, moves and consistent renames preserve the graph. Changing an operator in a dependency changes it. Formatting and linting govern how we write and review code. Neither formatted text, diagnostic wording nor Wasm bytes supply identity.

[The reader](definitions.fri) handles literals, simple parameters and local bindings, closures, calls, arithmetic, comparisons and `if` with `else`. It refuses unsupported dependencies, including effects, record labels and pattern matching. A successful inspection says nothing about whether the definition type checks. The versioned text is for inspecting the model. Keep it out of persistent caches until the encoding, treatment of sharing and version transitions are settled.

## What the checker adds to the graph

Consider one definition with two uses.

```text
Price: (.amount -> Int, .twice = .amount * 2)
Count: (.twice -> Int)
Note: (.text -> String)
Item: (.value -> { Price, Note })

double = value -> value.twice
measure = item -> item {
    Item(.value -> Price) -> double(item.value)
    Item(.value -> Note)  -> item.value.text.len
}
```

The body of `double` requires a readable `.twice`. Its caller may add requirements on the result, the failures it handles and the effects it answers. The current checker follows concrete calls from the entry points. Calling `measure` with an `Item` and also calling `double(Count(.twice = 9))` produces these entries in [the checked graph](graph.fri).

| Checked call | Inferred result | Where the result comes from |
| --- | --- | --- |
| `measure(Item)` | `Int` | Both arms give an integer. Only the price arm calls `double`. |
| `double(Price)` | `Int` | A call to `Price.twice(Price)` computes the result. |
| `double(Count)` | `Int` | Reading the stored field requires no call. |

A separate, more general signature could express the requirement on `.twice` and relate the result to that label's type. Inferring one such signature for every definition is still a design question. In `measure`, the requirement on `.twice` belongs to the price arm alone. Combining all label uses into one list of requirements on the input would incorrectly require a note to have that label too.

[Each entry](whole.fri) currently keeps the outcome, calls, diagnostics and lint observations for one set of input and captured types. The narrowing of `item.value` lives in the [checker's environment](checker.fri) while checking an arm. A source occurrence can have several different types across checked calls. A stored refinement should therefore identify the checked call, the arm and the path from the local binder. The checked result can point back to the definition without making the definition's identity depend on a particular inference algorithm.

For incremental compilation, record the facts a check relied on, including stored field types, resolved computed labels and the set of alternatives covered. Adding `Count` to the declared union of `Item.value` invalidates the coverage result for `measure` even though no code calls a new method. Changing the arithmetic of `Price.twice` requires generating new code for it. If its checked contract and the other facts used by `double` are unchanged, a future compiler could reuse the caller's type check. An optimizer that inlines the arithmetic would also depend on the body. Today each invocation checks from scratch.

### Where a missing case belongs

Widening `Item.value` to `{ Price, Note, Count }` is a valid edit. The arm group inside `measure` now leaves one possibility uncovered. Its coverage check depends on the alternatives of `Item.value`. That dependency explains why the error appeared. The group identifies where to fix it.

In the self-hosted compiler, both `item { … }` and `item.value { … }` point at the opening brace. Two calls with an `Item` produce one gap. The repair for the first form is `Item(.value -> Count) -> double(item.value)`. A specific input that falls entirely outside the accepted domain, such as `large_price(Small)` for `large_price = (Large) -> 27`, remains a call error.

In the database the diagnostic should refer to the checked call and the group within its definition. A view maps that group to the brace or highlights the group itself. A change of layout only changes this mapping.

## Where the arm lookup belongs

Consider `item { Item(.value -> Price) -> item.value.twice, Item(.value -> Note) -> 0 }`. The semantic definition needs the subject, the nominal references to `Item`, `Price` and `Note`, the label `value`, and a body for each disjoint case. Field order, source positions and the layout numbers chosen by a linker are incidental. A named remainder binds the complement of the explicit cases at its node. Dropping a binding or changing a field projection can change the body that a value reaches.

The [checker](checker.fri) and [coverage analysis](cover.fri) use those patterns to narrow stored fields and reject overlaps. Each shared body gets only facts that hold for all alternatives. The [emitter](emit.fri) derives a lookup for this build. Dense tags use a branch table, sparse literals use balanced comparisons, and a selected choice can dispatch on its payload. For structural cases the emitter checks for a unique complete row before entering a body. A second hit is an error. A missing hit goes to the remainder if there is one.

A future store could share the checked tests and projections between tools. The shape of the generated lookup can change without changing the definition. The current identity experiment still declines definitions with arms. Canonicalizing these will require resolved nominal references, ordering disjoint alternatives independently of their source order and preserving which binders each body uses.

## Check a call and build a program

In [the effects example](../test/wasm/effects.fri), `work(1)` gives an `Int` and asks for `Ask` and `Tell`. Its caller `run(1, 10)` answers both, so only `Print` leaves that call. The same definition of `work` has another checked call with input `2`.

1. [The checker](known.fri) records a request as a `Called` with a work key and source span. [The whole-program check](whole.fri) works out an `Entry` for that key. Recursive calls can refer back to an entry while its answer is being worked out.
2. [Reporting](report.fri) follows the final calls from the roots. Earlier rounds can leave entries for types nobody asks about any more. Only the reachable entries remain in [the checked program](checked.fri).
3. [The graph drawing](graph.fri) gives these entries short numbers for one drawing. [The linter](lint.fri) groups observations by rule and source occurrence. For example, a fallback can be needed for one set of arguments even when another call always succeeds.
4. [The linker](link.fri) starts at the checked `main` and follows [Wasm symbols](pieces.fri). It includes dispatch functions and runtime helpers that have no source call. A test alone cannot pull code into the executable.

[Typed host calls](embedding.md) could add other roots. A persistent store would also need to distinguish nominal types with the same layout and preserve semantic names such as labels and external effects.

## Before reusing a check

A work key includes module names and parser-assigned expression numbers. Inserting another definition can change the key. Editing a body can also leave the key unchanged. Reusing an answer under that key could silently accept a type error.

A reusable answer needs the definition identity, captured and argument types, language and library versions, and dependencies on type declarations, effects and label lookup. The current call edges alone cannot establish those dependencies. Recompute answers involving mutable places until reads and writes in `known.All` can be tracked. Compare proposed reuse with a clean check on the same inputs, including failures, effects and diagnostics.
