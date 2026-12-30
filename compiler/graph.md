# The graph of a checked program

The question this graph answers is “what did the checker need to know for this call?” A definition can give different answers for different inputs. For example, in `test/wasm/effects.fri`, `work(1)` gives an `Int` and asks for `Ask` and `Tell`. Its caller `run(1, 10)` answers both, so only `Print` leaves that call.

- `known.fri` records each request for another definition as a `Called` with the key of the requested work and the source span of the call.
- `whole.fri` works out an `Entry` for each definition, its captured types and its argument types. Keeping the key separate from the answer lets recursive calls refer back to a node while its answer is still being worked out.
- `report.fri` follows the final calls from the entry points. An earlier round may have asked about types that no longer occur. Only the entries still reachable are kept in `checked.Checked`.
- `graph.fri` gives those entries short numbers for one drawing. Different calls can have the same printed label. In particular, a nested function is shown under its enclosing definition and may capture different values.

The linker has a separate job. A call through a label may need a dispatch function, and the runtime provides helpers that have no call in the source. The linker follows the symbols in `pieces.fri` from `main`. Using the checker's edges alone would miss those dependencies and could include tests in the executable.

One [embedding experiment](embedding.md) would start the graph at an exported function with argument types supplied by its host.

## What would survive an edit?

[Unison identifies definitions by their contents](https://www.unison-lang.org/docs/language-reference/hashes/) and keeps names separately. Rostfri's work keys include file names and parser-assigned expression numbers. Inserting a definition earlier in a file can change the keys. Persisting the current keys would also let an edit to a body keep the same key and return a stale answer.

A first experiment would give **resolved definitions** an identity before checking calls. Keep the source text, locations and display names separately for diagnostics. Represent local variables by their binding positions and external references by the identities they resolve to. Include semantic names such as record labels and external effect names. Keep distinct named types distinct even when their layouts agree. For mutually recursive definitions, identify the group together and address each member within it.

Start with pure functions and compare every reused answer with a clean check. A comment, a changed local variable name or an unrelated definition inserted above a function should preserve its identity. Changing an operator or the definition it calls should change it. Also test a pair of functions that call each other.

A cache of checked answers needs more than the definition identity. It needs the captured and argument types, the language and library version, and dependencies on type declarations, effects and label lookup. The current graph records calls only. Answers involving mutable places also depend on the contents inferred in `known.All`. Recompute those until those reads and writes can be tracked. No answers are reused between builds today.
