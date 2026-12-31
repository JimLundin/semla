# A codebase of definitions

The design is a database of definitions. Its graph is the codebase. A definition is a value, type or effect together with its resolved references. A namespace gives it a name. One definition can have several names, several presentations and many checked calls.

Text is an editable view. An editor can ask for a function, its callers and the types they use, then display those definitions together. The same definition can appear in another view. The formatter chooses a spelling and records how each range maps back to the definition. A reader can also navigate directly from a call to its target without opening a document.

The [published checkpoint](bootstrap.md#start-from-the-initial-save) holds all Semla modules at a reviewed save. To see a module in the shared editor, use `host/project show MODULE`. Its reader rebuilds the toolchain from authored bodies, handles and the libraries pinned to that save. The [offline recovery test](../host/recovery-test.mjs) edits and rebuilds the compiler in a copy and brings the original body back as a new save.

The [SQLite store](../host/codebase.sql) can also hold individual snapshots of the self-hosted compiler, its graph reader and their libraries as resolved nodes. The [bootstrap test](bootstrap.md#rebuild-from-the-graph) removes the input documents and rebuilds both tools. The reader (`compiler/restore`) supplies declarations and expressions directly to the same name checker, type checker, linker and Wasm writer as a document build. The [editor](program.md#what-is-stored) stores these same nodes and the editable presentation in a single Turso database. A save is the only revision number inside a program. `host/semla` checks and builds its graph directly.

## Try a stored definition

For a shared program, follow [the editor example](program.md#build-a-saved-graph). The separate `host/codebase` tool below is for standalone SQLite snapshots, including bootstrap builds.

After [building the tools](bootstrap.md), run these commands from the project root with Node 27. Set `NODE` to the executable name if needed. The example uses a temporary database. Put a real codebase somewhere you keep and back up, outside disposable build output.

```sh
work=$(mktemp -d)
db="$work/definitions.db"
host/documents.sh "$work/view"
host/codebase "$db" import demo.fib "$work/view/test/wasm/fib.semla"
host/codebase "$db" show demo.fib
host/codebase "$db" rename demo.fib examples.fibonacci
host/codebase "$db" list
host/codebase "$db" build examples.fibonacci "$work/fib.wasm"
host/codebase "$db" calls examples.fibonacci
host/codebase "$db" build demo.fib "$work/old.wasm" 1
"${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref host/run.mjs "$work/old.wasm"
```

Both revisions print `6765`. Revision 1 still has the name `demo.fib`. The rename in revision 2 changes only the namespace binding. `list`, `show`, `calls`, `contracts`, `infer` and `build` accept a final revision number, defaulting to the latest. Each build needs a fresh output path. Set `SEMLA_CODEBASE` to use a tool built outside `_build/bootstrap/codebase.wasm`.

`import` selects `main` by default. A final definition name selects a different root, even in a module without a main. The store captures that root and the definitions it references, including recursive references and imported helpers. Unrelated definitions, tests, comments and local names stay outside that snapshot. Import checks names and refuses unsupported terms before publishing a revision. A selected definition can be inspected without being executable. Building requires a root with the input pattern `()`. It validates earlier answers for reachable calls and checks the rest. Append `--clean` to a build to check every call again. A type error in a stored graph points to the term's position. The [integration test](../host/codebase-test.sh) exercises this after deleting the source.

To export an independent snapshot, use `host/codebase "$db" import-program demo.price shop.semla prices.price@1` with a closed local program. It copies the selected graph from save 1 with the libraries pinned at that save. Only the destination gets a new standalone revision. For a live server use `host/semla graph`, `check` or `build` with its address.

### What is persisted

- `expression` stores an operation and its scalar value. `operand` stores the ordered child expression IDs. The expression ID hashes the format tag, operation, value and ordered child IDs. Each reference is a placeholder in the expression and takes its target from a separate row. A definition's body is its root expression. Independent graphs can share bodies and their subexpressions.
- `definition` identifies a body with its resolved references. To calculate the ID of any member, the store starts at that member and numbers its reachable targets in order of first mention. It hashes the format tag and the resulting list of body IDs and ordered reference targets. Each member gets a number before the traversal follows its references, so self and mutual recursion work without unrolling. The ID also records whether two references reach the same member or distinct members with equal bodies. Changing a callee can change the caller's definition ID while leaving its body ID intact. Renumbering members in the enclosing graph preserves the definition ID.
- `graph` identifies the rooted graph in the compiler's wire format. `member` records each local slot, definition ID and starting preorder position. The selected root is slot zero. The `@N` in `show`, `calls` and `contracts` refers to the same stored slot. `reference` maps each member's reference placeholders in preorder to target slots in that graph. The [host](../host/codebase.mjs) reconstructs the exporter's (`compiler/archive`) preorder stream and checks the graph, expression and definition IDs when loading it. All three IDs hash UTF-8 JSON with SHA-256.
- [`graph_library`](../host/library.sql) links each loaded library module to a separate graph. Its `export` and `internal` nodes retain the names the compiler and host use. Native input fields keep their ABI order. For example, the host expects the path before the bytes in `Write_bytes!`. The program snapshot ID includes the sorted list of module names and graph IDs. Replacing a library changes that ID while leaving the user definition IDs intact.
- In a [standalone snapshot](../host/namespace.sql), `revision` and `binding` give a linear history of complete namespaces. Each import or rename commits in a transaction. Reimporting a changed dependency through one root leaves other bindings on the original graph. A historical build uses the current reader and the libraries captured at import. Importing, inferring or building upgrades a version 4 database to version 5 in place. To bring data from older versions, keep those databases and reimport the sources you need.
- `checked_call` points to a callee and a signature in the same expression store. A `call_edge` links one checked call to another. Its site is a `checked_occurrence`, which locates an expression within one member of a graph. Two uses can share an expression and still have different sites.
- `checked_target` resolves a local target in a callee or domain to a checked occurrence. Its key depends on the resolved definition, the position within that definition and the ordinal among members with that same definition ID. This keeps two nominal declarations with identical bodies distinct in one graph. Moving unrelated members leaves the target unchanged. The ordinal has meaning only among those copies.

New snapshots use `semla-graph-4` with a library manifest. Each module and the program body use the `semla-graph-3` node encoding. Older standalone format 3 snapshots still use installed library documents. Reimport the original definition to pin those dependencies. The graph keeps resolved operations, including generic declarations, defaults, computed labels, `This`, spreads, interpolations, nested patterns, effect requests and handlers. It does not preserve source layout, comments or local spellings.

The debug interpolation `{p:?}` prints the type name in the selected view. Renaming `Point` to `Position` keeps the graph ID and checked calls. Building the old save still prints `Point(.x = 4)`. A build of the new one prints `Position(.x = 4)`. This means a cache of final Wasm would also need the view's name mapping.

The compiler carries each name through the same slot permutation it applies to references. The editor caches the resulting links to handles in [`saved_type`](../host/saved-type.sql) and reads the spelling from the version selected by the save. A standalone export stores the spellings per revision and binding in [`binding_type`](../host/binding-type.sql). Only the linker needs those spellings. An older standalone snapshot that never stored them still displays its slot numbers until reimported.

A private field or method makes its scope part of the graph. Each affected module gets a fresh nominal empty sum as its scope marker. A `scoped` node links a member to that marker. The reader restores these links for the checker, so two modules can have identical private labels without granting access to each other. Their names and paths stay out of the graph. The marker carries no runtime value.

Alternatives can bind the same names in different positions. For example, in `{ One(.a = x, .b = y), Two(.a = y, .b = x) } -> x - y` the second pattern exchanges its two bindings. An `aligned` pattern stores a permutation from its binding positions to slots in the shared body. The compiler compares the possible numberings so that reversing the alternatives and renaming the locals preserve identity. It retains one body, including any captures.

A new graph still stores all its member slots and reference targets. The store traverses the reachable references of each member to calculate or verify its definition ID. A long chain of dependencies can take quadratic time in the number of members.

## Follow a type edit in SQLite

The [row model](core.md) gives a product and a sum the same kind of child. Each row of a declared type is an `expression` with kind `field`. Its value is the label or tag. One `operand` points to the row's domain. The parent expression has kind `product` or `sum`. Both can have zero operands. [SQLite schema](../host/codebase.sql)

Use this example (`test/selfhost/rows`) with the self-hosted tools. The commands create a new database and edit a disposable copy of the example.

```sh
work=$(mktemp -d _build/rows.XXXXXX)
db="$work/rows.db"
host/documents.sh "$work/view"
cp "$work/view/test/selfhost/rows.semla" "$work/rows.semla"
host/codebase "$db" import demo.price "$work/rows.semla"
host/codebase "$db" build demo.price "$work/price.wasm"
sed -i 's/Small, Large/Small, Medium, Large/' "$work/rows.semla"
host/codebase "$db" import demo.price "$work/rows.semla"
host/codebase "$db" import demo.nat "$work/rows.semla" Nat
host/codebase "$db" import demo.empty "$work/rows.semla" Impossible
host/codebase "$db" import demo.unit "$work/rows.semla" Unit
host/codebase "$db" show demo.nat
host/codebase "$db" calls demo.price 1
host/codebase "$db" build demo.price "$work/changed.wasm" 2
```

The last command should fail. Revision 1 prints `20`. In revision 2, `Box.size` can also hold `Medium`. The checker reports the gap at the arm group inside `price`. The [coverage query](#reusing-a-checked-call) locates that group in the stored graph. The database saves checked calls only for successful builds. Later imports add three type roots and leave the revised program in place.

The first query walks the two versions of the program. Slot 0 is `main`, slot 1 is `price`, slot 2 is `Box` and slot 3 is `Size`. Only the body in slot 3 changes. The new definition of `Size` changes the resolved identity of every member that reaches it.

```sql
SELECT b.revision, m.slot, m.position,
       substr(m.definition, 1, 8) AS definition,
       substr(d.body, 1, 8) AS body, e.kind
FROM binding AS b
JOIN member AS m ON m.graph = b.graph
JOIN definition AS d ON d.id = m.definition
JOIN expression AS e ON e.id = d.body
WHERE b.name = 'demo.price' AND b.revision IN (1, 2)
ORDER BY b.revision, m.slot;
```

The next query follows the declaration of `Size` to its rows. The same field IDs appear for `Small` and `Large` in both revisions. All three choices have the same payload ID because all three carry the empty product.

```sql
SELECT b.revision, entry.slot, field.value AS choice,
       substr(field.id, 1, 8) AS field, substr(payload.child, 1, 8) AS payload
FROM binding AS b
JOIN member AS m ON m.graph = b.graph AND m.slot = 3
JOIN definition AS d ON d.id = m.definition
JOIN operand AS domain ON domain.expression = d.body
JOIN operand AS entry ON entry.expression = domain.child
JOIN expression AS field ON field.id = entry.child
JOIN operand AS payload ON payload.expression = field.id
WHERE b.name = 'demo.price' AND b.revision IN (1, 2)
ORDER BY b.revision, entry.slot;
```

For `Nat`, the payload of `Succ` points to a `ref` expression. The only reference in that graph has `member = 0`, `ordinal = 0` and `target = 0`. The edge points back to the declaration itself. No expression contains a copy of the declaration.

### Anonymous unions

In the menu example (`test/selfhost/choice_payloads`), `Special{ Tea, Coffee }` adds one choice to `Order`. Its payload can be a value of either existing type. The `field` named `Special` points to a `union` with two operands. Each operand points directly to a domain. A product field such as `.drink -> { Tea, Coffee }` uses the same representation.

Both operands here use the same `ref` expression. Their positions in the definition give them separate entries in `reference`, so the checker can distinguish `Tea` from `Coffee` even when their product bodies are identical. Swapping the alternatives preserves the graph ID. Replacing both alternatives with references to `Tea` changes the graph because those references now share one target.

The compiler (`compiler/canonical`) first orders alternatives by their local shape, using the shapes of the declarations they mention. When two alternatives tie, the compiler compares the rooted graph. It starts with the root in its own group. Each pass splits groups whose bodies differ, sorting union members and alternatives within each arm along the way. Recursive references can stay in the graph throughout.

When two declarations still look alike, the compiler examines where each one is used. For example, a separate `.special -> Tea` field distinguishes `Tea` from `Coffee`. If a group remains tied, the compiler tries labelling a member separately and compares the resulting graphs. It can skip a labelling when swapping the two members leaves the graph unchanged. Large groups with many symmetries can make this search expensive.

A dependency with a tie also gets a turn as the root. The compiler orders its body using only the definitions it reaches, then translates its references back to the surrounding graph. For example, `Recipe: (.ingredient -> { Tea, Recipe })` has the same definition ID when imported directly and through `Menu: (.recipe -> Recipe)`. The extra traversal costs time on large dependency chains. The final pass assigns slots in order of first reference. SQLite keeps each reference occurrence.

This ordering applies when importing a graph. Earlier SQLite revisions retain their original IDs. Importing an old definition again can give it a new ID if its original ordering differed. Builds of either revision use the current [map ordering](core.md#which-order-matters).

```sh
work=$(mktemp -d _build/menu.XXXXXX)
db="$work/menu.db"
host/documents.sh "$work/view"
host/codebase "$db" import menu "$work/view/test/selfhost/choice_payloads.semla"
host/codebase "$db" show menu
host/codebase "$db" build menu "$work/menu.wasm"
```

The view shows `Special{ @6, @5 }` for this root. Writing `Special({ Tea, Coffee })` or `Special{ Coffee, Tea }` gives the same graph ID. The empty union `{}` still uses the zero-operand `sum` node. Braces around a single type resolve to that type.

## Inspect an inferred call

The compiler adapter (`compiler/inferred`) translates each reachable call into two expressions. A `closure` pairs a target with the domains of captured bindings. A `signature` has four labelled rows. For a function with one input, the `input` row points directly to its domain. Both `f()` and `f(())` pass the empty product. The other rows describe the normal result, possible failures and effects. A call number only links observations within one check.

The `result` and `failures` rows both point to domains. A function that can only fail with text has `{}` as its result and `String` as its failure domain. A successful function that cannot fail has `{}` in the failure row. A plain `?` carries `()`. The store sorts inferred union members and effects by expression ID because their order has no meaning. For declared sums, the compiler orders choices by tag before it numbers them for checking and linking.

For example, `host/codebase "$db" calls demo.price 1` prints this view of the first revision.

```text
demo.price: () -> () ! Print
@1: @3 -> Int
```

The [renderer](../host/signatures.mjs) reads the binding and the stored nodes. It can run with the compiler and the original documents removed. Here `@1` refers to `price` and `@3` refers to `Size`. To inspect what the checker found, follow each signature row to its domain.

```sql
SELECT c.root, field.value AS channel, domain.kind,
       substr(domain.id, 1, 8) AS domain_id
FROM binding AS b
JOIN checked_call AS c ON c.graph = b.graph
JOIN operand AS row ON row.expression = c.signature
JOIN expression AS field ON field.id = row.child
JOIN operand AS payload ON payload.expression = field.id
JOIN expression AS domain ON domain.id = payload.child
WHERE b.revision = 1 AND b.name = 'demo.price'
ORDER BY c.root DESC, row.slot;
```

For `main`, the `input` and `result` rows share the empty product. The empty sum in `failures` means no failure can escape. For `price`, the `input` row points to a `target` that resolves through `checked_target` to the declaration in slot 3. A recursive type can refer back to its declaration without copying its body. An input that is itself a closure retains both the target and its captures. For example, `make = fee -> n -> fee + n` called with `5` and `6` produces two distinct closures over one function body. Where the checker knows the individual values of a finite map, the input keeps each key and its value domain even when the view summarizes them as `{ 200, 201 } -> String`.

A narrowed choice domain is stored as a `subset` with a reference to its owner and the selected tags. A tag can carry another subset. In [the order example](core.md#nested-alternatives), the `Drink` tag points to the subset of `Size` containing `Medium` and `Large`. The call view prints `Drink{ Large, Medium }`. Both owner references remain in the database. A checked product field can also carry a subset. Incremental builds recheck calls with these refinements.

The compiler can change how it reaches an answer. Its work keys and intermediate rounds stay inside the check. A successful build replaces the graph's observations in a transaction. Deleting its call and occurrence records also removes the target links, queries, reads and call edges. Shared expressions remain available to definitions and other checks. The store does not yet collect unreachable expressions. The [incremental checker](#reusing-a-checked-call) can reuse answers on later builds.

## Inspect a structural contract

```sh
work=$(mktemp -d)
db="$work/definitions.db"
printf '%s\n' 'size_of = box -> box.size' > "$work/size.semla"
host/codebase "$db" import size_of "$work/size.semla" size_of
host/codebase "$db" contracts size_of
```

```text
size_of: (.size -> T, ...) -> T
```

An input must store a `.size` field. Each application gives `T` the domain of that field and returns the same `T`. Another product can give `T` a different domain. The [open tail](core.md#what-remains-in-a-row) `...` allows additional fields. The printed notation describes the generated contract and introduces no source syntax.

The self-hosted compiler derives these contracts from resolved bodies. A path starts at the function input. Selecting a stored field extends its path. Local aliases preserve the path. At a direct call, the compiler substitutes the argument paths into the callee's requirements and result. For example, `outer = envelope -> size_of(envelope.box)` derives `(.box -> (.size -> T, ...), ...) -> T`. A result product can carry independent domains, as in `both = (.left = a, .right = b) -> (.left = size_of(a), .right = size_of(b))`, where `.left` and `.right` can hold different types. A required projection still counts when its value is discarded. Inference (`compiler/contracts`)

A closed product pattern lists every row. A projection or a pattern ending in `...` leaves an anonymous tail. Returning the remainder of `(.x = x, ...rest)` instead gives `(.x -> T, ...R) -> (...R)`, where both occurrences of `R` refer to the same rows. A match that fails on named choices and returns its remainder derives a sum contract, such as `{ @1.Small, ...R } -> { ...R } ?`. The member reference identifies the nominal owner of the excluded choice.

`general_contract` links a graph member to a shared `contract` expression. The expression contains required stored-label paths and the result. It contains no nominal owners, definition names, concrete domains or compiler work keys. The member supplies the resolved body, and `contract_dependency` links its summary to the summaries of direct callees used during inference. Equivalent direct and composed projections can share the same contract node. [Contract tables](../host/contracts.sql)

After a successful concrete check, the compiler binds the contract's paths using the checked inputs and verifies the instantiated result against the checked result. `contract_application` links that call to a node containing the contract and its concrete bindings. A path explored only to reach a nested field contributes the existence of its intermediate stored labels. The terminal domain contributes a binding. A path returned as a value also contributes its domain, even when a longer path is required. An extra field can leave the general contract and application node intact while the concrete checker rechecks the changed nominal input. A different required domain changes the binding. A missing required field is still reported by the concrete checker and yields no application. Application validation (`compiler/contract_wire`)

The pass is limited to parameters, stored projections, local bindings, certain closed product expressions and direct acyclic calls through this same subset. It stops when substitution exceeds its work limit. Coverage, effects, failure, mutable operations, indirect calls and recursion use the concrete checker. Computed labels can have effects or fail. The compiler tests stored-label requirements using the stored fields of the concrete receiver. It can omit an application when it cannot validate that requirement or the result. Contract records do not authorize reuse of a concrete check or determine Wasm layouts.

`contracts` reads the stored view without the compiler or source files. Import and build derive the contract records. `host/codebase "$db" infer size_of` regenerates them from the authored graph, even when the root has no callers. Deleting the graph's `general_contract` rows with foreign keys enabled discards its summaries, dependencies and applications. A successful build regenerates the applications. Shared expression nodes remain in the store.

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
| Checked call | A definition with captured and argument types to a result type, failures and effects | Shared expressions reachable from the last successful check of that graph |
| Structural contract | Input paths and required stored labels to a result expressed in terms of their domains | Shared expressions derived from resolved function bodies |
| Pattern and body | A subject, a result channel, disjoint tests, bindings and a body | Part of the resolved definition |
| Coverage check | A checked call and arm group, the alternatives tested and any missing case | While the patterns and the possible inputs agree |
| Dispatch plan | Checked patterns and input types to tests, projections and targets | Derived for a particular backend |
| Call edge | A caller, call site and callee, each call with its own types | Retained for stored graphs until the next build |
| Lint finding | A rule and an occurrence, with evidence from the checked calls | For these entry points and rules |
| Wasm piece | A generated function and the symbols, layouts and imports it needs | For the selected backend and runtime |

This table includes the intended model beyond the current SQLite schema. The current importer still uses module names derived from paths. The current checker uses them in type and call keys too. A move is safe for identity only when name resolution still finds the same definitions.

## Inspect a definition

[Unison keeps names separate from content](https://www.unison-lang.org/docs/language-reference/hashes/). Semla compares rooted graphs after putting unordered parts in a canonical order. It runs after name validation, before any call needs a type. It can inspect a function that nobody calls, even in a namespace without a `main`.

After [building the tools](../README.md#bootstrapping), run this from the project root.

```sh
cd compiler
printf '../test/wasm/fib\nfib\n' | "${NODE:-node}" --stack-size=30000 --wasm-wasmfx --wasm-stringref \
  ../host/run.mjs ../_build/bootstrap/identity.wasm
```

The first line selects a source to import. The second selects a definition, defaulting to `main`. Here is the result for `fib = n -> if n < 2 then n else fib(n - 1) + fib(n - 2)`.

```text
semla-terms-v3
@0 = (fn $ (if (< $0 2) $0 (+ (apply receiver @0 (- $0 1)) (apply receiver @0 (- $0 2)))))
```

- `$0` is the first binding in scope. Renaming `n` leaves it alone. Changing which variable a closure captures can change the binding number.
- `@0` is the selected definition. Each target gets a number the first time a reference mentions it, before its body is visited. Both recursive calls point back to the same node. This also allows two functions to refer to each other.
- The identity under test is the entire graph rooted at `@0`. Numbers are local to this view. Node sharing matters, so splitting one helper into two identical copies can change the graph. This experiment makes no claim that two programs with the same behavior have the same identity.

[The tests](../host/identity.sh) compare edits within the current model. Layout, comments, unrelated declarations, import spelling, moves and consistent renames preserve the graph. Changing an operator in a dependency changes it. Formatting and linting govern how we write and review code. Neither formatted text, diagnostic wording nor Wasm bytes supply identity.

### Applications

Functions, value applications, signatures and contracts have [one input](core.md#one-input-per-function), so none of them records a count. `f()` and `f(())` have the same input node. Selecting `clock.now` and applying `clock.now()` remain distinct. The latter also supplies the empty product to the selected value.

A function records its input pattern and body. A labelled product pattern has labelled operands. The compiler visits labelled fields in label order before numbering the bindings. The contract checker can derive field requirements from these bindings.

The graph uses one `apply` operation. Operand zero is the receiver. A scalar of `label:size` selects the label `size` from that receiver and has zero input operands. An application or an external effect request records its input expression after the receiver. For example, `order.size` selects by label and `price(Small)` applies a value selector. The checker resolves the latter as a function call or a map lookup.

The scalar `receiver` evaluates the receiver before the inputs and requires successful operands. The scalar `inputs` evaluates the inputs before the receiver and forwards operand failures, short-circuiting when there is no value to apply. A pipe can use `receiver` when its receiver is a known function, an external effect or an already bound value, and its inputs are provably simple and total. The proof is conservative. It excludes label reads, computed calls and potentially failing arithmetic. The wire order always puts the receiver in slot zero for traversal and occurrence numbering. The scalar determines evaluation order.

When a pipe refers to a named definition, the editor keeps the original evaluation order in the authored body. The compiler can prove the shorter form when it selects a root at a particular save. For example, editing `f = x -> x + 1` to `f = make(2)` leaves the caller `40 |> f` unchanged. The new graph must account for evaluating `make(2)` even if the caller was last edited when `f` was a plain function.

An appended `!` preserves the application's effect permission. The `match` node keeps a subject and separate value, failure and effect arms. An external effect keeps its module and operation. A local request and its handler refer to the same effect declaration, whose signature is part of the graph. Renaming that declaration preserves the references. A receiver-first application of a label selection retains the direct method context. An inputs-first application evaluates the target as a value and uses the checker rules for that context. Definition reader (`compiler/definitions`) · Graph reader (`compiler/restore`)

The same authored graph drives concrete checking and structural contract inference. Checked signatures, reads, call edges and contract applications remain derived records. Local effects in checked signatures point back to graph members.

A standalone value arm group has the same term as a function that takes one input and immediately dispatches on it. Inspection happens before type checking.

## What the checker adds to the graph

Consider one definition with two uses.

```text
Price: (.amount -> Int, .twice = .amount * 2)
Count: (.twice -> Int)
Note: (.text -> String)
Item: (.value -> { Price, Note })

double = value -> value.twice
measure = item -> item |> {
    Item(.value -> Price) -> item.value |> double
    Item(.value -> Note)  -> item.value.text.len
}
```

The body of `double` requires a readable `.twice`. Its caller may add requirements on the result, the failures it handles and the effects it answers. The current checker follows concrete calls from the entry points. Calling `measure` with an `Item` and also calling `double(Count(.twice = 9))` produces these entries in the checked graph (`compiler/graph`).

| Inferred signature | Where the result comes from |
| --- | --- |
| `measure: Item -> Int` | Both arms give an integer. Only the price arm calls `double`. |
| `double: Price -> Int` | The computed label has signature `Price.twice: Price -> Int`. |
| `double: Count -> Int` | Reading the stored field requires no call. |

The [structural contract for a stored label](#inspect-a-structural-contract) describes the second call to `double`. The computed label in `Price` is resolved during concrete checking. In `measure`, the requirement on `.twice` belongs to the price arm alone. Combining all label uses into one list of requirements on the input would incorrectly require a note to have that label too.

Each entry (`compiler/whole`) currently keeps the outcome, calls, diagnostics and lint observations for one set of input and captured types. The narrowing of `item.value` lives in the checker's environment (`compiler/checker`) while checking an arm. A source occurrence can have several different types across checked calls. A stored refinement should therefore identify the checked call, the arm and the path from the local binder. The checked result can point back to the definition without making the definition's identity depend on a particular inference algorithm.

The subunion example (`test/selfhost/subunion`) has one application, `response.code |> f`, inside an arm that accepts `{ Ok, Created }`. The graph has two checked calls of `label`. With the function argument it follows an edge to `describe: { Created, Ok } -> String`. With the map argument the checker (`compiler/calls`) looks up the two keys and joins the types of just those rows. The stored input preserves the keys and their individual domains. Tracking which rows the lookup actually read is still work for incremental checking. The definition can keep a single application in both cases.

For incremental compilation, record the facts a check relied on, including stored field types, resolved computed labels and the set of alternatives covered. Adding `Count` to the declared union of `Item.value` invalidates the coverage result for `measure` even though no code calls a new method. Changing the arithmetic of `Price.twice` requires generating new code for it. The store can already reuse the caller of a direct function whose outcome stays the same. Computed labels still need the full check. An optimizer that inlines the arithmetic would also depend on the body.

### Where a missing case belongs

Widening `Item.value` to `{ Price, Note, Count }` is a valid edit. The arm group inside `measure` now leaves one possibility uncovered. Its coverage check depends on the alternatives of `Item.value`. That dependency explains why the error appeared. The group identifies where to fix it.

In the self-hosted compiler, both `item |> { … }` and `item.value |> { … }` point at the opening brace. Two calls with an `Item` produce one gap. Add `Item(.value -> Count) -> item.value |> double` to the first group to cover `Count`. A specific input that falls entirely outside the accepted domain, such as `Small |> large_price` for `large_price = { Large -> 27 }`, remains a call error.

In the database the diagnostic should refer to the checked call and the group within its definition. A view maps that group to the brace or highlights the group itself. A change of layout only changes this mapping.

## Where the arm lookup belongs

Consider `item |> { Item(.value -> Price) -> item.value.twice, Item(.value -> Note) -> 0 }`. The semantic definition needs the subject, the nominal references to `Item`, `Price` and `Note`, the label `value`, and a body for each disjoint case. Field order, source positions and the layout numbers chosen by a linker are incidental. A named remainder binds the complement of the explicit cases at its node. Dropping a binding or changing a field projection can change the body that a value reaches.

The `compiler/checker` and coverage analysis (`compiler/cover`) use those patterns to narrow stored fields and reject overlaps. Each shared body gets only facts that hold for all alternatives. The emitter (`compiler/emit`) derives a lookup for this build. Dense tags use a branch table, sparse literals use balanced comparisons, and a selected choice can dispatch on its payload. For structural cases the emitter checks for a unique complete row before entering a body. A second hit is an error. A missing hit goes to the remainder if there is one.

An inline group evaluates its subject once. Failure arms receive the failures the subject returns, and an effect arm supplies an answer before the subject continues. An explicit `?` still passes the failure out of the enclosing function. Applying the group inline adds no call to a function for the dispatch itself. Applying a standalone arm group through a variable adds a call to that function.

A future store could share the checked tests and projections between tools. The shape of the generated lookup can change without changing the definition. Each stored channel orders its arms independently. A pattern stays paired with its body and its remainder flag. Duplicate alternatives survive import so the checker can report overlaps.

## Check a call and build a program

In the effects example (`test/wasm/effects`), `work(1)` gives an `Int` and asks for `Ask` and `Tell`. Its caller `run(1, 10)` answers both, so only `Print` leaves that call. The same definition of `work` has another checked call with input `2`.

1. The checker (`compiler/known`) records a request as a `Called` with a work key and source span. The whole-program check (`compiler/whole`) works out an `Entry` for that key. Recursive calls can refer back to an entry while its answer is being worked out.
2. Reporting (`compiler/report`) follows the final calls from the roots. Earlier rounds can leave entries for types nobody asks about any more. Only the reachable entries remain in the checked program (`compiler/checked`).
3. The graph drawing (`compiler/graph`) gives these entries short numbers for one drawing. The linter (`compiler/lint`) groups observations by rule and source occurrence. For example, a fallback can be needed for one set of arguments even when another call always succeeds.
4. The linker (`compiler/link`) starts at the checked `main` and follows Wasm symbols (`compiler/pieces`). It includes dispatch functions and runtime helpers that have no source call. A test alone cannot pull code into the executable.

[Typed host calls](embedding.md) could add other roots. Stored graphs distinguish two nominal types with the same layout by their member slots. Labels and external effects keep their semantic names.

## Where optimization belongs

A later pass can specialize a checked graph for given inputs and fold expressions whose results are known. The residual graph contains the work that still depends on runtime inputs, failure paths, effects or other facts the pass cannot establish. Recursive computations can be left in place. A compiler needs a stopping rule even for pure programs. There is no requirement to find a unique smallest representation.

For example, a finite function may have a known domain. Listing those keys can be possible before the result of any arm is known. Precomputing all the answers requires additional evidence about evaluation, termination, failures and effects. The original definition, its identity and the history of edits remain available regardless of which optimization a particular backend chooses. No folding pass runs in the store today.

## Reusing a checked call

Consider `price: Size -> Int` in the [example above](#follow-a-type-edit-in-sqlite). Changing `20` to `21` changes the body of `price` and the resolved identity of its caller. The caller still passes a `Size` and receives an `Int`. The compiler checks the new body of `price`, validates the caller's previous answer and generates Wasm that prints `21`.

Four relations explain that decision.

- `checked_query` identifies a candidate by context and input domains. The context covers the body, the role of each reference, the codebase tool and the library manifest. For older unpinned graphs it includes the installed library. A direct function reference contributes its input form. A type reference contributes its resolved target. The checker's temporary work keys stay inside one build.
- `call_edge` records each request in evaluation order. Following the edge to the child's signature gives the argument domains and the outcome the caller saw. The [store](../host/incremental.mjs) locates the site relative to the caller's body and resolves the reference in the current graph. That allows slots to move between revisions.
- `checked_read` records the subject and answer at a graph occurrence. A label read connects the receiver to the selected domain. A coverage check connects the domain examined by a value arm group to `()` on success. The group itself holds the patterns. A failed check reports a diagnostic and publishes no new answers.
- `query_type` links each reusable call to the declarations reachable through its references, inputs, outcomes, reads and direct call signatures. The store checks these links, including distinct occurrences of otherwise identical nominal declarations. Unrelated declarations can change independently.

The `proof` column is a checksum of the context, signature, reads, ordered dependencies and resolved declaration links. A missing edge or changed observation prevents reuse. The adapter (`compiler/previous`) restores eligible requests using current graph positions. The solver (`compiler/whole`) starts at the entry point. For a matching request it asks each dependency for its current answer. A different result, failure domain or effect set makes the solver check the caller again. An unchanged answer lets it stop propagating that edit. Name checking, reporting, linking and Wasm generation still run. The `reused` flag describes the last successful build of that graph.

Use this query on the database above to follow the subject of the coverage check back to its label read.

```sql
SELECT c.number, c.reused, r.kind, r.site,
       substr(r.subject, 1, 8) AS subject,
       substr(r.answer, 1, 8) AS answer
FROM binding AS b
JOIN checked_call AS c ON c.graph = b.graph
JOIN checked_read AS r ON r.graph = c.graph AND r.caller = c.number
WHERE b.revision = 1 AND b.name = 'demo.price'
ORDER BY r.site;
```

The `answer` of the label read and the `subject` of the coverage check share the same ID. Both refer to `Size`. Adding `Medium` changes that declaration. The diagnostic points to the `site` of the coverage check. With the single-input graph above the label read is at node 6 and the arm group is at node 15.

The [comparison tests](../host/incremental-test.mjs) build each edit with reuse and with `--clean`. They compare signatures, graph positions, edges, observations, queries, declaration dependencies, structural contracts, applications and diagnostic locations. The [contract tests](../host/contracts-test.mjs) also compare runtime results and follow application identity across concrete edits.

## What this establishes for language design

The graph distinguishes the value selected by a label, the domain consumed by an arm group and the outcome of a call. A syntax change that preserves those operations can keep their representation. Adding a new kind of operation requires identifying what it reads and which edits can invalidate it.

Reuse currently covers acyclic direct calls to top-level functions with scalar, literal, empty or named domains that the adapter can restore exactly. Inputs, results and reads can also use unions of named types. For example, changing `{ Tea, Coffee }` to `{ Coffee, Tea }` reuses the checks of both `main` and `price` in the [edit test](../host/incremental-test.mjs). Adding `Juice` changes the domain and prompts a new coverage check. Failure unions still need a full check because the signature alone does not say how the separate reasons arose.

Recursive groups, callers that reach them, captured functions and richer domains still use the existing solver. Graphs with private scopes, computed labels, user effect requests, handlers or memory operations get a full check until the store can track all their implicit dependencies. Source builds and lint still run the full checker.

For `size_of = box -> box.size`, an unrelated declaration can leave the concrete answer reusable. Adding a field to `Box` changes the concrete input and requires a new check. The [structural contract](#inspect-a-structural-contract) describes both inputs with the same requirement and result relationship.
