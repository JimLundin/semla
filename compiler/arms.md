# Functions with several arms

In the self-hosted compiler, write `expression |> { arms }` to handle the expression's values, failures and effects. The expression runs once with the handlers in scope. The word `match` is available as an ordinary name.

## Agreed syntax direction

The language design gives [each function one input](core.md#one-input-per-function). The self-hosted compiler supports the example below. It also accepts positional arguments, inline arms without a pipe and braced sequences while the compiler sources still need to build from the [recovery seed](bootstrap.md).

```text
Ticket!: () -> Int
Label: (.text -> String, .id -> Int)

normalize = text -> text.split(" ").join("-")
register = text -> [
    name = text |> normalize
    id = () |> Ticket!
    Label(.text = name, .id = id)
]

example = () -> "green tea" |> register! |> {
    Label(.text = text, .id = id) -> "{id} {text}"
    Ticket! -> 7
}
```

- A receiver selects its method with a dot. Keep `text.split(" ").join("-")`. The form `text |> .split(" ")` would duplicate that operation.
- A pipe applies a function or a group of arms. The [stored graph](graph.md#applications) can give `text |> normalize` and `normalize(text)` the same identity when the order of evaluation and failure behavior agree.
- Parentheses enclose a value or describe a product. Construction and patterns retain the same outer shape, as in the two uses of `Label` above. A constructor identifies the value being built.
- Braces group alternatives. An arrow binds an input to a body. If that body is itself a group of arms, the outer function returns a function. A pipe supplies its input explicitly.
- Square brackets enclose a sequence in a function or arm. The last step supplies the result. A single expression may wrap across lines without becoming a sequence.

In `example`, the request for a ticket reaches the handler while `register` runs. Its answer resumes the request site. The completed label then selects the value arm, giving `"7 green-tea"`. The [checked graph](graph.md) must preserve the scope of those arms, the order of steps and each binding. The sections below distinguish current behavior from earlier experiments.

## One input in the current compiler

The [syntax example](../test/selfhost/syntax.fri) defines `sum = (first, second) -> first + second` and calls it with `(2 + 3, 4) |> sum`. We can already express the same calculation with one product and one arm.

```text
sum = { (.first = a, .second = b) -> a + b }
(.first = 2 + 3, .second = 4) |> sum
```

Both give `9`. The parser still requires extra parentheses for a product directly in a function head or call, as in `sum = ((.first = a, .second = b)) -> a + b` and `sum((.first = 5, .second = 4))`. It also treats `f()` as a call with zero arguments. For now, use `f(())` to pass the empty product to a binding such as `x -> x`.

The [subunion example](../test/selfhost/subunion.fri) shows a second constraint. Its `label` function takes a response and a lookup. Putting both into `(.response = response, .lookup = names)` works for the map. Substituting the function `describe` for `names` hits the [checker's restriction on storing functions](calls.fri). Removing positional arguments while preserving this example's interface requires products that can carry functions.

The example also works today with explicit factoring. This lets a caller choose a lookup once and reuse it for many responses.

```text
label = f -> response -> response |> {
    Response(.code = { Ok, Created }) -> response.code |> f
    Response(.code = Missing) -> "missing"
}

by_name = label(names)
by_function = label(describe)
```

## Construction, binding and narrowing

```text
Price: (.amount -> Int, .twice = .amount * 2)
Note: (.text -> String)
Item: (.value -> { Price, Note }, .fee = 1)

make = v -> Item(.value = v)
take = item -> item { Item(.value = v) -> v }

measure = item -> item {
    Item(.value -> Price) -> item.value.twice + item.fee
    Item(.value -> Note)  -> item.value.text.len + item.fee
}
```

`make` supplies a field. `take` binds it. `measure` uses the type declaration as a pattern, reducing the set of possible values of one field. The inner arrow describes the field. The outer arrow starts the body. The test creates no new object or named type. In either arm the receiver is still an `Item`, so `item.fee` works. The checker records the narrower type of the stored path within the arm, including in closures that capture `item`. Passing `item.value` sends the narrower value. Passing the whole `item` to another function still sends an ordinary `Item` with its declared field type.

### Nested fields

The current formatter chooses the sign at each label by looking at its immediate subpattern. A named type or choice, including a union of these, gets `->`. A binding, literal or anonymous product gets `=`.

```text
Item(.value -> Note(.text = s))     # test for Note and bind its text
Item(.value -> Note(.text = "tea")) # test for Note and a specific text
(.value = (.text = s))              # unpack two anonymous products
```

The distinction is a spelling convention. The [parser](parser.fri) also accepts `Item(.value = Note(.text = s))` and records the same field pattern. The named pattern narrows the field with either spelling. The literal `"tea"` restricts the input even though its label uses `=`.

### Proposal for field types and patterns

The following convention is under discussion. It would change field declarations and the formatter. Today the parser rejects an explicit literal type such as `.code -> 200`.

Use `:` to introduce a type, `=` to pair a field with an expression or a pattern, and `->` to relate inputs to outputs in signatures, functions and arms. The enclosing expression determines the direction of the pairing.

```text
Response: (.code: { 200, 404 })
Success:  (.code: 200)

as_success = response -> response |> {
    Response(.code = 200) -> Success(.code = response.code)
    Response(.code = 404) -> "missing"?
}
```

The literal type `200` contains one value. It requires a caller to supply a code that the checker can prove is `200`. The first arm establishes that fact about the stored path `response.code`. An unrestricted `Int` would need narrowing first. The same rule would allow `code: 200 = response.code` inside the first arm. A type requirement alone never supplies a value.

| Proposed field declaration | What the caller can supply | What happens if omitted |
| --- | --- | --- |
| `.code: 200` | Only `200` | Missing field |
| `.code: { 200, 404 }` | Either listed value | Missing field |
| `.code: Int = 200` | Any `Int` | Use the default `200` |
| `.code = 200` | The type supplies the label itself | Read the computed label as `200` |

This gives construction and destruction the same shape down to the leaves.

```text
Item(.value = Note(.text = s), ...rest) ->
    Item(.value = Note(.text = s), ...rest)
```

On the left, `Note` tests the tag, `s` binds the text and `...rest` collects the other fields. On the right, `Note` constructs the tagged value, `s` supplies the text and `...rest` spreads the collected fields. Replacing `s` on the left with `"tea"` tests a literal. Narrowing follows from the subpattern. No field needs a second spelling for a type test.

The same distinction matters for map keys. Today `(200 -> String)` requires a row at key `200`. Under this proposal `(200: String)` would require that row, leaving `200 -> String` available for a signature accepting only `200`.

The checker already [infers individual literals](checker.fri) as [`Only`](types.fri). The current [type comparison](fit.fri) can widen both sides to `Int` or `String`. A declared literal constraint must survive comparison, including through calls and spreads. In the graph, a field's required type, optional default, computed body and an arm's local refinement have different meanings. Adding `500` to the declared set above should invalidate coverage at the arm group.

### Narrowing to part of a union

The [self-hosted example](../test/selfhost/subunion.fri) uses the current field declaration and the proposed uniform spelling for field patterns. It runs with either a map or a function as `f`.

```text
Code: { Ok, Created, Missing }
Response: (.code -> Code)

names = (Ok = "ok", Created = "created")
describe = { Ok -> "ok", Created -> "created" }

label = (response, f) -> response |> {
    Response(.code = { Ok, Created }) -> response.code |> f
    Response(.code = Missing) -> "missing"
}
```

In a pattern, `=` pairs the field with a pattern for its contents. The braces let either choice reach the same body. Within that body, `response.code` has type `{ Ok, Created }` and `response` keeps its own methods. The two alternatives must be disjoint. Adding another arm for `Created` would be an overlap, whichever arm appeared first.

The rule also works with literals such as `.code = { 200, 201 }` or with records such as `.value = { Price, Count }`. A shared body can read `.amount` if both records provide it. If only `Price` provides `.currency`, reading it needs a narrower arm.

Construction supplies one actual code, as in `Response(.code = Created)`. Destruction can accept several possibilities. To construct a response again in the first arm, write `Response(.code = response.code)`. The choice between the two alternatives has already been made by the input.

Both `(Response(.code = Created), names) |> label` and `(Response(.code = Created), describe) |> label` give `"created"`. The single application `response.code |> f` needs an answer for every possible code in that arm. Removing `Created` from either implementation breaks that guarantee. Neither needs an entry for `Missing`.

For application, the two signatures are `names: { Ok, Created } -> String` and `describe: { Ok, Created } -> String`.

### Finite functions

The design treats a map as a finite function. When the checker knows the exact input domain, the same operations should be available for both spellings. For example, both `names.len` and `describe.len` should give `2`. The current compiler accepts only the first. Both implementations already support application.

The checker needs evidence that a domain is complete. A list of observed calls can miss inputs that nobody has supplied yet. A remainder over all integers can cover unboundedly many inputs. A finite list of tags can also have an unbounded payload, as in `{ None, Some(Int) }`. Conversely, the two keys of `{ "tea" -> 20, "coffee" -> 30 }` are known even though `String` is unbounded.

Counting inputs can be independent of running the bodies. Enumerating entries also asks for answers. For a fallible function, the number of possible inputs may differ from the number of successful answers. An effectful body may need a handler for each application. Those rules have to be settled before generalizing spreading and iteration. A later [optimization pass](graph.md#where-optimization-belongs) may materialize a table when doing so preserves behavior.

### Choosing the subject

When a single field determines the answer, the field itself can be the subject.

```text
measure = item -> item.value {
    Price -> item.value.twice + item.fee
    Note  -> item.value.text.len + item.fee
}
```

This avoids repeating `Item(.value -> …)`. Both forms preserve the methods on the original value. In `Price(data)`, the new binding `data` contains the underlying record. It can read `.amount` and the original price can still read `.twice`. A computed label can run code on each access. To test that result and use it again, bind it once and apply the arms to the binding.

There are two current limits. The field test accepts declared types and their choices. Primitive names such as `Int` and `String` are still unavailable as patterns. Also, when the subject is the whole item, the checker does not infer the complement of an individual field test in `...other`. To bind just the remaining note, use `item.value { Price -> item.value.twice, ...note -> note.text.len }`. This is precise even if more fields are added to `Item`.

For several fields, nested alternatives avoid repeating entire arms. A single body must work for every combination. Here four combinations give `"fast"`. The product form keeps the two conditions visible together.

```text
Size: { Small, Medium, Large }
Order: (.size -> Size, .rush -> Size)

priority = order -> order {
    Order(.size -> { Small, Medium }, .rush -> { Medium, Large }) -> "fast"
    Order(.size -> Large, ...) -> "bulk"
    ... -> "ordinary"
}
```

Every ordinary row must be disjoint from every other row, including alternatives in the same arm. For example, `Order(.rush -> Large, ...)` would overlap both explicit arms above. The compiler rejects that ambiguity. The last arm denotes the set left by all the others and can also be written first. Inside a product, `...rest` collects the fields left at that node. See [the tests](../test/programs/narrowing.fri) for nested products, closures and collecting and spreading fields.

The two parsers currently expand a product of alternatives into rows, with a limit of 4,096 combinations per product or effect input list. The [graph model](graph.md) describes which parts of the lookup should survive changes to that implementation.

## Experiments with standalone functions

The [token printer](tokens.fri) already has a function that takes either `Yes` or `No`. It names its input only to hand it to the arms.

```text
# Today
answer = yes -> yes {
    Yes -> "first"
    No  -> "-"
}

# Experiment
answer = {
    Yes -> "first"
    No  -> "-"
}
```

In the experiment both versions could be named, passed to another function and called as `answer(Yes)`. The gain is that the arms alone can express the function. For example, a caller can write `apply({ Yes -> "first", No -> "-" }, Yes)` and get `"first"`.

There is a useful distinction between **one function with several arms** and **a value that could be one of several functions**. Today we can already write the latter.

```text
Size: { Small, Large }
small = (Small) -> 20
large = (Large) -> 27
choose = b -> if b == 0 then small else large
```

In `choose(1)(Small)`, the first call has already selected `large` before `Small` arrives. The checker rejected this call because the selected function has no arm for `Small`. When the choice is unknown, the checker must consider every possible callee. A single function with both arms uses the argument itself to choose the arm. The [checker](checker.fri) already checks pattern coverage and overlap, even for a function with a single arm.

In the standalone function experiment the same rule for `->` worked recursively.

```text
price = { Small -> 20, Large -> 27 }
with_fee = fee -> { Small -> 20 + fee, Large -> 27 + fee }
ignored = size -> { Small -> 20, Large -> 27 }
```

| Call | Result | Why |
| --- | --- | --- |
| `price(Small)` | `20` | The input selects one arm. |
| `with_fee(3)(Large)` | `30` | The first call returns a function that remembers the fee. |
| `ignored(Large)(Small)` | `20` | The first input is unused. Only the second selects an arm. |

Removing an unused outer arrow changes the call interface. A linter could flag the unused input. A formatter should never remove it. Both `x ->{ … }` and `x -> { … }` mean the same thing here.

## How often does the short form help?

Before restoring named remainders, I counted parsed expressions in the 37 compiler and tool sources under `compiler/*.fri`, excluding the library. There were 1,157 uses of `match`. Each appears once below.

| Use | Count | Consequence |
| --- | ---: | --- |
| A function immediately inspects its one input and never refers to its name again | 42 | The arms can stand alone. |
| The same shape, but an arm uses the original input | 7 | Keep a binding or redesign the patterns. |
| Other matches with only value arms | 651 | Still need to say which value the arms inspect. |
| At least one failure arm, no effect arms | 449 | Need to intercept a failure while evaluating the input. |
| At least one effect arm | 8 | Need to answer a request while the computation is running. |

That gives 49 definitions shaped like `x -> x { … }`. Including `size` and `maps_take` from [the runtime](library/runtime.fri) brings the count to 51. The 42 simple rewrites above refer to the compiler and tools alone.

There are other opportunities if we change the patterns. Of the 700 matches with only value arms, 426 inspect a field or another dotted access. The [coverage checker](cover.fri) illustrates the tradeoff.

```text
# Today
export takes_all = pattern -> pattern.takes {
    syntax.Any      -> ()
    syntax.Named_as -> ()
    ...             -> ?
}

# A function that inspects the whole record
export takes_all = {
    (.takes -> syntax.Any, ...)      -> ()
    (.takes -> syntax.Named_as, ...) -> ()
    ...                              -> ?
}
```

Both gave the same results on the three patterns tried. The second version repeats the field and the instruction to ignore the other fields. I find the first easier to scan as the number of arms grows.

## When a name helps

In [the order example](../test/document/func.fri), the count already has a name. Both versions work today.

```text
# Reuse the outer name
state = (name, count) -> count {
    0   -> "no {name}"
    1   -> "one {name} left"
    ... -> "{count} {name} left"
}

# Bind the remainder locally
state = (name, count) -> count {
    0    -> "no {name}"
    1    -> "one {name} left"
    ...n -> "{n} {name} left"
}
```

Here the second spelling adds a name for a value we can already reach. It earns its place when the input is computed.

```text
# Before
clean = text -> {
    c = read!(text)
    c { "<" -> "&lt;", ">" -> "&gt;", ... -> c }
}

# Today
clean = text -> read!(text) {
    "<"  -> "&lt;"
    ">"  -> "&gt;"
    ...c -> c
}
```

Both call `read!` once. Now only the arm that needs the original character introduces a name. An ordinary `c -> c` would overlap both explicit arms. In a map pattern, `(0 = first, ...rest)` collects the remaining entries, keeping their keys. The expression `(0 = first, ...rest)` spreads them back. A whole arm with `...c` collects the one unmatched input, which can be a scalar.

## Reverse application

The third experiment made `value |> f` mean `f(value)`. This gives the two arrows in the following examples their usual meaning. The pipe applies the inner function immediately.

```text
# Experimental
escape = { "<" -> "&lt;", ">" -> "&gt;", ...c -> c }
listed = size -> size |> { Small -> 20, Large -> 27 }
later = fee -> { Small -> 20 + fee, Large -> 27 + fee }

bill = ((.size = size, .fee = fee)) -> size |> {
    Small -> 20 + fee
    Large -> 27 + fee
}
```

`listed(Large)` gave `27`. The repeated `size` buys little here. In `bill`, the first pattern binds two names. The pipe selects the size for dispatch while the arms can still use the fee. Both `bill((.size = Large, .fee = 3))` and `later(3)(Large)` gave `30`. In the latter, the caller supplies the second input separately.

In the isolated build, `escape("x")` returned `"x"`. Piping a split line into the [map transformation](../test/wasm/remainder.fri) kept the other words and returned the whole map when the first word differed. The standard spelling applies the arms directly to the expression.

Two results matter for the design. `n + 2 |> inc |> double` produced the same tree and definition graph as `double(inc(n + 2))`. But ordinary calls evaluate the callee first. In `source!() |> choose!()`, the program printed `choose` before `source`. The [current implementation](../test/selfhost/syntax.fri) evaluates the inputs from left to right before the target. Inline arms can handle failures from earlier steps in the pipe.

## A call changes where failures go

An ordinary call evaluates its arguments before entering the function. Consider `order` in the same example.

```text
order = text -> text.cut(" ") {
    (.before = n, .after = drink) -> "{n} of {drink}"
    ?                             -> "can't read it"
}
```

With `"tea"`, the cut fails. An ordinary call like `describe_cut(text.cut(" "))` has no result to pass to `describe_cut`. The checker reported an unhandled `? String`. Similarly, in [the effects example](../test/wasm/effects.fri), `work!(n)` needs answers to `Ask!` and `Tell!` before it can produce a sum. A function receiving the sum arrives too late. Passing the work itself as a zero-input function is an option for a reusable handler.

There is also a change in the opposite direction. A failure raised *inside* an arm can cross a different function boundary.

```text
# The failure leaves fee
fee = size -> size { Small -> "none"?, Large -> 27 }

# The new inner function fails. The outer function must pass it on.
fee = size -> { Small -> "none"?, Large -> 27 }(size)?
```

Both let `fee(Small) or 0` give `0`. Removing the final `?` in the second version was a type error. The shorter `fee = { Small -> "none"?, Large -> 27 }` worked directly.

## The direction for handlers

A call can give control back in three ways. A result ends the call with a value. A failure ends it with a reason, possibly empty. An effect is a **resumable return**. The nearest handler for that effect receives the request and can answer it. The suspended call continues where it asked. A call can make any number of requests before its final result or failure.

```text
Ask!: () -> Int
work = () -> Ask!() + 1

run = () -> work!() {
    n    -> n * 2
    Ask! -> 10
}
```

1. `work` asks for an `Int` and pauses before the addition.
2. The `Ask!` arm supplies `10` to that request. The addition gives `11`.
3. The result arm receives `11` and returns `22` to the caller of `run`.

The [two-path example](../test/selfhost/outcomes.fri) asks twice before returning on one path, and asks once before failing on the other. An answer to an effect can itself fail if the effect signature permits it. That failure goes back to the request site, which can recover.

### What would a pipe connect?

An ordinary application connects the successful value to a parameter. For example, `twice(work!())` needs an answer to `Ask!` before it can call `twice`. A surrounding handler can supply it. A handler can also live in a separate definition, as in [the ticket example](../test/document/queue.fri).

The self-hosted compiler routes these outcomes to inline arms. Extending this to a named handler is still a proposal.

```text
# Proposed
handler = {
    result -> result * 2
    Ask!   -> 10
}

run = () -> () |> work! |> handler
```

Here `() |> work!` would run once. Each `Ask!` goes to the request arm and receives its answer. The final result selects the result arm. A fallible expression could also supply a failure to a `why?` arm. Under this proposal, a named handler and inline arms have the same scope. The earlier reverse application experiment passed only the successful value.

The graph needs the expression, the destination of each outcome and the type of the answer that resumes a request. The continuation belongs to a running invocation. There is no additional function in the source model. The current [Wasm emitter](emit.fri) creates a zero-argument function internally to start a separate stack and keeps the suspended stack until an arm answers.

This leaves the usual meaning of a function body intact. If a collection of arms becomes a function value, `fee -> { Small -> 20 + fee, Large -> 27 + fee }` returns a function. Applying the arms to a particular input is a separate operation.

The effect arm spelling works today. In a pattern, parentheses describe the inputs to bind. In an expression, `Ask!()` performs the request. See [the ticket example](../test/document/queue.fri) for a handler that supplies a different number on each request.

## Reading inline arms

[The compiler entry point](compile.fri) handles the result and the reason for failure directly.

```text
export main = () -> compiled!() {
    done -> Print!(done)
    why? -> Print!(why)
}
```

This saves the old keyword and keeps the computation beside its handler. The cost is that a reader only discovers the arms at the opening brace. The repeated name in `sum -> sum { 0 -> "nothing", ... -> "sum {sum}" }` is still necessary when a body needs the original value.

## Indentation considered for sequences

The experiments kept braced blocks. The parser looked for a top-level arrow before a binding or separator in the first item to recognize an arm collection after `->`. This worked on the examples. It needs a rule for malformed input and for nested functions before it could be standardized.

At the time of the experiment the compiler had 992 blocks with two or more steps, 585 in functions and 407 in arms. The following change to [the graph tool](graph.fri) illustrates the indentation option we considered before choosing square brackets.

```text
# Today
quoted = text -> {
    a = text.split("\\").join("\\\\")
    b = a.split("\"").join("\\\"")
    c = b.split("\n").join("\\n")
    "\"{c}\""
}

# Possible layout
quoted = text ->
    a = text.split("\\").join("\\\\")
    b = a.split("\"").join("\\\"")
    c = b.split("\n").join("\\n")
    "\"{c}\""
```

This saves a closing line and makes indentation carry the scope. The layout reader would need to tell a new step from a wrapped expression. The formatter would need round-trip tests for that distinction, including inside callbacks and arms.

## What the experiments established

- The first parser translated a collection of value arms to a function with a hidden parameter and the existing dispatch operation. I rewrote the 42 direct definitions in a copy. That compiler rebuilt itself and ran the 45 existing programs in [the comparison suite](../host/programs.sh).
- The second build used an intermediate compiler that could read both spellings. I migrated copies of the compiler, library and programs, then removed `match` from the experimental lexer and parser. The resulting compiler rebuilt itself, passed its own lint check for `compile` and accepted `match` as a user-defined name.
- The first two experiments each reproduced the original interpreter's output on all 45 programs. Focused tests also checked closures, an inline callback, a missing arm, overlapping arms and a type error. Neither of those builds updated the standard formatter, interpreter, editor support or all diagnostic suggestions. Passing this sample does not establish compatibility for every program.
- The [checked call graph](graph.md) for a small `price` example had one edge from `main` to `price(Drink)`. Replacing the local dispatch with `{ Small -> 20, Large -> 27 }(drink.size)` added a call from `price(Drink)` to an anonymous function taking `Size`. That is an observable difference in checking. We did not measure execution speed.

**What remains open.** Specify how a reusable handler receives the computation, how to type it and how effects raised inside an arm propagate. In the definition graph a remainder must stay distinct from an ordinary binding. Renaming the binding can preserve identity. A function returning a function must keep both bindings. The [identity prototype](definitions.fri) covers simple bindings, literals and remainders. Nominal and structural patterns and effect arms still need an encoding.
