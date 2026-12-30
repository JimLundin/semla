# Functions with several arms

**Design experiment, December 2026.** The current language uses `match` and supports `...name ->`. Standalone arm functions, reverse application and dispatch without a keyword ran in isolated builds of the self-hosted compiler.

## What does the arrow bind?

The [token printer](tokens.fri) already has a function that takes either `Yes` or `No`. It names its input only to hand it to the arms.

```text
# Today
answer = yes -> match yes {
    Yes -> "first"
    No  -> "-"
}

# Experiment
answer = {
    Yes -> "first"
    No  -> "-"
}
```

Both versions can be named, passed to another function and called as `answer(Yes)`. The gain is that the arms alone can express the function. For example, a caller can write `apply({ Yes -> "first", No -> "-" }, Yes)` and get `"first"`.

There is a useful distinction between **one function with several arms** and **a value that could be one of several functions**. Today we can already write the latter.

```text
Size: { Small, Large }
small = (Small) -> 20
large = (Large) -> 27
choose = b -> if b == 0 then small else large
```

In `choose(1)(Small)`, the first call has already selected `large` before `Small` arrives. The checker rejected this call because the selected function has no arm for `Small`. When the choice is unknown, the checker must consider every possible callee. A single function with both arms uses the argument itself to choose the arm. The [checker](checker.fri) already checks pattern coverage and overlap, even for a function with a single arm.

With `Size: { Small, Large }`, the same rule for `->` works recursively.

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

That gives 49 definitions shaped like `x -> match x { … }`. Including `size` and `maps_take` from [the runtime](library/runtime.fri) brings the count to 51. The 42 simple rewrites above refer to the compiler and tools alone.

There are other opportunities if we change the patterns. Of the 700 matches with only value arms, 426 inspect a field or another dotted access. The [coverage checker](cover.fri) illustrates the tradeoff.

```text
# Today
export takes_all = pattern -> match pattern.takes {
    syntax.Any         -> ()
    syntax.Named_as(_) -> ()
    ...                -> ?
}

# A function that inspects the whole record
export takes_all = {
    (.takes = syntax.Any, ...)         -> ()
    (.takes = syntax.Named_as(_), ...) -> ()
    ...                                -> ?
}
```

Both gave the same results on the three patterns tried. The second version repeats the field and the instruction to ignore the other fields. I find the first easier to scan as the number of arms grows.

## When a name helps

In [the order example](../test/document/func.fri), the count already has a name. Both versions work today.

```text
# Reuse the outer name
state = (name, count) -> match count {
    0   -> "no {name}"
    1   -> "one {name} left"
    ... -> "{count} {name} left"
}

# Bind the remainder locally
state = (name, count) -> match count {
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
    match c { "<" -> "&lt;", ">" -> "&gt;", ... -> c }
}

# Today
clean = text -> match read!(text) {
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

In the isolated build, `escape("x")` returned `"x"`. Piping a split line into the [map transformation](../test/wasm/remainder.fri) kept the other words and returned the whole map when the first word differed. The standard compiler still requires `match` around the arms.

Two results matter for the design. `n + 2 |> inc |> double` produced the same tree and definition graph as `double(inc(n + 2))`. But ordinary calls evaluate the callee first. In `source!() |> choose!()`, the program printed `choose` before `source`. A left-to-right guarantee needs an explicit evaluation rule. A pipe also inherits the failure boundary of a call.

## A call changes where failures go

An ordinary call evaluates its arguments before entering the function. Consider `order` in the same example.

```text
order = text -> match text.cut(" ") {
    (.before = n, .after = drink) -> "{n} of {drink}"
    ?                             -> "can't read it"
}
```

With `"tea"`, the cut fails. An ordinary call like `describe_cut(text.cut(" "))` has no result to pass to `describe_cut`. The checker reported an unhandled `? String`. Similarly, in [the effects example](../test/wasm/effects.fri), `work!(n)` needs answers to `Ask!` and `Tell!` before it can produce a sum. A function receiving the sum arrives too late. Passing the work itself as a zero-input function is an option for a reusable handler.

There is also a change in the opposite direction. A failure raised *inside* an arm can cross a different function boundary.

```text
# The failure leaves fee
fee = size -> match size { Small -> "none"?, Large -> 27 }

# The new inner function fails. The outer function must pass it on.
fee = size -> { Small -> "none"?, Large -> 27 }(size)?
```

Both let `fee(Small) or 0` give `0`. Removing the final `?` in the second version was a type error. The shorter `fee = { Small -> "none"?, Large -> 27 }` worked directly.

## The direction for handlers

The proposed function receives a computation. Its arms can answer requests while that computation runs, recover from a failure or transform the final result.

```text
# Proposed
handler = {
    result     -> result * 2
    why?       -> 0
    Ask!       -> 10
    Tell!(msg) -> Print!(msg)
}

run = n -> work!(n) |> handler
```

The handler must be in scope before `work!(n)` starts. Answering `Ask!` resumes the work with `10`. The result arm runs once the work completes. A failure goes to `why?` instead. This is the behavior to preserve when replacing `match`. The experimental pipe above only passes an evaluated argument, so it cannot run this example yet.

The effect arm spelling works today. In a pattern, parentheses describe the inputs to bind. In an expression, `Ask!()` performs the request. See [the ticket example](../test/document/queue.fri) for a handler that supplies a different number on each request.

## Could we still remove the keyword?

The second experiment used **`expression { arms }`** to evaluate an expression under its arms. This spelling keeps the input first and reserves `->` for binding. It retains the existing rules for answers, failures and effects.

```text
# Today, in the compiler
export main = () -> match compiled!() {
    done -> Print!(done)
    why? -> Print!(why)
}

# Experiment
export main = () -> compiled!() {
    done -> Print!(done)
    why? -> Print!(why)
}
```

This removes a word from [the compiler entry point](compile.fri). It still has to run `compiled!()` with the failure arm in scope. In the same experiment, `order = text -> text.cut(" ") { … }` returned `"2 of tea"` for `"2 tea"` and `"can't read it"` for `"tea"`.

An explicit `match` signals what is coming before a long expression. Without it, readers only discover the arms at the opening brace. The fallback example becomes `escape = c -> c { … }`, and [the game example](../test/wasm/mixed.fri) contains `sum -> sum { 0 -> "nothing", ... -> "sum {sum}" }`. In both cases I find the repeated name harder to read without the keyword.

## What happens to several steps?

The experiments kept braced blocks. The parser looked for a top-level arrow before a binding or separator in the first item to recognize an arm collection after `->`. This worked on the examples. It needs a rule for malformed input and for nested functions before it could be standardized.

Reserving braces for arms would change **992 blocks with two or more steps** in the compiler, 585 in functions and 407 in arms. Indentation is one possible replacement. The following change to [the graph tool](graph.fri) is illustrative and was **not** implemented.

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

**What remains open.** Specify when the computation starts, how to type a reusable handler and how effects raised inside an arm propagate. In the definition graph a remainder must stay distinct from an ordinary binding. Renaming the binding can preserve identity. A function returning a function must keep both bindings. The [identity prototype](definitions.fri) does not yet represent patterns, so these are proposed rules to test.
