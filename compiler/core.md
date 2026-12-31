# Rows in the definition graph

A row pairs a key with a domain. A domain describes which values are possible. A product requires a value for every row. A sum selects one row and carries a value from that row's domain. The enclosing node tells the compiler which rule to use.

| Rows | As a product | As a sum |
| --- | --- | --- |
| None | `()` has one value, the empty product | `{}` has no values |
| One row with domain `()` | One required field with the value `()` | One choice without a payload |
| One row with domain `{}` | No value can supply the required field | No value can select that choice |

These rules explain why `{}` disappears when joined with another type. They also explain why `Blocked: (.value -> {})` is a valid declaration and `Blocked(.value = ())` is a type error. An ordinary declaration can use the name `Never`. The checker represents an empty sum as a union with zero members. It still uses an empty map for the empty product internally.

## One input per function

Every function takes one value. Each value arm has one pattern for that value. A pattern can bind any number of names. The rule holds for functions in the standard library and for effects too. A head with several patterns, `(a, b) ->`, and a call with several values, `f(a, b)`, are errors.

```text
identity = x -> x
constant = () -> 42
sum = (.first = a, .second = b) -> a + b
pair = (.first = 5, .second = 4)
```

`identity()` returns the empty product. Both `constant()` and `constant(())` supply that same value and return `42`. The pattern `()` requires the empty product. An arm that omits its pattern accepts any value and ignores it.

`sum(pair)` and `sum(.first = 5, .second = 4)` both give `9`. The second form builds the product at the call site. The labels identify its parts. The call `sum(5, 4)` is refused with the message that a function takes one input. Supplying only `.first` leaves a required field missing.

To accept the values at different times, write `add = a -> b -> a + b`. Now `add(5)` returns a function and `add(5)(4)` gives `9`. Factoring the function this way changes its type.

```text
sum: (.first -> Int, .second -> Int) -> Int
add: Int -> Int -> Int
```

A function in the library that needs more than one value takes a product with labels. `fold` takes `(.start, .step)`, and its step gets `(.so_far, .key, .value)`. The function sent to `change`, `pick`, `each`, `build` or `group` gets a row, `(.key, .value)`.

```text
prices.change(row -> row.value * 2)
prices.fold(.start = 0, .step = (.so_far = sum, .value = price, ...) -> sum + price)
prices.put(.key = "tea", .value = 20)
```

The graph needs one input pattern per value arm and one input expression per value application. A checked signature has one input domain. Every required path in a structural contract starts at that input. The Wasm backend can omit the empty product or pass the fields of a larger product separately without changing the authored graph.

## What remains in a row

The input decides what a pattern can collect. These two functions work in the source compiler.

```text
Size: { Small, Medium, Large }

remove_x = (.x = x, ...rest) -> rest
remove_small = {
    Small -> ?
    ...other -> other
}
```

For `remove_x(.x = 3)`, the remaining product has no fields. The call succeeds with `()`. For `remove_small(Small)`, the explicit arm fails. If `Small` is the only possible input, the remaining sum has no alternatives. The checker reports `{}` as the success domain and `()` as the failure domain.

The inferred contract for `p -> p.x` is `(.x -> T, ...) -> T`. The dots allow the caller to supply more fields. The closed pattern in `(.x = x) -> x` gives `(.x -> T) -> T`. To accept `(.x = 3, .y = 4)` with that pattern, write `(.x = x, ...) -> x`.

For an input with domain `Size`, the success domain of `remove_small` is the
`{ Large, Medium }` subset of `Size`. A caller can handle that result with
just those two value arms and a failure arm. The checked call records the
subset and its owner, including when a returned product carries the
refined value. A payload pattern excludes a choice only if it covers all
the payloads of that choice.

### Nested alternatives

```text
Size: { Small, Medium, Large }
Order: { Drink(Size), Receipt }
remove_small_drinks = { Drink(Small) -> ?, ...other -> other }
describe = order -> order |> remove_small_drinks |> {
    Drink{ Medium, Large } -> "drink"
    Receipt -> "receipt"
    ? -> "removed"
}
```

For an `Order` input, the checker infers `remove_small_drinks: Order -> { Drink{ Large, Medium }, Receipt } ?`. The remainder keeps the two possible sizes inside `Drink` and the separate `Receipt` choice. The [stored graph](graph.md) gives `Drink{ Medium, Large }` and `Drink({ Medium, Large })` the same pattern identity. A value carries one size, as in `Drink(Medium)`.

In a declaration, braces after a choice describe a union of existing types. The [runnable example](../test/selfhost/choice_payloads.semla) declares `Special{ Tea, Coffee }` using two product types. It uses `Drink(Size)` because `Small`, `Medium` and `Large` are choices of `Size`. The [SQLite store](graph.md#anonymous-unions) keeps separate references to `Tea` and `Coffee` even though both declare just one field, `.price -> Int`.

In `Order: { Drink{}, Receipt }`, no value can supply a payload for `Drink`. An arm for `Receipt` covers every possible order. A bare `Drink` in a declaration would instead make `Drink` a possible value with no payload. The compiler rejects `Drink{}` in an arm because the pattern could never match.

### Open row contracts

In an inferred contract, `{ Small, ...R }` names the other alternatives `R`. Each value still chooses one alternative. The name `other` in the pattern binds that one value. The name `R` in the signature tracks which alternatives it can have.

```text
remove_x: (.x -> T, ...R) -> (...R)
remove_small: { Small, ...R } -> { ...R } ?
```

The store infers these contracts for product patterns and for functions that fail on whole choices and return the remainder. For nested exclusions such as `Drink(Small)`, the checker records the remaining sizes at each concrete call. A spread in a declaration, such as `{ ...Size, ExtraLarge }`, includes a known set of choices.

## Recursion needs a reference

```text
Nat: { Zero, Succ(Nat) }
```

The declaration has two rows. The domain of `Zero` is the empty product. A value of that domain carries no information, so the source omits the payload. The domain of `Succ` is a reference to the same definition. Starting at that definition, the [graph reader](identity.semla) prints `@0: { Succ(@0), Zero }`. A value such as `Succ(Succ(Zero))` has two successor steps. No built-in integer is needed to describe those values.

The [stored model](definitions.semla) has one row type shared by products and sums. A constructor use records the owning definition and, for a choice, its tag. Two types with a choice called `Same` can share storage for the row. Uses of that choice still identify the correct owner through the graph's member slots.

## Which order matters

The graph orders product declarations and labelled input patterns by label, and sum declarations by tag. Swapping the rows of a pattern also moves its bindings. For example, `(.x = a, .y = b) -> a - b` and `(.y = b, .x = a) -> a - b` identify the same function. Changing the body to `b - a` changes the function.

Constructing a value evaluates its expressions in written order. The expressions can print, fail or ask for an effect. The graph keeps that order, along with the order of steps in a block and the evaluation order of an application.

```text
Size: { Small, Medium, Large }
sizes = (Medium = "M", Large = "L", Small = "S")
```

`sizes.join("")` gives `"LMS"` under every ordering of the three choices in `Size`. Both compilers and the interpreter visit choice keys in tag name order across sums, as the [runnable example](../test/wasm/choice_order.semla) shows. If two sums both have a tag called `Same`, the self-hosted linker distinguishes their owners using the [resolved graph](graph.md#anonymous-unions). For source programs outside the stored subset it uses qualified owner names to break ties. Within a single choice, the map compares payloads, so `Medium(1)` precedes `Medium(2)` in a sum that gives `Medium` an integer payload. A program that needs a business order such as small to large can select the keys in that order explicitly.

## Where patterns enter

```text
count = n -> n |> {
    Zero       -> 0
    Succ(prev) -> 1 + count(prev)
}
```

The type describes the possible inputs. A pattern tests a part of that domain and selects bindings for its body. `Succ(prev)` tests the owner and tag, then binds the payload. `Succ` alone accepts the same inputs and ignores the payload. Changing the binding can change the computation without changing the accepted domain.

The checker can derive `count: Nat -> Int` for a call with a `Nat`. It checks coverage and rejects overlapping ordinary arms. A remainder collects the complement at its own node. The backend chooses how to look up the matching body. The order in which it visits tests cannot decide which body wins.

A function can also require a label from its input. For `read = box -> box.size`, the compiler infers a [general contract](graph.md#inspect-a-structural-contract) that relates the result to the `.size` row of each input. Checking that the field exists requires examining the receiver's stored fields. An exhaustive arm group on the result also examines the choices in `Size`. The store records those distinct observations. Reusing a concrete call still validates the declarations of its nominal types.

## What the compiler keeps

A stored definition contains a domain or a term and edges to the definitions it uses. A term can construct or select a value, bind a local, sequence computations, define or apply a function, and dispatch on outcomes. Calls can return a value, fail, or request an effect and resume with its answer. A function that only fails with text has an empty normal result, for example `stop: Int -> {} ? String`. A function returning `()` succeeds.

Source names for definitions live in the namespace. The current importer keeps only the selected root's binding. A label or choice tag identifies a row, so its spelling is part of the body today. Local uses refer to binding positions. Sharing the expression for two calls leaves two occurrences, each with its own evaluation.

Checking derives facts for reachable calls until the answers settle. The checker can replace those facts without editing the definitions. A stored call points to its callee and its inferred domains. A declared `()` and an inferred `()` share one product node. Changing the way a tool prints that node leaves every definition and call intact. The linker and Wasm writer use the checked program. The [incremental checker](graph.md#reusing-a-checked-call) validates dependencies before reusing a concrete answer. Folding known computations is a later step. The [SQLite example](graph.md#follow-a-type-edit-in-sqlite) shows which parts the store already shares.

The store covers closed labelled products, tagged sums, references, built-in scalar domains and anonymous unions of those types. It also stores constructors, field access and simple constructor patterns with nested payloads. Structural field patterns, generic types, defaults, spreads and handlers have wider support in the source compiler. The store rejects forms it cannot preserve, including a union with an unsupported member.
