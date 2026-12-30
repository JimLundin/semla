# Researching typed calls from a host

Could a host choose an exported function, supply typed arguments and get a checked result back? The function could be `main` or another export. One option is to keep `main()` as the default for standalone programs and let an embedded program run without a `main` at all. This is an open design question. No new syntax or host API has been agreed on.

## A call to try

```text
export calculate_price = order ->
    order.price * order.quantity - order.discount
```

Today, `rostfri types` infers that the input must have three numeric fields and that the result is a `Number`. A Rostfri caller can already pass `(.price = 100, .quantity = 3, .discount = 50)` and get `250`. Could a JavaScript caller do the same?

```js
// Possible host API for a version checked with Int fields
const total = pricing.calculate_price({ price: 100n, quantity: 3n, discount: 50n })
// 250n
```

The example uses JavaScript `BigInt` to preserve all 64 bits of a Wasm `Int`. With a Rostfri caller, the interpreter and compiled Wasm both return `9007199254740993` for that price, quantity `1` and discount `0`. A JavaScript `Number` would round that price.

Rostfri's inferred `Number` also allows fractions. The current Wasm backend only supports whole numbers. How should a host discover which part of an inferred interface it can actually use?

## Who supplies the input types?

| Approach | What the compiler would check | Question to investigate |
| --- | --- | --- |
| Infer an interface from the export | Work out what the function requires before any caller is known. Publish the requirements, result, failures and effects. | Can the host validate an open requirement such as “has these three fields” and pass a value with extra fields? |
| Let the host supply types at compile time | Check the export for a particular set of argument types, then generate a wrapper for those types. | Can two callers share the definition while using different input layouts? |

These approaches could work together. A host could inspect the inferred interface, then request a concrete version. The OCaml checker already infers requirements for uncalled functions. The self-hosted checker currently starts from concrete calls, so the second approach is a smaller first experiment.

## Where the call would enter the compiler

Today [the host](../host/run.mjs) calls `main()` and ignores its return value. [The entry-point check](checked.fri) requires zero inputs, and [whole.fri](whole.fri) starts each check with an empty list of argument types. Removing the arity check alone would still leave the arguments missing.

For an embedded call, try making the selected export and its argument types a root of the [checked call graph](graph.md). Reuse the ordinary call rules and keep type checking mandatory before emission. One definition can have several checked nodes. Whether those nodes need separate Wasm bodies or only separate wrappers is worth measuring.

[The linker](link.fri) and [Wasm writer](write.fri) would need to expose the selected functions. A wrapper could convert host data to Rostfri values and return the result without exposing the compiler's internal layouts. Selecting a function for the host should require an explicit export.

## Questions at the boundary

- **Values.** How should products, choices, maps with non-string keys and bytes cross the boundary? Can functions or mutable places cross safely, and who owns them between calls?
- **Failures.** Should the host receive a tagged result or an exception? Preserve the difference between a Rostfri failure with a reason, a bad host argument and a Wasm trap. Standalone `main` currently has to handle every failure itself.
- **Effects.** Which effects may the host answer? Can the compiler list the required handlers so a missing handler is caught before execution?

## First experiment

1. Compile the pricing example for a host-supplied product of three `Int` fields. Compare the result with the same call from Rostfri, including an input above JavaScript's safe integer range whose result still fits in 64 bits.
2. Try a missing field, a string price and an out-of-range integer. Check that an incompatible declared type stops compilation and a bad runtime value is rejected before the function runs. Record whether the diagnostic identifies the field.
3. Add a second input type with an extra field. Inspect the graph and compare the generated wrappers and module size. Repeat with a function that can fail and one that asks for a host effect.
4. Run the existing standalone tests and bootstrap behavior checks. Use the results to decide whether a host needs inferred interfaces, concrete types or both.
