# Troubleshooting pure-borrow code

The diagnostic examples are from GHC 9.12.4.
Wording varies between compilers.
For general multiplicity errors, see the linear-haskell skill's troubleshooting reference first.

## `Couldn't match type 'Many' with 'One' arising from multiplicity of 'mvec'`

A `Mut` is used twice, or not at all, somewhere in the equation.
Typical causes:

- **Using a `Mut` after `share`**: `share mvec` consumes `mvec` for the rest of the lifetime.
  Use `sharing`/`sharing_` (or `(<$~)`) to read temporarily and get the `Mut` back.
- **Passing the same `Mut` to both sides of `parBO`.**
  Split it first (`VL.splitAt`, `splitPair`, `split`), usually inside `reborrowing_` so the whole borrow comes back afterwards.
- **Forgetting the `Mut` returned by an operation** (`VL.modify 0 f mvec` whose result is not bound).
- **Not consuming a `Mut` at the end**: add `Control.pure (consume mvec)`.

## `Couldn't match type 'Many' with 'One' arising from a non-linear pattern '_'`

`_ <- VL.modify 0 f mvec` tries to discard a linear result.
Bind it and `consume` it (`mvec <- …; Control.pure (consume mvec)`), or use `Control.void` when the value is `Consumable` and you really want to drop it.

## `Couldn't match type: 'Lend α with: 'Borrow bk0 α0 arising from a use of 'consume'`

A `Lend` cannot be consumed: only `Mut` and `Share` are `Consumable`.
Reclaim it inside `pureAfter`/`After` (`reclaim lend`) and then consume or convert the owned value.

## `No instance for 'End α' arising from a use of 'reclaim'`

`reclaim` is only available once the lifetime has ended.
Move the expression into `pureAfter (…)` (the argument of `pureAfter` may use `End α`), or build an `After` with `reclaim'`.

## `because type variable 'β' would escape its scope`

A scope continuation returns something typed with the scope's private lifetime, most often the reborrowed `Mut` itself:

```text
Couldn't match type 'r0' with 'Mut (β /\ α) (VL.Vector Int)'
  Expected: BO (β /\ α) r0
    Actual: BO (β /\ α) (Mut (β /\ α) (VL.Vector Int))
    because type variable 'β' would escape its scope
```

usually together with `Ambiguous type variable 'r0' … Consumable r0`.
Inside `reborrowing_`/`sharing_`, finish with `consume Control.<$> op mvec` (or `Control.pure (consume mvec)`); the outer `Mut` is handed back by the combinator itself.

## `Couldn't match type 'α' with 'β /\ α'` (or `'α1' with 'α'`) mentioning a borrow in the result

A borrow is escaping its lifetime, and the expected result type was fixed by a signature.
For example, returning the scope's `Mut (β /\ α) a` from a `reborrowing` continuation:

```text
Expected: BO (β /\ α) (Mut α (VL.Vector Int))
  Actual: BO (β /\ α) (Mut (β /\ α) (VL.Vector Int))
```

or returning a `Share` out of `runBO_`:

```text
Expected: BO α1 (Ur (Share α (VL.Vector Int)))
  Actual: BO α1 (Ur (Share α1 (VL.Vector Int)))
```

Return unrestricted data (`Ur n`), the restored outer borrow, or an `After` finaliser instead; copy what you need out of the borrow before the scope ends.

## `No instance for 'Movable (VL.Vector Int)' arising from a use of 'linearly'`

`linearly` only returns `Movable` values, so an owned mutable resource cannot leave it.
Convert the resource first (`VL.toVector`, `VL.toList`, `Ref.free`), or keep working inside the linear scope.
`runBO`, `runBOLend`, and the `modifyBO` family have no such constraint and may return owners, as long as the enclosing `linearly` gets something `Movable` in the end.

## `No instance for 'Movable (Ref Int)' arising from a use of 'VL.toList'`

Materialising an element-owning container moves every element into GC ownership, which requires `Movable` elements.
Fixed and growable element-owning vectors can instead be consumed when their elements are `Consumable`.
For a vector of `Ref`s, consume it or read the values through borrows; converting the owned references into unrestricted values would violate ownership.

## Different results at `-O0` and `-O1`, or stale sizes

Pure code must not depend on the optimisation level, and the library keeps every read of state that can change in order with the mutations around it by making it a `BO` action.
Growable `size`, `capacity`, and `getContents` are such actions; fixed-vector `size` is pure because the view's length does not change.
First check that the project builds against the version of pure-borrow this skill documents.
If it does, treat the result as a bug to reproduce and report, rather than working around it with evaluation order.

## `thread blocked indefinitely in an MVar operation` around `parBO`

`parBO` rethrows a branch's original exception after stopping its sibling, so an exception in a branch does not leave the parent blocked.
If the parent blocks all the same, check that the project builds against the version of pure-borrow this skill documents.
The scheduler used by `divideAndConquer` does not propagate worker exceptions reliably; inspect worker errors and input preconditions there.

## `<Type> cannot be copied!`

A custom `Unsatisfiable` error: the element type contains mutable state (`Vector`, `Ref`, `HashMap`, …) and must not be `Copyable`.
Work through a borrow of the element (`VL.get` returns one), or `clone` it inside `BO` if you really need an independent copy.

## `Overlapping instances for Control.Monad.Borrow.Internal.GDistributeAlias`

`split` cannot tell yet whether a field of type `b` is an `Ur`, which it keeps, or another type, which it refuses, because `b` is still a variable, in a polymorphic signature or in a type family that does not reduce.
In a function, add `DistributesAlias (T b)` to its signature; in a derived instance, declare the field as `Ur b`, kept at every `b`, or derive where the type reduces, as in `deriving anyclass instance DistributesAlias (T Int)`.
GHC's hint about `IncoherentInstances` does not apply.

## `too many keys collide` from a Robin Hood hash map

A table of `Data.HashMap.RobinHood.Mutable.Linear` or `Data.HashMap.RobinHood.Mutable.Linear.Borrow` holds at most 128 keys with the same hash, and fewer when other keys collide with them; an insertion past that raises this error instead of losing an entry.
The library expects such collisions to be rare, so report the error to its developers, with a reproduction if possible.

## `Not in scope: 'DataFlow.fail'`

GHC 9.10 rejects constructor patterns such as `(Ur n, v) <- …` in `DataFlow.do`.
Bind a variable and match it with `case`, or require GHC ≥ 9.12.
`Control.do` is not affected.

## Impredicativity errors around scope combinators

`reborrowing`, `sharing`, `runBO`, `srunBO` and friends take rank-2 continuations.
Enable `ImpredicativeTypes`, pass continuations with `BlockArguments` (`reborrowing_ mvec \mvec -> …`) rather than through `$`, and give local helpers explicit signatures.

## `Mut is invariant in the type it borrows, so it has no Subtype1 instance.`

`Mut α` cannot lift `a <: b` to `Mut α a <: Mut α b`, so `Subtype1 (Mut α) (Mut β)` and `upcast1` on `Mut` are rejected.
For a type whose parameter is under a `Mut`, derive `(<:)` via `Generically` instead, which needs its lifetime to be the last argument, or write the instance by hand, as shown in [references/lifetimes.md](lifetimes.md).

## `Cannot satisfy: multiplicity … <= …`

`upcast` needs a function of multiplicity `p` to stand in for one of multiplicity `q`, which holds only when `p` is `One`, `q` is `Many`, or both are the same (`Many <= One` is rejected: an unrestricted function cannot be upcast into a linear one).
Remember that the direction is reversed for a function appearing in a contravariant position, such as a callback argument.
When `p` and `q` are distinct type variables, require the upcast itself in the signature, as in `((a %p -> b) <: (a %q -> b))`.

## `No instance for Generic (T x)` under a quantified constraint

Deriving `(<:)` via `Generically`, or `Subtype1` via `Generically1`, needs one instance of linear-generics' `Generic` (or `Generic1`) that serves every choice of the last argument.
GHC reports a missing one with `No instance for` or `Could not deduce`, sometimes after `Could not deduce GSubtype (Rep (T a b))`, and says it arises from the head of a quantified constraint, or on GHC 9.14 via one.
It happens when the type has none, since `deriving Generic` gives base's class and not linear-generics': derive it with `deriveGeneric` or `deriveGenericAnd1` from `Generics.Linear.TH`.
It also happens when the instance is written for particular choices of the last argument only; write it for every choice of it, as the Template Haskell does.
Two types that differ in more than their last argument have no such instance to look for, and fall back to `Coercible`, which reports the lifetimes as `Couldn't match type`: derive through `Generically1` if only the last two differ, as described in [references/lifetimes.md](lifetimes.md), or write the instance by hand.

## `Cannot perform IO effects in a pure BO computation.`

You called `liftSystemIOU` (or another `MonadIO` method) in a pure `BO` computation (world `Pure`).
Run the computation in `BIO` via `Control.Monad.Borrow.IO` (`runBIO`, `runBIO_`, `withBIO`), or keep the effectful part outside `runBO` and lift pure helpers into `BIO` with `liftBO`.

## `No instance for 'Forkable w'`

A world-polymorphic helper called `parBO`, `Par`, `mapConcurrentlyOf`, `VL.qsort`, or a parallel `divideAndConquer` runner without constraining `w`.
Add `Forkable w` to the helper's signature (or specialize to `BO` or `BIO`, both of which are `Forkable`).

## Parallel code runs sequentially

`parBO` forks Haskell threads; compile with `-threaded` and run with `+RTS -N` (or `-N<k>`) to use several cores.
`parBO` evaluates each side's result to WHNF on its own thread, so make sure the expensive work happens inside the `BO` actions rather than in a lazy result.
