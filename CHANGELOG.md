# Revision history for pure-borrow

## Unreleased

### Breaking changes

- The borrowing core has moved from `Control.Monad.Borrow.Pure.*` to `Control.Monad.Borrow.*` (`Control.Monad.Borrow`, `Control.Monad.Borrow.BO`, `Control.Monad.Borrow.IO`, `Control.Monad.Borrow.Internal`, `Control.Monad.Borrow.Unsafe`, `Control.Monad.Borrow.Affine`, `Control.Monad.Borrow.Clone`, `Control.Monad.Borrow.Copyable`, `Control.Monad.Borrow.Lifetime`, `Control.Monad.Borrow.Lifetime.Token`, and `Control.Monad.Borrow.Experimental.*`).
  `Control.Monad.Borrow.Pure` remains the pure prelude and tutorial module, re-exporting the pure borrowing API and `BO'`, `Pure`, and `Forkable`.
  Replace imports of `Control.Monad.Borrow.Pure.*` submodules with the corresponding `Control.Monad.Borrow.*` module.
- `BO` is now a type synonym `type BO = BO' Pure`, where `BO' w α a` is indexed by a nominal world `w` (`Pure` for pure borrowing, `RealWorld` for `BIO`, or a downstream custom world).
  Borrowing combinators, `Clone.clone`, `Reborrowable`, container operations, and parallel combinators are generalized to `BO' w`, with `w` placed last in every `forall` binder list so existing visible type applications remain valid.
  `Par w α a`, `DivideConquer c α w t a r`, and `Conquer c α w t a r` carry the world parameter `w`.
  `parBO`, `Par`'s `Applicative` instances, `mapConcurrentlyOf`, `forConcurrentlyOf`, `liftBO`, `Data.Vector.Mutable.Linear.Borrow.qsort`, `Control.Concurrent.DivideConquer.Linear.qsort`, and the parallel runners of `Control.Concurrent.DivideConquer.Linear` require `Forkable w`, which both `Pure` and `RealWorld` satisfy; `BO'`-polymorphic helpers that fork or lift pure `BO` need `Forkable w` in their context.
  `unsafeBOToST` in `Control.Monad.Borrow.Unsafe`, `Data.Vector.Mutable.Linear.Borrow.modifyBoxedVector`, and `Data.Vector.Mutable.Linear.Borrow.unsafeModifyBoxedMVector` stay restricted to pure `BO`.

### Clarified

- In `BIO`, `parBO` runs both branches unmasked on unbound worker threads regardless of the caller's masking state, and nested `parBO` grandchildren, `divideAndConquer` workers, and branches after an asynchronous exception to the parent thread are not stopped or joined before unwinding.
  Do not rely on an enclosing `IO` `bracket`, `withForeignPtr`, or custom-world arena cleanup to outlive parallel `BIO` descendants.
- `Control.Concurrent.DivideConquer.Linear.qsort` inherits `parBO`'s exception propagation and direct-sibling cancellation.

### New

- World-polymorphic borrowing and `IO` integration in `Control.Monad.Borrow` and `Control.Monad.Borrow.IO`: `BO'`, `Pure`, `BIO`, `Impure`, `Forkable`, `runBIO`, `runBIOLend`, `runBIO_`, `withBIO`, `execBIO`, `liftBO`, `MonadIO` for `BO' w` when `Impure w` holds, `unsafeLiftBIO` in `Control.Monad.Borrow.Unsafe`, and `UpdateAction'` in `Data.Vector.Generic.Mutable.Linear.Borrow.Experimental.Multiplicity`.
- `Subtype1 (BO' w α) (BO' w β)` and `BO' w α a <: BO' w β b` generalize `BO` subtyping to any fixed world `w`, while nominal roles on `BO'`, `Par`, `DivideConquer`, and `Conquer` prevent crossing worlds.

## 0.2.0.0 - unreleased

This release focuses on soundness, correctness, and ecosystem compatibility.
Most breaking changes close soundness holes that were reachable in 0.1.0.0 using only safe modules; the remaining ones tighten generic subtyping coherence, remove an orphan `Compare` instance, update `.Unsafe` token patterns, or add instances that may overlap user-defined orphans.

### Breaking changes

#### Core, lifetimes, and ownership

- `nowStatic :: BO α (Now Static)` replaces the pure top-level `nowStatic :: Now Static` and moves to `Control.Monad.Borrow.Pure.BO`.
  The previous pure binding could let a `Linearly` token escape into a nonlinear context.
- `LinearOnlyWitness` now has a `representational` role instead of `phantom`, preventing arbitrary types from deriving `LinearOnly` unsoundly.
- `assocBOEq`, `assocBorrowEq`, and `assocLendEq` are removed, because they allowed proving any two lifetimes equal and reclaiming a resource while it was still borrowed.
  Use `assocLBO`, `assocRBO`, `assocBorrowL`, `assocBorrowR`, `assocLendL`, and `assocLendR` instead.
- `Affine (Ref a)` now requires `Affine a`, so a `Lend` can no longer be discarded by placing it in a `Ref` and dropping the reference.
  Drop a `Ref` holding non-`Affine` contents (such as a boxed `Vector` or linear-base's `Array`) with `consume` instead of `pop (aff ref)`, and add `Affine a` to polymorphic callers where needed.
- `Clone` for `Ref`, the boxed `Vector`, and the multiplicity-polymorphic vector now requires `Clone a` instead of `Dupable a`, since cloning through `Dupable` could consume or alias the original while a `Share` was still live.
  Derive `Clone` via `AsCopyable` for `Copyable` types, via `deriving anyclass` (or `Generically`) with a linear-generics `Generic` instance for records/sums, via `deriving newtype` for newtypes, or store immutable GC-owned values in `Ur`.
  Nested `Clone`-only owners such as `Ref (Vector (Ref Int))` can now be cloned, and linear-base's `Array`, `Vector`, `HashMap`, and `Set` remain clonable.

#### Subtyping (`<:`) and generic guards

- Fixed `(<:)` treating `Many` as a subtype of `One`, which allowed upcasting a nonlinear function into a linear one.
  Upcasting between function types whose multiplicities cannot be compared (such as two distinct type variables) is now rejected with `"Cannot satisfy: multiplicity … <= …"`; require the upcast itself in the signature instead, e.g. `((a %p -> b) <: (a %q -> b))`.
  The orphan `Data.Type.Ord.Compare` instance for `Multiplicity` is removed.
- Deriving `(<:)` via a type now requires that type to be representationally equal to the target, preventing unsound derivations such as `Mut α R <: Mut Static R` via `Mut α R`.
- Deriving `(<:)` via `Generically` now relates only two applications of the same type constructor differing in their last argument, through a single parametric linear-generics `Generic` instance.
  Derive types differing in their last two arguments via `Generically1` and `Subtype1` instead (as pairs and `Either` now do).
  Types differing in more arguments, distinct constructors, `GenericSubtype` upcasts to `Generically`, and types whose last argument sits under a `Mut` while the lifetime precedes it (such as `MutBox α a = MutBox (Mut α a) Int`) are rejected; declare the lifetime last or write the instance with `UnsafeSubtype` from `Data.Coerce.Directed.Unsafe`.
  `genericUpcast` continues to convert between any two types whose generic representations match in shape and names.
- Added `Unsatisfiable` instances of linear-generics `Generic` (and `Generic1` where the kind allows) for opaque library types so derived generic representations cannot forge tokens or bypass borrow invariants: `Linearly`, `Now`, `EndToken`, `Alias`, `BO`, `Aff`, `UniqueSource`, `ChaseLevDeq`, `SplitRecord`, both record-label types, all seven vector and growable-vector types, both Robin Hood hash maps, and their `InsertPlan` types (in `.Linear.Internal` and `.Borrow.Unsafe`).

#### Vectors and hash maps

- In all three growable vector modules, `size`, `capacity`, and `getContents` are now `BO` actions rather than pure functions of a borrow, so reads stay ordered with mutations and cannot observe state after the borrow's lifetime ends:

    ```haskell
    -- before
    getContents :: Borrow bk α (GrowableVector a) %1 -> Borrow bk α (Fixed.Vector a)
    -- after
    getContents :: (α >= β) => Borrow bk α (GrowableVector a) %1 -> BO β (Borrow bk α (Fixed.Vector a))
    ```

  Bind their results in `BO` (adding `α >= β` to helpers if needed), and `move` a shared projection before passing it to an unrestricted reader: `Ur content <- move Control.<$> getContents shared`.
- `Data.Vector.Mutable.Linear.Borrow.fromMutable` is removed because it cloned an arbitrary `ST`/`IO` mutable vector outside `ST`/`IO`, breaking referential transparency; use `fromVector` for immutable vectors or `unsafeFromMutable` when transferring unique ownership of an initialized mutable buffer.
- `Data.Unique.Linear.splitN` now returns a linear list `[UniqueSource]` instead of an unrestricted `Data.Vector.Vector UniqueSource` (which allowed duplicating a `UniqueSource`), and returns `[]` after consuming the source when `n <= 0`; `split3`, `split4`, and `split5` now accept a linearly bound `UniqueSource`.
- `modifyBoxedVector` now requires `Movable a`, so its callback cannot leak a linearly owned value into the GC-owned result.
- `modifyBoxedMVector` is renamed to `unsafeModifyBoxedMVector` with the same `Movable a` constraint; if it throws, the caller must not read or reuse the backing storage.
- The multiplicity-polymorphic vector's `fromList` now requires `KnownMultiplicity p`; add this constraint to functions polymorphic in `p` that call it.
- `Data.HashMap.RobinHood.Mutable.Linear` now exports only `HashMap`, `Hashable`, `fromList`, `lookup`, `member`, `size`, `capacity`, `foldMapWithKey`, and `toList`.
  Its in-place mutating operations (`insert`, `insertMany`, `delete`, `alter`, `alterF`, `unsafeInsertPrepared`, `union`) and `new`/`InsertPlan`/`lookupForInsert` are removed, because unevaluated in-place updates on an owned table could run twice across `parBO`.
  Migrate mutable tables to `Data.HashMap.RobinHood.Mutable.Linear.Borrow`, where each removed mutating operation has a same-named counterpart, except that `new` is `empty`, `insertMany` is a fold over `insert`, and `InsertPlan`/`lookupForInsert`/`unsafeInsertPrepared` live in `Data.HashMap.RobinHood.Mutable.Linear.Borrow.Unsafe`.
- `InsertPlan`, `lookupForInsert`, and `unsafeInsertPrepared` have moved from `Data.HashMap.RobinHood.Mutable.Linear.Borrow` to `Data.HashMap.RobinHood.Mutable.Linear.Borrow.Unsafe`, since reusing a plan on another table or after a mutation can read or write out of bounds.
  In application code, use `alter`/`alterF` (single lookup) or `lookup` followed by `insert`.
- The key parameter of `Data.HashMap.RobinHood.Mutable.Linear.HashMap` (and of `InsertPlan`) now has a `nominal` role (matching the borrow-aware map), preventing `upcast` or `coerce` to a newtype key with a different `Hashable` instance.

#### Experimental modules, `.Unsafe`, and orphan overlap

- `Control.Monad.Borrow.Pure.Experimental.Loop.foldBorrowOf` is removed because it ran a pure `Fold` outside `BO`, allowing reads to observe post-lifetime writes; use `foldBorrowVia` with a splitter such as `split`.
  `foldBorrow` is now `foldBorrowVia split` and requires `DistributesAlias t` (pointing `Either` and pairs to `splitEither` and `splitPair`).
- `Data.Record.Linear.Borrow.Experimental.Split.SplitRecord` now has `nominal` roles, preventing `upcast` from re-introducing an already-split field or aliasing fields through a newtype.
- Field labels in `Data.Record.Linear.Borrow.Experimental.Split` and `…PatternMatch` are restricted to declared fields of a single-constructor record with a linear-generics `Generic` instance (narrowing `RecordLabel` and `RecordLabel'` to `Type`), and `RecordLabel'` no longer exports `RecLab`.
  Sum types and records with existential fields can no longer be split by field; polymorphic code should accept the `RecordLabel` as an argument.
- In `Control.Monad.Borrow.Pure.Lifetime.Token.Unsafe`, `UnsafeLinearly`, `UnsafeNow`, and `UnsafeEnd` are now pattern synonyms rather than data constructors, so they cannot be matched linearly.
- New instances introduced in this release (including `Clone`, `Copyable`, `Affine`, `DistributesAlias`, `(<:)`, `Subtype1`, and `Experimental.Loop.Foldable`) may overlap with user-defined orphans written against 0.1.0.0; remove those orphans.

### Changed

- Dependency bounds: `base >= 4.20.1 && < 5` (enforcing GHC 9.10.2+) and `linear-base >= 0.7 && < 0.9` (adding tested support for `linear-base 0.8`), with loose lower bounds added across the remaining dependencies and unused library dependencies (`array`, `hybrid-vectors`, `vector-algorithms`) dropped.
- `parBO` (and `Par`, `mapConcurrentlyOf`, `naiveDivideAndConquer`, and `Data.Vector.Mutable.Linear.Borrow.qsort`) now cancels the sibling branch when one branch throws and rethrows the original exception once the sibling stops, instead of blocking or raising `BlockedIndefinitelyOnMVar`.
  Cancellation applies only to the direct sibling (not forks started by a nested `parBO`), may wait for non-allocating loops unless compiled with `-fno-omit-yields`, and does not trigger when the waiting caller receives an asynchronous exception such as `timeout`.
- `Data.Ref.Linear.Borrow.update`, `modify`, `swap`, and `readShare`, as well as the borrow-aware hash map's queries, `take`, `take_`, and `swap`, now execute their reads and writes strictly at their place in `BO` rather than when the result is later forced.
- `Data.Ref.Linear.new`, `unsafeWriteRef`, writes through `Mut`, and `fromList` of the boxed, unboxed, unboxed-growable, and multiplicity-polymorphic (at `One`) vectors now evaluate stored values to WHNF; the borrow-aware hash map's `fromList` and `union` likewise build their tables eagerly when evaluated.
  Storing a `Share` evaluates its target, an `undefined` placeholder fails when its owner is borrowed even if unread, and expensive element computations now run before a `parBO` fork unless created inside the branch or wrapped in a lazy box such as `Ur`.
- `reclaim` now forces its `EndToken`, while `withEnd` leaves it unevaluated.
- On duplicate keys, the borrow-aware hash map's `extend` now keeps the inserted table's value and `union` keeps the second table's value (previously both kept whichever table had fewer entries).
  The unspecified iteration order of `toList` (both hash maps) and `foldMapWithKey` (owned hash map) has changed.
- `Copyable` derived via `Generically` and `genericCopy` now share nonlinear fields as they are, without evaluating them or constraining their types.
- Calling `copy` on a mutable container (`Ref`, pure-borrow's vectors and borrow-aware `HashMap`, and linear-base's `Array`, `Vector`, `HashMap`, and `Set`) now fails with a type error pointing to `clone` inside `BO`.
- Deriving errors for `DistributesAlias` now identify the rejected field type and explain which fields are supported, with a dedicated message when `Ur` is applied to the type parameter.

### Fixed

- Robin Hood hash maps (`Data.HashMap.RobinHood.Mutable.Linear` and `…Borrow`) no longer lose or duplicate entries under heavy hash collisions or during table growth.
  A table holds at most 128 keys with the same hash and now raises an error past that limit instead of silently dropping entries.
- Pure reads of an owner returned by `runBO`, `runBOLend`, `modifyBO`, `modifyBO_`, `reclaim`, or an `After`-discharging scope now reliably observe writes performed inside the scope at `-O2`.
- `reclaim` now fails on a bottom `EndToken` passed to `withEnd` instead of returning an owner whose borrows are still live.
- Distinct allocations using a `Linearly` token always produce fresh resources at `-O2`, even when the token is forced or `runBO` has no free variables.
- Pure `Ref` primitives (`new`, `atomicModify`, `atomicModify_`, `unsafeWriteRef`), `runBO`/`modifyBO`, borrow-aware hash map `union`, and in-place linear-base updates stored in owners now run their effects at most once even when concurrently forced by both branches of `parBO`.
- Fixed `Data.Ref.Linear.atomicModify_` crashing on `Ref Int` or storing the wrong value on structured payloads, and `atomicModify` storing the returned result instead of the new state.
- Repeatedly cloning a shared `Ref` (for example holding a linear-base `Array`) now produces an independent copy each time at `-O2` instead of aliasing one array.
- Fixed the work-stealing scheduler (`divideAndConquer`, `divideAndConquer'`, `qsortDC`, `fftDC`) duplicating or dropping tasks, and fixed `Control.Concurrent.Queue.ChaseLev` deque growth, ARM64 memory ordering, and `stealHalf` returning fewer than half the tasks.
- Fixed deriving `Control.Monad.Borrow.Pure.Experimental.Loop.Foldable` via `Generically1` failing on fields mentioning the type parameter (fields independent of the parameter are still rejected).

### Clarified

- `divideAndConquer` and `divideAndConquer'` require `divide` and `conquer` not to raise exceptions; worker exceptions are not propagated and may cause the call to block.
- `unsafeInplace` callbacks must only permute elements (never duplicate, drop, or replace them), and boxed `unsafeFromMutable` requires every element to be initialized.
- Owner strictness evaluates only the stored value to WHNF, not nested lazy fields (such as pair components, `Just` payloads, or list elements) and not expressions forced outside `BO`.
  Evaluate in-place linear-base updates (such as `Array.set`, `Array.write`, and `Array.map`) before storing them where multiple `parBO` branches can reach them, using strict fields, `StrictData`, or `Prelude.Linear.$!`.

### New

- `Consumable` for the boxed `Vector` of `Data.Vector.Mutable.Linear.Borrow`, allowing vectors of non-`Movable` owners such as `Ref` to be consumed.
- `Clone` for `Ur`, `Sum`, `Product`, `Min`, `Max`, `Arg`, `Complex`, linear-base's `Array`, `Vector`, `HashMap`, and `Set` (copying storage and sharing GC-owned elements), the owned Robin Hood `HashMap`, and deeply for the boxed growable and fixed/growable unboxed vectors (preserving growable capacity).
- `Clone` and `Copyable` for `Identity`, `Down`, `Const`, `Dual`, semigroup `First` and `Last`, `WrappedMonoid`, `Any`, `All`, `Alt`, and tuples through arity six.
- `Affine` for `Double`, `Float`, `Integer`, `Natural`, `Ordering`, `Complex Double`, `NonEmpty`, and `Solo`.
- `DistributesAlias` for `NonEmpty`, for types with a linear `Ur c` field (kept unchanged and unevaluated) via linear-generics' Template Haskell, and for types with a parameter-independent nonlinear field via a hand-written `Generic1` instance.
- `foldBorrowVia` and `traverseBorrowOf_` in `Control.Monad.Borrow.Pure.Experimental.Loop`.
- Componentwise `upcast` for `Maybe`, `NonEmpty`, and `Identity`.
- `Subtype1` and `upcast1` in `Data.Coerce.Directed` (also exported from `Control.Monad.Borrow.Pure.BO` and `Data.Coerce.Directed.Unsafe`), with `Generically1` deriving and built-in instances for `[]`, `Maybe`, `NonEmpty`, `Identity`, `(,) c`, `Either c`, `FUN p c`, `BO α`, `Share α`, `Lend α`, and `After α` (`Mut α` has none because it is invariant).
- `Control.Monad.Borrow.Pure.BO.Unsafe` exports `restoreWithEnd`, `reviveAliasWithEnd#`, `endHere`, and `withEndL` for custom `After`-discharging delimiters.

### Performance

- `parBO` has higher overhead and retains finished branch threads longer due to exception handling; fine-grained fork-joins are noticeably slower, and `parBO`-based divide-and-conquer is slightly slower.
- `reclaim`, `runBO`/`modifyBO`/`modifyBO_`, `After`-discharging scopes (`sharing'`, `reborrowing'`, `reborrowings'`, `srunBO`), and `Linearly`-taking allocations are slightly slower and allocate slightly more; `sharing`, `reborrowing`, and the `_` variants are unaffected.
  Unforced chains of `modifyBO_` calls also allocate more and accumulate delayed updates unless forced.
- Storing values in `Ref` or element-owning vectors and building vectors via `fromList` are slightly slower due to WHNF evaluation (at `One`, the multiplicity-polymorphic `fromList` also allocates more per element); owner-level `Ref` operations are slower across multiple capabilities.
- `modifyBoxedVector` is slower by one pass; `clone` of a boxed vector of references allocates more (plain value vectors are unchanged); `clone` of a linear-base `Array` is slightly slower (especially on GHC 9.10), and repeated clones in a loop now allocate a fresh array each time.
- Both Robin Hood hash maps are noticeably slower on consecutive-integer keys (which now mix hashes instead of landing sequentially without collisions), while well-distributed hashes are roughly unchanged.
- `ChaseLev` steals are slower (more so on x86-64), with no measurable impact on `qsortDC` or `fftDC`.
- `foldBorrow` over lists and `NonEmpty` allocates more.
- Growing an unboxed growable vector via `push` allocates less; other growable operations are unchanged.

## 0.1.0.0 - 2026-09-19

### Breaking changes

- `Alias` carries its lifetime in the alias kind instead of as its own parameter, so a kind-polymorphic function can abstract over an alias including its lifetime:

    ```haskell
    -- before
    newtype Alias ak α a = UnsafeAlias a
    data AliasKind = Borrow BorrowKind | Lend
    -- after
    newtype Alias ak a = UnsafeAlias a
    data AliasKind = Borrow BorrowKind Lifetime | Lend Lifetime
    ```

  `Mut α`, `Share α` and `Lend α` are unchanged for users.
  The bundle is now `Aliases k xs`, with `Borrows bk α`, `Muts α`, `Shares α` and `Lends α` as synonyms; `Experimental.Loop` no longer re-exports its constructors, and `Experimental.Borrows` absorbs the reborrow instances from `Experimental.Reborrowable`.
- `Reborrowable` takes the lifetime through associated types, so an instance is written for the applied type:

    ```haskell
    -- before
    class Reborrowable bor where
      locally' :: bor α a %1 -> (forall β. bor (β /\ α) a %1 -> BO (β /\ α') (After β r)) %1 -> BO α' (r, bor α a)
    -- after
    class (bor ~ WithLifetime bor (LifetimeOf bor)) => Reborrowable bor where
      type LifetimeOf bor :: Lifetime
      type WithLifetime bor (β :: Lifetime) :: k -> Type
      locally' :: bor a %1 -> (forall β. WithLifetime bor (β /\ LifetimeOf bor) a %1 -> BO (β /\ α') (After β r)) %1 -> BO α' (r, bor a)
    ```

- `Data.Vector.Mutable.Linear.Borrow`'s `toVector` and `toList` require `Movable` rather than `Copyable`, and are now \(O(n)\): each element goes through `move`, which is what hands a linearly owned buffer to a GC-owned result.
- `Affine (Aliases k xs)` is constrained to borrow kinds, so a `Lends` bundle can no longer be discarded in safe code, matching the scalar `Lend`.
- `Control.Concurrent.STM.TMDeque` and `TMDequeRingBuffer` are removed; the scheduler runs on `Control.Concurrent.Queue.ChaseLev`.
- `DivideConquer` is now generalized to run on generic vector and qsort benchmarks are now run against unboxed vectors.

### Clarified

- `Copyable.copy` must complete the copy and return it in WHNF.
  This was always the contract — a `copy` returning a thunk that still reaches into the borrowed structure was never sound — but nothing stated or enforced it.
  The class Haddock now says so, and the generic machinery forces each component copy, so derived instances discharge it for free.

### New

- Five borrow-aware mutable vector families beside the existing boxed `Data.Vector.Mutable.Linear.Borrow`.
  Element-owning: fixed unboxed, and growable boxed and unboxed.
  Backend-generic and *not* element-owning, with GC-owned entries and \(O(1)\) consuming freeze: `Data.Vector.Generic.Mutable.Linear.Borrow.Unrestricted` and its growable counterpart.
  `…Borrow.Experimental.Multiplicity` parameterizes the same storage by element multiplicity.
- The growable families keep their length and backing buffer behind a stable header, and project the initialized prefix through `getContents` or the rank-2 `withContent`/`withContent_` as a fixed borrow of the same kind and lifetime.
  Growth replaces the buffer, so it is unavailable while a content borrow is live.
- Added a Robin Hood hash table with backward-shift deletion.
  `Data.HashMap.RobinHood.Mutable.Linear` is the owned table, whose operations are ordinary linear functions; `Data.HashMap.RobinHood.Mutable.Linear.Borrow` keeps one behind a linear `Ref` so that it can be mutated, and grown, through a `Mut` borrow.
  Its keys and values are GC-owned, and it caches a fingerprint per slot so that a key with a cheap hash and an expensive equality is rejected without a full comparison.
  This adds a dependency on `hashable`.
- `subShare` shortens a `Share` without opening a scope, and `Par` is an applicative for parallel composition inside `BO`, with directly inlinable methods.
- `BO.Unsafe` exports `unsafeCastAlias`, a `coerceLin` retagging that replaces a bare `unsafeCoerce`.
- The divide-and-conquer scheduler now correctly exposes `Result` to allow users to write their own algorithm.
  Now it further supports non-trivial "conquer" phase and now comes with FFT example.

### Performance

- Delimiting a sublifetime got much cheaper in `srunBO`/`srunBO_`, `sharing`/`sharing'`/`sharing_`, `reborrowing`/`reborrowing'`/`reborrowing_` and `reborrowings`/`reborrowings'`/`reborrowings_`.
  The `slow` flag restores the old, safe-but-slow implementation.
  Measured on a scope-dominated microbenchmark, the plural scopes went from 40 bytes and 4.5 ns per crossing to 0 bytes and 1.2–1.6 ns.
  The FFT example picks this up through `iterReborrowing_`, which crosses a plural scope per iteration of its setup phase: −4.8% allocation and −5.6% wall at 2^20 points.

## 0.0.0.0 -- 2026-05-05

This is the first release on Hackage :tada:
Please refer to our paper for details.
Besides the parts covered by the paper, we are providing the following experimental features:

- Bulk borrows by `Borrows` heterogeneous list.
- `Reborrowable` type class for abstraction over reborrowable borrow-like objects.
- Looping structure.
- Record splitting.
