# AGENTS.md

This file is the source of truth for coding-agent guidance in this repository.
Keep agent-agnostic project instructions here, and keep tool-specific files as thin adapters.
`CLAUDE.md` is intentionally a symlink to this file so Claude Code and Codex read the same repository policy.

## Overview

**pure-borrow** realizes **Rust-style borrowing in Linear Haskell, purely** — compile-time ownership and memory safety with no runtime overhead, plus safe deterministic parallelism.
It is the artifact of the paper *Pure Borrow: Linear Haskell Meets Rust-Style Borrowing* (Y. Matsushita & H. Ishii, PLDI 2026; [arXiv:2604.15290](https://arxiv.org/abs/2604.15290)).
The package is already released on Hackage (latest release `0.1.0.0`); current work is **incremental improvement** (notably performance) of a published, paper-backed library — so preserve the public API and the soundness invariants unless a change is deliberate.

`Control.Monad.Borrow.Pure` is the umbrella module and carries the full Haddock tutorial; read it before designing changes to the core.

## Language & toolchain

- **GHC 9.10.2+** required (Linear Types); **9.12.4+ recommended** — pinned locally to `ghc-9.12.4` via `cabal.project.local`.
  `tested-with: 9.10.3 || 9.12.4 || 9.14.1`.
- `default-language: GHC2021`, with `LinearTypes` enabled by default everywhere.
- **Interpreter caveat:** GHC < 9.12.3 segfaults evaluating some linear programs in GHCi / the HLS eval plugin (a compiler bug).
  Compiled code is fine on 9.10.2+.
  Use 9.12.3+ if you need the REPL.
  The `pure-borrow-doctests` suite is disabled for GHC < 9.12.3.
- Cabal **nix-style builds only**; `cabal.project` (+ `cabal.project.local`) is the source of truth.
  Do not use stack or invoke `ghc` directly.
  cabal-install ≥ 3.14.2 recommended.

## Build / test / bench / run

`cabal.project` sets the `+examples` flag and `cabal.project.local` enables tests+benchmarks, so locally every component below is buildable.

```bash
cabal build all                       # build the library + all enabled components
cabal build pure-borrow               # just the library

cabal test                            # run all test suites
cabal test pure-borrow-test           # main tasty suite only
cabal test pure-borrow-doctests       # doctests (needs GHC >= 9.12.3)
cabal test pure-borrow-no-state-hack  # owner kernels built with -fno-state-hack
cabal test pure-borrow-unoptimised    # ordering kernels built at -O0, as GHCi runs them

cabal bench qsort-bench               # parallel quicksort benchmark (tasty-bench)
cabal bench fft-bench                 # parallel FFT benchmark (tasty-bench)
cabal bench pure-borrow-bench         # all single-threaded micro-benchmarks (needs -j1)

cabal run qsort -- --help             # quicksort demo executable (needs +examples)
cabal run fft   -- --help             # FFT demo executable (needs +examples)
```

Prefer HLS (via the haskell skill) for iterating; it is far faster than a full `cabal build` for typecheck / hover / go-to-definition / find-references / rename.

#### Running the suites is mandatory

Any change under `src/`, `test/`, `bench/` or `internal-src/` must be validated with a full `cabal build all` followed by `cabal test` **before it is committed**.
Not "when it looks risky" — every time.
A change that only moves code between modules still changes what GHC optimizes and what the Core inspections see.

Run the plain `cabal build all` first, and separately.
`pure-borrow-doctests` extracts its examples from the built library, so `cabal test` on its own can silently exercise a stale build.

#### Build and test at `-O2`

`cabal.project` pins `optimization: 2`, matching the `--enable-optimisation=2` that CI configures with.
Do not work around it with `-O1` or `--disable-optimisation` to save time.
`pure-borrow-inspection` asserts properties of *optimized* Core — that a loop carries no type-class dictionary, that a generic vector specializes.
At `-O1` those assertions hold whether or not the library actually specializes, so a green run at the default level says nothing about whether CI will pass.
This is not hypothetical: a merge that kept every suite green locally at `-O1` failed every GHC in CI on exactly this assertion.

### Tests — tasty + tasty-discover (property tests via `falsify`)

`test/Main.hs` is only the `tasty-discover` driver (`-optF --tree-display`); real tests live in `test/**/*Spec.hs`, in modules mirroring the source tree.
The other test suites have the same layout: the `Main.hs` of `pure-borrow-no-state-hack`, `pure-borrow-unoptimised` and `pure-borrow-inspection` is only the driver, and their tests are the `test_` bindings of the modules it discovers, a `*Spec` module beside each kernel module or, for an inspection, the module that states the obligations.
Filter with tasty's `-p`:

```bash
cabal test pure-borrow-test --test-options='-p "Lifetime"'   # run a subset by pattern
```

`test/Control/Monad/Borrow/Pure/Lifetime/TypingCases.hs` holds type-level (compile-time) constraint checks, not runtime assertions.

A test that needs different code-generation flags gets a component of its own, with the flags in its `ghc-options`, as `pure-borrow-no-state-hack` does.
Set in one module's `OPTIONS_GHC` inside `pure-borrow-test`, `-fno-state-hack` did not take effect, and the tests stayed green against a library they fail when built as their own component.
GHC also does not recompile a module when only that flag changes, so a negative control that toggles it must start from a clean build directory.

A module of `pure-borrow-test` compiled at `-O0`, as its `TypingCases` modules are, must also pass `-fno-ignore-interface-pragmas`.
`-O0` implies `-fignore-interface-pragmas`, and within one `--make` session the first module that loads a library interface decides whether every module after it sees the library's unfoldings.
After a plain `-O0` module, the `-O2` modules of `pure-borrow-test` called `Clone (Array a)` through its dictionary instead of inlining it as user code at `-O2` does, so a test of what the optimiser does to library code tested nothing.
`bash ci/scripts/check-o0-test-modules.sh` checks this rule, and CI runs it.
With the flag, though, `-O0` still inlines the library's `INLINE` functions, which a user's `-O0` module or GHCi never sees.
So a test of what an `-O0` user gets goes into a component of its own, with every test module at plain `-O0`, as `pure-borrow-unoptimised` does.

Two kinds of failing test look superficially alike here, and they encode opposite intentions.
Never convert one into the other.

**"This must not typecheck."** Rejection is the specification, and a case that started compiling would be a soundness bug.
Define the intentionally ill-typed cases in a separate `TypingCases` module compiled with `-fdefer-type-errors -Wno-deferred-type-errors`.
In the corresponding `*Spec.hs`, force each case to WHNF with `evaluate`, catch the exception with `try`, and inspect its diagnostic text.
Do not use `expectFail`, `expectFailBecause`, or another expected-failure wrapper: the test itself must pass only when it observes the intended deferred type error.

**"This ought to hold, but we have not achieved it."** The property is *desirable*, and the failure records a known limitation rather than an invariant.
Write the test as the property you want and wrap it in `expectFailBecause "<why it does not hold yet>"`.
The suite then stays green while the limitation stands, and turns red the day the property starts holding — which is exactly the notification you want.
`test_should_pass` in `test/Control/Monad/Borrow/Pure/LifetimeSpec.hs` is the reference case: transitivity and monotonicity of the outlives relation *should* hold, and the layered `INCOHERENT` instances simply do not derive them today.
Asserting a deferred type error there would claim the opposite — that we intend those properties to be underivable.

Exception verified with GHC 9.12.4: a multiplicity *usage* error, reported as `Couldn't match type 'Many' with 'One'` *arising from multiplicity of* a variable, is rejected while compiling the module even with `-fdefer-type-errors -Wno-deferred-type-errors`; it does not reach the runtime deferred-error path above.
A mismatch between two arrow types (`Expected: Int %1 -> Int`, `Actual: Int -> Int`) is deferred like any other type error.
An instance declaration that fails to typecheck is never observable at run time either: it is rejected outright, or its error is deferred into a method that nothing forces.
Put the cases GHC does not defer, or whose deferred error no evaluation would reach, in `test/typing-fail/` and validate their compile failure using the Cabal-selected compiler.
Each fixture names the diagnostic it must fail with in one or more `-- EXPECT: <text>` lines, free of GHC's locale-dependent quotation marks, and `bash ci/scripts/check-typing-fail.sh` compiles every fixture against the built library and checks that each is rejected with its text.
Run it after `cabal build all`; CI runs it after the test suites.
Gather the cases of one topic in one fixture, each with an `EXPECT` that only its own error contains, such as the source line GHC quotes for it.
GHC reports two identical unsolved constraints only once, and an insoluble error or a multiplicity error can keep another case's error from being reported, so check that each case still fails for its own reason, and keep apart a case that declares an instance the others could resolve to.
Keep errors that GHC does defer, and that forcing a value raises, in `TypingCases`.
A deferred class constraint is raised only when its dictionary is forced, so a case whose function ignores the dictionary (as `upcast` or `withLinearly` do) needs an equality instead, or a method call that forces it.

### Benchmarks & profiling

There are exactly three benchmark suites, all `tasty-bench` executables:

- **`qsort-bench`** (`bench/qsort.hs`) and **`fft-bench`** (`bench/fft.hs`) — the two parallel whole-algorithm suites from the paper.
  Each is a single self-contained `main` module with no `other-modules`; they run under `-N` and take a tasty `--size` option, so they stay separate.
- **`pure-borrow-bench`** (`bench/suite/`) — every single-threaded micro-benchmark (`copy-at`, `growable`, `unboxed`, `multi-store-scan`, `worklist-*`), merged into one `-N1 -T` executable.
  Select a subset with tasty's `-p`; `-j1` is mandatory.

`bench/suite/Main.hs` is only the `tasty-discover` driver; each sub-suite is a module under `bench/suite/PureBorrow/Bench/` exporting a single `test_… :: [Benchmark]`.
Kernels that `pure-borrow-test` or `pure-borrow-inspection` also exercise stay in the `test-bench-common` internal library and are re-exported by a thin module here; kernels used only by the benchmark live under `bench/suite/` directly.
Do **not** add a per-benchmark internal library — that pattern was removed deliberately, and a library is warranted only when a kernel needs a consumer outside its own benchmark.

The driver's `--ingredient` flags rebuild `Test.Tasty.Bench.benchIngredients` (which `tasty-discover` cannot use directly) out of `listingTests` and `PureBorrow.Bench.Ingredients.benchReporter`; the reporters must stay composed or `--csv`/`--svg` become unreachable.
`tasty-discover` imports only modules that export a discovered binding, so `Ingredients` needs no `--ignores`.

Pass options through cabal, e.g. `cabal bench qsort-bench --benchmark-options='--csv bench-results/qsort.csv -j1 --time-mode=wall +RTS -N -s'`.
For profiled runs use the dedicated project file: `cabal --project-file=cabal-bench.project ...` (enables `-fprof-late`/`-fprof-auto` profiling).
CSV/plots land in `bench-results/`.

#### Never call `unsafePerformIO` in a `direct` baseline

A `direct…` kernel exists to show what the plain `vector` API costs, so it must be written the way a user of `vector` would actually write it.
Use `modify` (`Data.Vector.modify`, `Data.Vector.Unboxed.modify`, `Data.Vector.Generic.modify`), which takes a `forall s. MVector s a -> ST s ()` and handles the thaw/freeze internally.
Reach for `STRef` when a kernel needs auxiliary mutable state inside that `ST` action.

Never hand-roll the same thing as `unsafePerformIO (thaw >>= … >>= unsafeFreeze)`.
It is unsound — `unsafePerformIO` gives no guarantee the action runs once, or at all, or is not floated out of a loop — and it also makes the comparison dishonest, because the measured pure-borrow variant is held to a safety standard the baseline is not.
`unsafeFreeze` on a buffer that was reachable from `IO` is exactly the aliasing hazard this library exists to rule out.
The same applies to `unsafeThaw`, `unsafeDupablePerformIO` and `runST . unsafeIOToST`.

This prohibition is about *baselines*, not about the library: trusted `unsafe*` primitives inside `src/` remain a proof obligation as described above, and `unsafePerformIO` is still fine in a test that deliberately observes an effect (for example the `IORef`-based copy/move trackers in the vector specs).

## Adversarial subagent review — mandatory for substantial changes

The changes this repository invites can be wrong in ways that compile cleanly, pass every suite, and still break the guarantee the library exists to provide.
A green build says nothing about whether a new API lets two live `Mut` borrows overlap, or whether an erased scope drops a `Lend` on an exception path.
So for the changes listed below, self-review is not sufficient: delegate the review to **subagents that did not write the change**, and instruct each of them to *refute* the work rather than to confirm it.

### When it applies

Any one of these triggers the requirement:

- a substantial change to an existing API — its signature, multiplicities, constraints, strictness, or documented semantics;
- a new API — a newly exposed function, class, instance, or module, including in `Experimental.*`;
- a performance optimisation of anything under `src/` or `internal-src/`;
- any new use of a `.Unsafe` escape hatch or of `unsafePerformIO`, and any change to the lifetime algebra, the borrow scopes, `runBO`/`srunBO`, or the divide-and-conquer scheduler — however small the diff looks.

It does not apply to documentation, comments, tests, formatting, dependency bumps, or mechanical renames that leave semantics untouched.

### Review twice

Once on the **plan**, before the implementation exists.
A design that admits aliasing is far cheaper to discard than to unpick after it has been written, benchmarked, and threaded through call sites.

Once on the **implementation**, after `cabal build all` and `cabal test` are green and *before* you commit.
Reviewing a red tree wastes the reviewers on failures you already know about.

### One perspective per subagent, at least three

Do not hand a single reviewer the whole checklist; a reviewer asked for everything checks nothing deeply.
Spawn one subagent per lens, each with fresh context, and give it the actual material to work from — the plan text or `git diff`, the paths of the modules it touches, and this file.
Add a fourth reviewer for concurrency whenever the change touches `parBO`, the scheduler, `ChaseLev`, or anything else that can be observed from more than one thread.

**Linear-ownership correctness — leak-freedom and no mutable aliasing.**
Every linearly bound resource is consumed exactly once, on every path including the exception path; `consume` is not being used to paper over a value that should have been reclaimed.
No two live `Mut` borrows can reach overlapping memory: sub-borrows from `splitAt` and the `split*` machinery are genuinely disjoint, and no `Share` outlives the exclusivity it was carved from.
`Lend` is neither duplicated nor dropped, and `reclaim` cannot run before its lifetime ends.
The multiplicity conventions in *Conventions & workflow* hold: `Copyable` versus `Movable` at the right boundary, `move` for every entry of an element-owning container, no shallow capability instance on a polymorphic container.
Any binding whose body reaches an `unsafePerformIO` is `NOINLINE`.

**Soundness.**
The reviewer's job is to try to write a *well-typed user program* that violates an invariant, not to judge whether the code reads plausibly.
A program counts only if its own side keeps every contract: a user-side violation of a contract is not an unsoundness of the API, whatever the program does after it.
The reviewer must not confuse the two.
Among the violations are a function that calls itself again on the same arguments without decreasing them, an instance that leaves out a class method, an instance whose context holds only by assuming that instance itself, as `instance C => C` does, a lawless instance such as a `Generic` instance that is not an isomorphism, and anything like these.
The reviewer sets such a case aside in one line and does not report it as a finding.
Can a lifetime escape its scope; can the new signature be instantiated at `Static` to launder a borrow; does a new `INCOHERENT` instance admit a witness the outlives relation should not have?
Every new `unsafe*` use must come with a stated invariant and an argument for why it holds — an unstated one is a finding.
Check that the "this must not typecheck" cases still fail to typecheck, and that a new API surface came with its own cases in `TypingCases` or `test/typing-fail/`.

**Performance.**
No claim of a speedup without measurements: the relevant suite from *Benchmarks & profiling*, run before and after, with the numbers quoted.
The change must not regress the optimized Core that `pure-borrow-inspection` asserts — no dictionary reintroduced into a loop, no lost specialization, no new allocation or closure in a hot path, no worker/wrapper or inlining opportunity destroyed.
When the change touches the erased scopes, A/B it against `--flags=+slow` and confirm the two remain observationally equivalent.

### Handling what comes back

A useful finding names a concrete failure — a program that typechecks and should not, an interleaving, a path that leaks, a benchmark number — not a vague unease.
Tell reviewers to default to "not established" when they are uncertain rather than to wave a case through, and to say plainly which of their findings they could not substantiate.

Every finding is then either fixed or rebutted in writing, in the commit body or as a source comment where the reasoning belongs.
Never drop one silently, and never commit while a soundness or ownership finding is unresolved — for those two lenses, when the reviewer and the author disagree, the conservative reading wins until someone produces the argument that settles it.
A performance finding may be accepted as a known cost, provided the cost is recorded.
A reported case that rests on a user-side violation of a contract, as *Soundness* lists them, is not a finding of any lens: set it aside, neither fixing it nor asking the maintainer to decide on it.

## Architecture

Everything lives under `src/`.
The public entry point is `Control.Monad.Borrow.Pure`.

### Module-suffix convention (strict — respect the boundary)

- **No suffix = safe public API.** User/application code should import only these (`Control.Monad.Borrow`, `Control.Monad.Borrow.Pure`, `Control.Monad.Borrow.IO`, `Control.Monad.Borrow.BO`, `Data.Vector.Mutable.Linear.Borrow`, `Data.Ref.Linear.Borrow`, `Control.Concurrent.DivideConquer.Linear`, `…/Lifetime.hs`, `…/Lifetime/Token.hs`, …).
- **`.Internal` = real definitions, `{-# OPTIONS_HADDOCK hide #-}`.** Exposed (so other modules can import) but omitted from docs; contains the actual newtypes and the `Unsafe*` constructors.
- **`.Unsafe` = trusted escape hatches** (`unsafeSystemIOToBO`, `Alias(..)`, `reviveAlias`, `LinearOnly(..)`, `unsafeCastBO`, `unsafeLiftBIO`, …).
  Every use is a proof obligation that lifetime/linearity invariants hold.
  Only the data-structure and scheduler modules should import these.
- **`Utils` / `Utils/**` = truly private** (`other-modules`, not exposed).
- **`Experimental.*`** modules are exposed but unstable (`Borrows`, `Loop`, `Reborrowable`, and `Data.Record.Linear.Borrow.Experimental.*` record-splitting).

### Core: the `BO'` / `BO` / `BIO` monad — `src/Control/Monad/Borrow/Internal.hs`

`BO' w α a` is morally a **linear `ST` monad** indexed by a nominal *world* `w` (`Pure` for pure `BO`, `RealWorld` for effectful `BIO`, or a custom downstream world) and a *lifetime* `α` (kind `Lifetime`).
Run pure `BO` with `runBO`/`runBO_`/`runBOLend`, effectful `BIO` with `runBIO`/`runBIO_`/`runBIOLend`/`withBIO`, and ephemeral sublifetimes in any world with `srunBO`/`srunBO_`.
Purity of parallelism (`parBO`, requiring `Forkable w`) is provided by trusted `unsafe*` primitives that fork real IO and `evaluate` into `MVar`s — observationally pure in `Pure` thanks to the phantom-state + linearity discipline.

Borrow types are all one zero-cost representation, `Alias ak α a`:
- `Mut α a` — mutable/exclusive borrow (affine + `LinearOnly`).
- `Share α a` — shared/read-only borrow (`Dupable`+`Movable`, freely copied/dropped).
- `Lend α a` — the capability to `reclaim` the original once the lifetime ends.
- Intro/elim: `borrow`, `share`, `reborrow`, `reclaim`/`reclaim'`, plus `split*` machinery (generic, via `Generics.Linear`) that turns a borrow of a structure into a structure of borrows.

### Lifetimes — `src/Control/Monad/Borrow/Lifetime/`

- `Lifetime/Internal.hs` — the type-level algebra: `Lifetime = Al Nat | (:/\) | Static`, a free bounded lower-semilattice; `/\` is meet.
  The outlives relation `(<=)`/`(>=)` is a layered class hierarchy with explicit GADT witnesses and `INCOHERENT` instances that hand-implement transitivity/associativity of subtyping (no typechecker plugin).
  The `INCOHERENT` instance `Coercible a b => a <: b`, and `deriving via` for `(<:)`, whose witness is representational in its target, rely on every lifetime parameter of the library having a nominal role: give one to any new type indexed by a lifetime, with a `type role` annotation where GHC would infer a weaker role.
- `Lifetime/Token/Internal.hs` — zero-cost value-level tokens (`Now`, `EndToken`/`End`, `newLifetime`), the `After α a` finalizer monad, and the linearity witnesses (`Linearly`, `linearly`, `LinearOnly`).
  Several `NOINLINE`/`noinline` annotations here deliberately defeat CSE / full-laziness that would otherwise duplicate linear tokens — **do not "clean these up".**
  Likewise `Linearly`, `Now` and `EndToken` are newtypes over an empty closed type family, and their constructors never leave this module, so that a token forced by user code stays unknown to the optimizer; never make one a type with a single nullary constructor, or a newtype over one (Note [Tokens are opaque values]).
  A function that makes a token from another hands the same value on, as `newLifetime` and `endLifetime` do, and one that only receives a token forces it, unless it is applied through `noinline`: a caller's worker drops an argument that the function ignores and puts a constant in its place.
  One that returns two tokens must be `NOINLINE` and applied through `noinline`, as `dup2` is, since two tokens that are one value are one expression.
  Only such a function, or an `OPAQUE` one that takes no token (`endHere`, `reviveAliasWithEnd#`), may build a token from constants.
  A copy of a shared value must depend on something of its own, or GHC merges two copies of one value, as it did for the clones of a loop.
  Make the copy with IO actions in the state thread, or pass a `Linearly` of its own to a copy function that is `NOINLINE` and applied through `noinline`, as `copyUnconsumed` in the Robin Hood table is.
  Short of either, a pure copy does not do even when evaluated in the state thread, and neither does a token consumed beside the copy or passed to a function that is only `NOINLINE` or only `OPAQUE`.
  And `withEnd` does not force its token, which keeps it opaque until `reviveOwner` (Note [Owners handed back by reclaim]).

The same rule applies wherever a binding's own body calls `unsafePerformIO`: mark it `NOINLINE`, and mark any class method that reaches one — `Consumable`'s `consume` for the vector owners is the recurring case.
Inlining hands GHC a licence the linear types do not: it can duplicate the call across use sites or float it out of a scope, and each surviving copy runs the effect again.
This bites even when the action only *reads*, as an element-consuming traversal does, because running it twice consumes every element twice.
`INLINE` on such a binding is a bug, not a tuning choice.
An ordinary `IO` worker that does not itself call `unsafePerformIO` may stay `INLINE`; it is the `unsafePerformIO` occurrence that must be kept unique.

Two related obligations have their own Notes.
A pure primitive that opens its own `runRW#` and allocates or writes must call `noDuplicate#` before the effect, as `unsafePerformIO` does, because a result stored unevaluated behind a `Share` can be forced by two threads at once (Note [Pure Ref primitives run their effects at most once]).
And a delimiter that hands back a borrow restores it through `reviveAlias`, while one that discharges an `After` takes its `EndToken` from the state thread rather than applying `UnsafeEnd` (Note [Restoring a borrow must break its Core identity], Note [Owners handed back by reclaim]).

### Parallel divide-and-conquer — `src/Control/Concurrent/DivideConquer/Linear.hs`

A borrow-safe **work-stealing/work-sharing** divide-and-conquer skeleton.
The user supplies a `DivideConquer` record (`initialise`/`divide`/`conquer`); `divide` splits a `Mut` borrow into a traversable of disjoint sub-borrows in the parent lifetime.
Substrate:
- `src/Control/Concurrent/Queue/ChaseLev.hs` — lock-free Chase-Lev deque.
- `…/DivideConquer/Utils/QueuePool.hs` — the hybrid steal/share scheduler.
- `…/Utils/Semaphore.hs`, `…/Utils/OnceChan/Linear.hs` — linear sync + one-shot channels.

Worked examples exported here: `qsortDC`/`fftDC` (scheduler-backed).
Simpler baselines: `sequentialDivideAndConquer'`, `naiveDivideAndConquer'` (fork-per-node via `parBO`).

### Borrow-aware mutable vector — `src/Data/Vector/Mutable/Linear/Borrow.hs`

`Vector a` owns each element *linearly* (so it can nest other mutable resources); it is `LinearOnly` and intentionally **not** `Copyable`.
`splitAt` splitting a borrow into two disjoint sub-borrows is the key primitive for parallelism.
Includes a demonstrative in-place parallel `qsort` (budgeted `parBO`; the heavier version is `qsortDC` above).

### Agent plugins — `agent-plugins/`

The user-facing `linear-haskell` and `pure-borrow` skills ship as [Agent Plugins](https://agent-plugins.org/specification), listed for Claude Code, Codex, and Cursor by `.claude-plugin/marketplace.json`, `.agents/plugins/marketplace.json`, and `.cursor-plugin/marketplace.json`.
They are documentation for *users* of the library, not guidance for working on this repository, and `agent-plugins/README.md` tells those users what the plugins are and how to install them.
What a maintainer of the plugins needs to know goes here, not in that README.

- A change to the public API is not done until the affected skill text, signatures, and examples are updated.
- Recompile every code example you touch against the pinned GHC and against GHC 9.10.3, since the skills document version differences.
- `SKILL.md` frontmatter takes only the Agent Skills fields (`name`, `description`, `license`, `compatibility`, `metadata`, `allowed-tools`), and `name` must equal the skill's directory name.
- `plugin.json` has a closed schema; tool-specific settings such as Claude Code's `dependencies` live in the marketplace files.
  Nothing inside a plugin may point outside its directory, which is why each plugin carries its own copy of `LICENSE`.
- The entries in `.agents/plugins/marketplace.json` repeat the plugin metadata on purpose: Codex releases before 0.146 have no Agent Plugins support and build their manifest from those entries, while newer ones read `plugin.json`.
- The plugins carry no `version`, neither in `plugin.json` nor in the marketplace files, and none is to be added: Claude Code then takes the commit as the version, as Codex and Cursor do for a Git marketplace in any case, so a user gets what is on the branch they track and a change to a skill needs no bump.
  Which pure-borrow a skill documents is `pure-borrow-version` in its metadata instead, written with its minor component as in `0.2.0`, and the only place in the skill that names the number; change it together with the version in `pure-borrow.cabal`.

## Conventions & workflow

- **`(<>)` over `(++)`** for all concatenation, including lists and strings.
- **One sentence per line.** Never fold a line in the middle of a sentence — insert a newline only at a sentence boundary, and let the editor soft-wrap whatever is long.
  This governs every kind of prose you write: Markdown files, Haddock and ordinary source comments, and commit-message bodies.
  It keeps diffs sentence-scoped, so rewording one sentence never reflows the paragraph around it.
- **Golden rule: Haddock never describes implementation details.** A Haddock comment tells a user what a function does and what they must guarantee; how it is implemented, and why, goes in a plain comment at the code or in a `Note [...]` cited from there, never from the Haddock.
- **Golden rule: Haddock never mentions a development note.** There are two kinds of comment, for two readers.
  A Haddock comment appears in the API reference and carries only what a user needs to use the API.
  A development note, `Note [...]`, is for whoever maintains the library and never appears in the API reference, so a user cannot follow a pointer to one.
  A Haddock comment therefore never mentions a note at all, not even as "see Note [...]", and that holds for every Haddock comment, including those in `.Internal` and `.Unsafe` modules.
  If a Haddock comment seems to need a note, what goes where is misclassified: put what the user needs in the Haddock comment, the rest in the note, and cite the note from a plain comment at the code.
- **Golden rule: say which module a name comes from when several modules define it differently.** `fromList`, `size`, `swap`, `split`, `Vector` and `HashMap` each have several definitions, so a bare one leaves the reader to guess which is meant: write the qualified name, such as `Data.Vector.Mutable.Linear.Borrow.fromList`, or a description that singles it out, such as the multiplicity-polymorphic vector's `fromList` or linear-base's `Array`.
  A name that only one module defines, or that several modules export unchanged, needs no module, and a module's own documentation may name its own exports bare.
  This holds for every kind of prose: release notes, Haddock, source comments, notes and the agent skills.
  Call a data structure by its full description, such as the multiplicity-polymorphic vector; a shortened one, such as the multiplicity vector, no longer says what it is.
- **`Note [...]` blocks are dev notes, never Haddock.** The convention is GHC's: a note is a named, cross-referenced explanation addressed to whoever maintains the code, and it is cited from elsewhere as ``See Note [Its name]``.
  Write one in a plain block comment — `{- ... -}`, not `{- | ... -}` and not `-- |` — with the name on its own line underlined by `~`, and place it at the top level near what it explains rather than attached to a binding.
  It is not part of the published API: a note explains why the implementation is the way it is, whereas Haddock tells a user what a function does and what they must guarantee.
  Folding one into a Haddock comment publishes internal reasoning on Hackage and makes the note impossible to cite from a second site, since a Haddock comment belongs to exactly one binding.
  Keep the user-facing obligation in the Haddock, and cite the note from a comment at the code it explains.
- **Lifetime parameter names:** quantify lifetime parameters as `α`, `β`, `γ`, using primes or numeric suffixes when more are needed.
  Do not use prose names such as `lifetime`, `scope`, or `inner` for lifetime type variables.
- **Multiplicity determines ownership:** data bound nonlinearly (through an ordinary arrow / `%Many`) is GC-owned.
  Do not require or invoke `Clone`, `Dupable`, or `Consumable` merely to copy, retain, or discard that data, including elements reached through an unrestricted standard container.
  By the Linear Haskell convention, a nonlinearly bindable resource may be consumed repeatedly; exactly-once consumption applies only to a linearly bound resource.
  Therefore final consumption of a linear container may consume its entries without tracking whether an entry originally came from a `%Many` source.
  Follow the multiplicity at the binding/use boundary, not the surface syntax of a datatype constructor: a linearly bound value can be stored in an ordinary-looking polymorphic datatype while the resulting value remains linear.
  Do not give a polymorphic container shallow capability instances merely because its fields lack explicit `%1`; preserve component constraints and operations unless the component type is concretely unrestricted.
- **`Copyable` is separate from nonlinear ownership:** `copy` always consumes a `Borrow` linearly.
  It is not an operation on `%Many` data and must not be used to process an unrestricted source.
  For example, a `V.Vector a ->` source and its elements are GC-owned, so cloning its buffer neither requires `Copyable a` nor calls `copy`.
  Evaluating `copy` must complete the copy and return its result in WHNF, so callers may rely on the copy having completed before the borrow is recovered or its lifetime ends.
- **`Clone` of an element-owning container requires `Clone` of its contents:** clone each piece through a `Share` of it, and never consume the original or write to it.
  Do not reach for `Dupable` there: `dup2` consumes its argument, and linear-base's laws do not say which of the two copies, if either, is the original (Note [Cloning the contents of a shared borrow] in `Data.Ref.Linear.Internal`).
- **Moving into GC ownership requires `Movable`:** when a consuming operation transfers linearly owned contents into an unrestricted `Ur`-wrapped container, require `Movable`, not `Copyable`, and invoke `move` for every owned piece.
  A `Movable` instance may need to deep-copy before returning the GC-owned value; a bare constraint that is never used is not sufficient.
  `Copyable` instead describes copying from a live borrow.
- **Element ownership is an independent container axis:** distinguish element-owning containers, which bind their entries linearly and exclusively own the represented resources, from non-element-owning containers, whose entries are GC-owned and bind nonlinearly.
  Consuming materialization of an element-owning container must invoke `move` for every entry; a non-element-owning container may freeze its backing storage in O(1) because no element crosses from linear into nonlinear ownership.
  Both modes may still linearly own their mutable backing storage.
  Do not infer element ownership from boxed versus unboxed representation, fixed versus growable storage, or mutable versus immutable access: it is a separate design choice.
- **No `package.yaml`/hpack** — edit `pure-borrow.cabal` directly, then run cabal-gild.
  The `exposed-modules`/`other-modules` lists are generated by `-- cabal-gild: discover` pragmas (with `--exclude` globs for `Utils`), so after adding/removing/renaming a module re-run cabal-gild instead of hand-editing the list.
- **Format before compiling**, enforced by CI and by the shared PostToolUse hooks in `.agents/hooks/` (wired from both Claude and Codex config):
  - `.hs`/`.lhs`/`.hsig` → **fourmolu** (config `fourmolu.yaml`; CI pins fourmolu 0.20.0.0).
  - `.cabal`/`cabal.project*` → **cabal-gild** (≥ 1.6).
    Use the integration in your agent (the `haskell-format` / `haskell-cabal-gild` skills, or the hooks) rather than reformatting by hand.
- **Strict warnings** (`common defaults` in `pure-borrow.cabal`): `-Wall -Wcompat -Wunused-packages …`.
  `-Wunused-packages` means a now-unused `build-depends` entry breaks the build — drop deps you stop using.
- **Flags:** both are `manual` and default `False`.
  - `examples` — demo executables + `demo-impl` lib; enabled locally via `cabal.project`.
  - `slow` — restores the previous, sublifetime-allocating implementations of the borrow scopes (`sharing`, `sharing'`, `sharing_`, `reborrowing`, `reborrowing'`, `reborrowing_`), of `srunBO`/`srunBO_` and of `copyAtMut`, behind `-DPURE_BORROW_SLOW_SCOPES`.
    The two variants must stay observationally equivalent: the same test suites run under both, and CI builds `+slow` on the pinned GHC.
    Use it to A/B the erased scopes, or to check whether a suspected miscompilation is attributable to them.
    ```bash
    cabal build all --flags=+slow && cabal test --flags=+slow
    ```
- CI (`.github/workflows/haskell.yml`) runs a GHC matrix (9.10.3/9.12.4/9.14.1 via `ci/configs/*.project`): build, all test suites, `cabal check`, Haddock-for-Hackage, and a fourmolu check.
- **You do not have to test against every GHC version** — that is CI's responsibility, and the per-GHC project files under `ci/configs/` exist precisely for it.
  Locally, work with the pinned `ghc-9.12.4` (from `cabal.project.local`); only reach for another version via `cabal --project-file=ci/configs/ghc-<ver>.project …` when reproducing a version-specific failure.
- Trust the **LSP before a full build**, and prefer **local docs/source over remote** (read the cabal store / `dist-newstyle` / repo-cache before hitting Hackage or remote Hoogle) to avoid loading Haskell's public infrastructure.
- **Commits** must follow **Conventional Commits** style (https://www.conventionalcommits.org) — a `type(scope): summary` subject (e.g. `perf(fft): …`, `fix: …`), with a brief summary of the changes in the message body.
  You **must** make the coauthorship explicit by appending a `Co-authored-by:` trailer.
  - **Do not include internal session information** in commit messages.
    No agent/session metadata trailers such as `Claude-Session:` (or links to session transcripts), and no tool-internal identifiers.
    Keep the message about the change itself; the only agent-related trailer allowed is `Co-authored-by:`.
