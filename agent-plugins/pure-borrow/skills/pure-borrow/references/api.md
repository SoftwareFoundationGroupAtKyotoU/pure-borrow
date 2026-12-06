# Core API by task

Signatures are those of the version this skill documents (`Control.Monad.Borrow` / `Control.Monad.Borrow.Pure`, plus `Control.Monad.Borrow.BO` for the lower-level ones marked *BO* and `Control.Monad.Borrow.IO` for effectful runners marked *IO*).
Always check the Haddock of the installed version when in doubt.

## Types

```haskell
-- Lifetime is a kind; Static is the lifetime that never ends.
type (/\) :: Lifetime -> Lifetime -> Lifetime   -- meet: the longest lifetime shorter than both
type (<=) :: Lifetime -> Lifetime -> Constraint  -- class: α is a sublifetime of β
type α >= β = β <= α

type BO' :: Type -> Lifetime -> Type -> Type    -- world-polymorphic computations during α; a control monad (abstract)
data Pure                                       -- world tag for pure borrowing
type BO  = BO' Pure                             -- pure borrowing computations
type BIO = BO' RealWorld                        -- borrowing computations sequenced in IO
class Impure w                                  -- worlds that allow IO via MonadIO (RealWorld; Pure is Unsatisfiable)
class Forkable w                                -- worlds that allow parBO / Par / divide-and-conquer (Pure, RealWorld)
newtype After α a = After ((End α) => a)        -- post-processing once α has ended
type End :: Lifetime -> Constraint              -- class: evidence that α has ended

type Alias :: AliasKind -> Type -> Type         -- common zero-cost representation
type Borrow bk α a = Alias ('Borrow bk α) a     -- either Mut or Share
type Mut α a       = Borrow 'Mut α a
type Share α a     = Borrow 'Share α a
type Lend α a      = Alias ('Lend α) a

data Linearly           -- linearity witness: Dupable, Consumable, never Movable (abstract)
class LinearOnly a      -- values that only exist in a linear context: owners, Mut, Linearly
```

## Running `BO` and `BIO`

```haskell
linearly     :: Movable a => (Linearly %1 -> a) %1 -> a
runBO        :: Linearly %1 -> (forall α. BO α (After α a)) %1 -> a
runBO_       :: Linearly %1 -> (forall α. BO α a) %1 -> a
runBOLend    :: Linearly %1 -> (forall α. BO α (Lend α a)) %1 -> a
pureAfter    :: ((End α) => a) %1 -> BO' w α (After α a)
modifyBO     :: a %1 -> Linearly %1 -> (forall α. Mut α a %1 -> BO α r) %1 -> (r, a)
modifyBO_    :: a %1 -> Linearly %1 -> (forall α. Mut α a %1 -> BO α ()) %1 -> a
modifyLinearOnlyBO  :: LinearOnly a => a %1 -> (forall α. Mut α a %1 -> BO α r) %1 -> (r, a)
modifyLinearOnlyBO_ :: LinearOnly a => a %1 -> (forall α. Mut α a %1 -> BO α ()) %1 -> a
evaluateBO   :: a %1 -> BO' w α a                                  -- BO

runBIO       :: (forall α. BIO α (After α a)) %1 -> L.IO a         -- IO
runBIO_      :: (forall α. BIO α a) %1 -> L.IO a                   -- IO
runBIOLend   :: (forall α. BIO α (Lend α a)) %1 -> L.IO a          -- IO
withBIO      :: (forall α. BIO α (After α (Ur a))) -> IO a         -- IO
execBIO      :: BIO α a %1 -> Now α %1 -> L.IO (Now α, a)          -- IO
liftBO       :: Forkable w => BO α a %1 -> BO' w α a               -- IO
-- instance Impure w => MonadIO (BO' w α) (liftSystemIOU, liftSystemIO, fromSystemIO)
```

## Linearity witnesses

```haskell
dup           :: Dupable a => a %1 -> (a, a)          -- works on Linearly
consume       :: Consumable a => a %1 -> ()
withLinearly  :: LinearOnly a => a %1 -> (Linearly, a)
askLinearly   :: BO' w α Linearly
asksLinearly  :: (Linearly %1 -> r) %1 -> BO' w α r
asksLinearlyM :: (Linearly %1 -> BO' w α r) %1 -> BO' w α r
nowStatic     :: BO' w α (Now Static)                 -- BO; produced inside a linear computation
```

## Borrowing and reclaiming

```haskell
borrowM         :: a %1 -> BO' w α (Mut α a, Lend α a)
borrowLinearlyM :: (Linearly %1 -> a) %1 -> BO' w α (Mut α a, Lend α a)
borrow          :: a %1 -> Linearly %1 -> (Mut α a, Lend α a)     -- BO; lifetime chosen by the caller
share           :: Borrow bk α a %1 -> Ur (Share α a)
reclaim         :: (End α) => Lend α a %1 -> a
reclaim'        :: Lend α a %1 -> After α a
```

## Sublifetime scopes

```haskell
reborrowing  :: Mut α a %1 -> (forall β. Mut (β /\ α) a %1 -> BO' w (β /\ α') r) %1 -> BO' w α' (r, Mut α a)
reborrowing_ :: Consumable r => Mut α a %1 -> (forall β. Mut (β /\ α) a %1 -> BO' w (β /\ α') r) %1 -> BO' w α' (Mut α a)
reborrowing' :: Mut α a %1 -> (forall β. Mut (β /\ α) a %1 -> BO' w (β /\ α') (After β r)) %1 -> BO' w α' (r, Mut α a)
(<%~)        :: (forall β. Mut (β /\ α) a %1 -> BO' w (β /\ α') r) %1 -> Mut α a %1 -> BO' w α' (r, Mut α a)
(<%=)        :: (forall β. Mut (β /\ α) a %1 -> BO' w (β /\ α') ()) %1 -> Mut α a %1 -> BO' w α' (Mut α a)

sharing      :: Mut α a %1 -> (forall β. Share (β /\ α) a -> BO' w (β /\ α') r) %1 -> BO' w α' (r, Mut α a)
sharing_     :: Consumable r => Mut α a %1 -> (forall β. Share (β /\ α) a -> BO' w (β /\ α') r) %1 -> BO' w α' (Mut α a)
sharing'     :: Mut α a %1 -> (forall β. Share (β /\ α) a -> BO' w (β /\ α') (After β r)) %1 -> BO' w α' (r, Mut α a)
(<$~)        :: (forall β. Share (β /\ α) a -> BO' w (β /\ α') r) %1 -> Mut α a %1 -> BO' w α' (r, Mut α a)
(<$=)        :: (forall β. Share (β /\ α) a -> BO' w (β /\ α') ()) %1 -> Mut α a %1 -> BO' w α' (Mut α a)

srunBO       :: (forall α. BO' w (α /\ β) (After α a)) %1 -> BO' w β a    -- run in an ephemeral sublifetime
srunBO_      :: (forall α. BO' w (α /\ β) a) %1 -> BO' w β a
reborrow     :: (α >= β) => Mut α a %1 -> (Mut β a, Lend β (Mut α a))     -- BO; manual form
```

Note that the `sharing` continuation receives the `Share` unrestricted (plain `->`), while the `reborrowing` continuation receives the `Mut` linearly.
`Control.Monad.Borrow.Experimental.Reborrowable` generalises both as `locally`, `locally_`, `locally'`.

## Subtyping and lifetimes

```haskell
upcast      :: (a <: b) => a %1 -> b      -- e.g. Mut α a <: Mut β a when α >= β
class Subtype1 (f :: k -> Type) (g :: k -> Type)  -- Data.Coerce.Directed, BO (abstract)
upcast1     :: (Subtype1 f g, a <: b) => f a %1 -> g b  -- Data.Coerce.Directed, BO
subShare    :: (α >= β) => Share α a -> Share β a
joinMut     :: Borrow bk α (Mut β a) %1 -> Borrow bk (α /\ β) a
joinLend    :: Lend α (Lend α a) %1 -> Lend α a
coerceShare :: Coercible a b => Share α a %1 -> Share α b
neverEnds   :: (HasCallStack, End Static) => a
```

## Copying and cloning

```haskell
class Copyable a where copy :: Borrow bk α a %1 -> a
copyMut :: Copyable a => Mut α a %1 -> Ur a
class Clone a where clone :: Share α a %1 -> BO' w α a
```

## Splitting

```haskell
splitPair   :: Alias ak (a, b) %1 -> (Alias ak a, Alias ak b)
splitEither :: Alias ak (Either a b) %1 -> Either (Alias ak a) (Alias ak b)
split       :: DistributesAlias f => Alias ak (f x) %1 -> f (Alias ak x)
```

`split` works for `Maybe`, lists, `NonEmpty`, `Identity` and other single-parameter functors, and for your own types via `deriveGenericAnd1` plus `deriving anyclass instance DistributesAlias F`.
It keeps as it is a field of type `Ur c` for a `c` that does not mention the parameter, and a nonlinear field whose type does not mention it; the latter needs a hand-written instance of linear-generics' `Generic1`, shown in [data-types.md](data-types.md).
Use `splitPair`/`splitEither` for tuples and `Either`.

## Parallelism

```haskell
parBO   :: Forkable w => BO' w α a %1 -> BO' w α b %1 -> BO' w α (a, b)
newtype Par w α a = Par (BO' w α a)     -- Data/Control Applicative (when Forkable w) whose (<*>) runs both sides in parallel
runPar  :: Par w α a %1 -> BO' w α a
mapConcurrentlyOf :: Forkable w => Traversal s t a b -> (a %1 -> BO' w α b) -> s %1 -> BO' w α t
forConcurrentlyOf :: Forkable w => Traversal s t a b -> s %1 -> (a %1 -> BO' w α b) -> BO' w α t
```

## Re-exported linear-base classes

`Consumable (..)`, `Dupable (..)`, `dup`, `dup3`, `Movable (..)`, `Ur (..)`.
