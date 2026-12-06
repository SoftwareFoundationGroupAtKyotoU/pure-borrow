{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeAbstractions #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

{- |
This module provides all the safe API of 'BO' monad, including the advanced, low-level combinators that are not meant to be used by most users.
For the conceptual overview, please refer to "Control.Monad.Borrow.Pure", which is the prelude of this package.
-}
module Control.Monad.Borrow.BO (
  -- $header

  -- * Core 'BO' monad
  BO',
  BO,
  BIO,
  Pure,
  Impure (..),
  Forkable,
  liftBO,
  execBO,
  runBO,
  runBOLend,
  runBO_,
  sexecBO,
  scope_,
  srunBO,
  srunBO_,
  askLinearly,
  asksLinearly,
  asksLinearlyM,
  nowStatic,
  evaluateBO,

  -- ** In-place modification with mutable borrows
  modifyBO,
  modifyBO_,
  modifyLinearOnlyBO,
  modifyLinearOnlyBO_,

  -- * Parallel computation
  parBO,
  Par (..),
  runPar,

  -- * Borrowing
  Alias,
  AliasKind,
  BorrowKind,
  Borrow,
  Mut,
  Share,
  Lend,
  subShare,
  coerceShare,
  shareCoercion,
  borrowM,
  borrowLinearlyM,
  sharing',
  sharing,
  (<$~),
  sharing_,
  (<$=),
  reborrowing',
  reborrowing,
  (<%~),
  reborrowing_,
  (<%=),
  share,
  reclaim',
  reclaim,
  pureAfter,
  reborrow,
  joinMut,
  joinLend,

  -- *** Lower-level operators
  borrow,
  borrowLinearOnly,

  -- ** Splitting aliases
  DistributesAlias (),
  split,
  GenericDistributesAlias,
  genericSplit,
  splitPair,
  splitEither,

  -- ** Misc Utilities

  -- *** Manual lifetime reassociation
  assocRBO,
  assocLBO,
  assocBorrowL,
  assocBorrowR,
  assocLendL,
  assocLendR,

  -- * Re-exports
  module Control.Monad.Borrow.Lifetime,
  module Control.Monad.Borrow.Lifetime.Token,
  module Data.Coerce.Directed,
) where

import Control.Functor.Linear qualified as Control
import Control.Monad.Borrow.Internal
import Control.Monad.Borrow.Lifetime
import Control.Monad.Borrow.Lifetime.Token
import Control.Monad.Borrow.Utils (coerceLin)
import Control.Syntax.DataFlow qualified as DataFlow
import Data.Coerce (Coercible)
import Data.Coerce.Directed
import Data.Function qualified as NonLinear
import Data.Functor.Linear qualified as Data
import Data.Type.Coercion (Coercion (..))
import Prelude.Linear

#ifdef PURE_BORROW_SLOW_SCOPES
import Data.Tuple (Solo (..))
#endif

{- |
Runs a 'BO' computation and returns the result of postprocessing 'After' the lifetime has ended.

See also: 'runBOLend' and 'runBO_'.
-}
runBO :: forall a. Linearly %1 -> (forall α. BO α (After α a)) %1 -> a
{-# INLINE runBO #-}
runBO lin bo =
  case newLifetime lin of
    MkSomeNow (now :: Now α) ->
      execBOWith @α @(After α a) bo now \(now, f) ->
        case endLifetime now of
          Ur end -> withEnd @α end f

-- | A variant of 'runBO' that returns the original rsource retained by the 'Lend'er
runBOLend :: Linearly %1 -> (forall α. BO α (Lend α a)) %1 -> a
{-# INLINE runBOLend #-}
runBOLend lin bo = runBO lin Control.do
  lend <- bo
  Control.pure (reclaim' lend)

-- | A variant of 'runBO' that returns the direct value of 'BO' computation.
runBO_ :: Linearly %1 -> (forall α. BO α a) %1 -> a
{-# INLINE runBO_ #-}
runBO_ lin bo = runBO lin Control.do
  a <- bo
  pureAfter a

-- | Flipped version of 'sexecBO'.
scope_ :: forall α β a w. Now α %1 -> BO' w (α /\ β) a %1 -> BO' w β (Now α, a)
{-# INLINE scope_ #-}
scope_ = flip sexecBO

-- | A variant of 'borrow' that obtains 'Linearly' viar 'LinearOnly'.
borrowLinearOnly :: forall α a. (LinearOnly a) => a %1 -> (Mut α a, Lend α a)
{-# INLINE borrowLinearOnly #-}
borrowLinearOnly !a = case withLinearly a of
  (!lin, !a) -> borrow a lin

{- | A variant of 'sharing'' that discards the final result of the computation.
There is also a flipped infix version '(<$=)'.

See also: 'sharing'. For 'Mut'able borrows, see 'reborrowing_'.
-}
sharing_ ::
  forall α α' a r w.
  (Consumable r) =>
  Mut α a %1 ->
  (forall β. Share (β /\ α) a -> BO' w (β /\ α') r) %1 ->
  BO' w α' (Mut α a)
{-# INLINE sharing_ #-}
#ifdef PURE_BORROW_SLOW_SCOPES
sharing_ v k = uncurry lseq Control.<$> sharing v k
#else
sharing_ = unsafeBorrowScope_
#endif

-- | Flipped infix version of 'sharing_', smoewhat analgous to '(Control.<$>)' and @(<%=)@ in @lens@ package.
(<$=) ::
  forall α a α' w.
  (forall β. Share (β /\ α) a -> BO' w (β /\ α') ()) %1 ->
  Mut α a %1 ->
  BO' w α' (Mut α a)
{-# INLINE (<$=) #-}
(<$=) = flip sharing_

{- | A variant of 'sharing'' that returns the direct value of the computation on the shared borrow.
There is also a flipped infix version '(<$~)'.

See also: 'sharing_'. For 'Mut'able borrows, see 'reborrowing'.
-}
sharing ::
  forall α α' a r w.
  Mut α a %1 ->
  (forall β. Share (β /\ α) a -> BO' w (β /\ α') r) %1 ->
  BO' w α' (r, Mut α a)
{-# INLINE sharing #-}
#ifdef PURE_BORROW_SLOW_SCOPES
sharing v k = sharing' v (\mut -> Control.pure Control.<$> k mut)
#else
sharing = unsafeBorrowScope
#endif

-- | Flipped infix version of 'sharing', smoewhat analgous to '(Control.<$>)' and @(<%~)@ in @lens@ package.
(<$~) ::
  forall α a α' r w.
  (forall β. Share (β /\ α) a -> BO' w (β /\ α') r) %1 ->
  Mut α a %1 ->
  BO' w α' (r, Mut α a)
{-# INLINE (<$~) #-}
(<$~) = flip sharing

infix 4 <$~

{- | Executes an operation on 'Share'd borrow in sub lifetime.
You may need @-XImpredicativeTypes@ extension to use this function.

See also: 'sharing' and 'sharing_'. For 'Mut'able borrows, see 'reborrowing''.
-}
sharing' ::
  forall α a α' r w.
  Mut α a %1 ->
  (forall β. Share (β /\ α) a -> BO' w (β /\ α') (After β r)) %1 ->
  BO' w α' (r, Mut α a)
{-# INLINE sharing' #-}
#ifdef PURE_BORROW_SLOW_SCOPES
sharing' v k = DataFlow.do
  srunBO DataFlow.do
    (v, lend) <- reborrow v
    share v & \(Ur v) -> Control.do
      k v Control.<&> \v -> (,) Control.<$> v Control.<*> upcast (reclaim' lend)
#else
sharing' = unsafeBorrowScope'
#endif

{- | Executes an operation on 'Mut'able borrow in sub lifetime.
You may need @-XImpredicativeTypes@ extension to use this function.

See also: 'reborrowing', and 'reborrowing_'. For 'Share'd borrows, see 'sharing', 'sharing'', and 'sharing_'.
-}
reborrowing' ::
  forall α a α' r w.
  Mut α a %1 ->
  (forall β. Mut (β /\ α) a %1 -> BO' w (β /\ α') (After β r)) %1 ->
  BO' w α' (r, Mut α a)
{-# INLINE reborrowing' #-}
#ifdef PURE_BORROW_SLOW_SCOPES
reborrowing' v k = srunBO DataFlow.do
  (v, lend) <- reborrow v
  Control.do
    v <- k v
    Control.pure $ (,) Control.<$> v Control.<*> upcast (reclaim' lend)
#else
reborrowing' = unsafeBorrowScope'
#endif

{- | A variant of 'reborrowing'' that returns the direct value of the operation on the reborrowed mutable borrow.
There is also a flipped infix version '(<%~)'.

See also: 'reborrowing_' and 'sharing'.
-}
reborrowing ::
  forall α a α' r w.
  Mut α a %1 ->
  (forall β. Mut (β /\ α) a %1 -> BO' w (β /\ α') r) %1 ->
  BO' w α' (r, Mut α a)
{-# INLINE reborrowing #-}
#ifdef PURE_BORROW_SLOW_SCOPES
reborrowing mutα k = reborrowing' mutα (\mut -> Control.pure Control.<$> k mut)
#else
reborrowing = unsafeBorrowScope
#endif

-- | Flipped infix version of 'reborrowing', smoewhat analgous to '(Control.<$>)' and @(<%~)@ in @lens@ package.
(<%~) ::
  forall α a α' r w.
  (forall β. Mut (β /\ α) a %1 -> BO' w (β /\ α') r) %1 ->
  Mut α a %1 ->
  BO' w α' (r, Mut α a)
{-# INLINE (<%~) #-}
(<%~) = flip reborrowing

infix 4 <%~

{- |
A variant of 'reborrowing'' that discards the final result of the computation.
There is also a flipped infix version '(<%=)'.

See also: 'reborrowing' and 'sharing_'.
-}
reborrowing_ ::
  forall r α a α' w.
  (Consumable r) =>
  Mut α a %1 ->
  (forall β. Mut (β /\ α) a %1 -> BO' w (β /\ α') r) %1 ->
  BO' w α' (Mut α a)
{-# INLINE reborrowing_ #-}
#ifdef PURE_BORROW_SLOW_SCOPES
reborrowing_ mutα k = reborrowing mutα (Control.fmap consume . k) Control.<&> \((), a) -> a
#else
reborrowing_ = unsafeBorrowScope_
#endif

-- | Flipped infix version of 'reborrowing_', smoewhat analgous to '(Control.<$>)' and @(<%=)@ in @lens@ package.
(<%=) ::
  forall α a α' w.
  (forall β. Mut (β /\ α) a %1 -> BO' w (β /\ α') ()) %1 ->
  Mut α a %1 ->
  BO' w α' (Mut α a)
{-# INLINE (<%=) #-}
(<%=) = flip reborrowing_

infix 4 <%=

-- | Modifies linear resources in-place, together with results.
modifyBO ::
  a %1 ->
  Linearly %1 ->
  (forall α. Mut α a %1 -> BO α r) %1 ->
  (r, a)
{-# INLINE modifyBO #-}
modifyBO v lin k = DataFlow.do
  (lin, lin') <- dup lin
  runBO lin Control.do
    let %1 !(mut, lend) = borrow v lin'
    r <- k mut
    Control.pure $ (r,) Control.<$> reclaim' lend

-- | Modifies linear resources in-place, without results.
modifyBO_ ::
  a %1 ->
  Linearly %1 ->
  (forall α. Mut α a %1 -> BO α ()) %1 ->
  a
{-# INLINE modifyBO_ #-}
modifyBO_ v lin k = DataFlow.do
  (lin, lin') <- dup lin
  runBO lin Control.do
    let %1 !(mut, lend) = borrow v lin'
    k mut
    Control.pure $ reclaim' lend

-- | Modifies linear resources in-place, together with results.
modifyLinearOnlyBO ::
  (LinearOnly a) =>
  a %1 ->
  (forall α. Mut α a %1 -> BO α r) %1 ->
  (r, a)
{-# INLINE modifyLinearOnlyBO #-}
modifyLinearOnlyBO v k = DataFlow.do
  (lin, v) <- withLinearly v
  runBO lin Control.do
    let %1 !(mut, lend) = borrowLinearOnly v
    !r <- k mut
    Control.pure $ (r,) Control.<$> reclaim' lend

-- | Modifies linear resources in-place, together with results.
modifyLinearOnlyBO_ ::
  (LinearOnly a) =>
  a %1 ->
  (forall α. Mut α a %1 -> BO α ()) %1 ->
  a
{-# INLINE modifyLinearOnlyBO_ #-}
modifyLinearOnlyBO_ v k = DataFlow.do
  (lin, v) <- withLinearly v
  runBO lin Control.do
    let %1 !(mut, lend) = borrowLinearOnly v
    k mut
    Control.pure (reclaim' lend)

asksLinearly :: forall r α w. (Linearly %1 -> r) %1 -> BO' w α r
{-# INLINE asksLinearly #-}
asksLinearly k = asksLinearlyM $ Control.pure . k

pureAfter :: forall α a w. ((End α) => a) %1 -> BO' w α (After α a)
{-# INLINE pureAfter #-}
pureAfter a = Control.pure (After a)

{- | Shorten a shared borrow to a sublifetime.

This is the inference-friendly, borrow-kind-fixed variant of 'upcast'. It is
particularly useful when a shared borrow is captured outside a read-only loop
and must be used inside the loop's shorter lifetime.
-}
subShare :: (α >= β) => Share α a -> Share β a
{-# INLINE subShare #-}
subShare shr = upcast shr

coerceShare :: forall b α a. (Coercible a b) => Share α a %1 -> Share α b
{-# INLINE coerceShare #-}
coerceShare = coerceLin

shareCoercion :: forall a b α. (Coercible a b) => Coercion (Share α a) (Share α b)
{-# INLINE shareCoercion #-}
shareCoercion = Coercion

{- |
Borrow a resource linearly for the same lifetime as the ambient 'BO' computation.
Returns the pair of the mutable borrow to the resource, and 'Lend'er to be invoked later to 'reclaim' the resource at the 'End' of the lifetime.

See also 'borrowLinearlyM'.

If you want to borrow a resource indepdendent of the ambient lifetime, you can use 'borrow' instead.
-}
borrowM :: forall a α w. a %1 -> BO' w α (Mut α a, Lend α a)
{-# INLINE borrowM #-}
borrowM !a = asksLinearly \lin -> borrow a lin

-- | A variant of 'borrowM' that does linear allocation first.
borrowLinearlyM :: forall a α w. (Linearly %1 -> a) %1 -> BO' w α (Mut α a, Lend α a)
{-# INLINE borrowLinearlyM #-}
borrowLinearlyM k = asksLinearlyM $ borrowM . k

-- | Runs a 'BO\'' computation within an ephemeral sublifetime and returns the result.
srunBO :: forall β a w. (forall α. BO' w (α /\ β) (After α a)) %1 -> BO' w β a
{-# INLINE srunBO #-}
#ifdef PURE_BORROW_SLOW_SCOPES
srunBO bo = asksLinearlyM \lin ->
  newLifetime' lin \now -> Control.do
    (now, f) <- sexecBO bo now
    Ur end <- Control.pure (endLifetime now)
    Control.pure $! withEnd end f
#else
srunBO bo = Control.do
  after <- unsafeCastBO bo
  -- The token comes from the state thread, after the scope's effects; see Note [Owners handed back by reclaim].
  end <- endHere
  Control.pure $! withEndL end after
#endif

-- | A variant of 'srunBO' that returns the direct value of a 'BO\'' computation.
srunBO_ :: forall β a w. (forall α. BO' w (α /\ β) a) %1 -> BO' w β a
{-# INLINE srunBO_ #-}
#ifdef PURE_BORROW_SLOW_SCOPES
srunBO_ k = Control.do
  -- Bind 'askLinearly' directly rather than through 'asksLinearlyM', which would force @a@ to WHNF and break lazy parity with the erased path.
  lin <- askLinearly
  newLifetime' lin \now -> Control.do
    -- Wrap in 'Solo' so 'sexecBO' forces only the wrapper, keeping '+slow' lazy in @a@ like the erased path.
    (now, MkSolo a) <- sexecBO (MkSolo Control.<$> k) now
    Ur _ <- Control.pure (endLifetime now)
    Control.pure a
#else
srunBO_ = \bo -> unsafeCastBO bo
#endif

{- | A parallel computation applicative functor for the 'BO\'' monad.

All computations chained by '<*>' or 'liftA2' execute in parallel when @w@ is 'Forkable'.
Each '<*>' is a 'parBO', so a traversal nests them.
An exception is rethrown unchanged, but unlike @mapConcurrently@ from @async@, the computations of the other elements are not all stopped: a failure stops only the computation it is paired with in its 'parBO', and whatever that one had started runs to completion.
See 'parBO'.
-}
newtype Par w α a = Par (BO' w α a)
  deriving newtype (Data.Functor, Control.Functor)

type role Par nominal nominal representational

runPar :: forall α a w. Par w α a %1 -> BO' w α a
runPar = coerceLin
{-# INLINE runPar #-}

instance (Forkable w) => Data.Applicative (Par w α) where
  pure = Par NonLinear.. Data.pure
  {-# INLINE pure #-}
  Par f <*> Par x = Par Control.do
    (f, x) <- parBO f x
    Control.pure $ f x
  {-# INLINE (<*>) #-}
  liftA2 f (Par x) (Par y) = Par Control.do
    (x, y) <- parBO x y
    Control.pure $ f x y
  {-# INLINE liftA2 #-}

instance (Forkable w) => Control.Applicative (Par w α) where
  pure = Par . Control.pure
  {-# INLINE pure #-}
  Par f <*> Par x = Par Control.do
    (f, x) <- parBO f x
    Control.pure $ f x
  {-# INLINE (<*>) #-}
  liftA2 f (Par x) (Par y) = Par Control.do
    (x, y) <- parBO x y
    Control.pure $ f x y
  {-# INLINE liftA2 #-}
