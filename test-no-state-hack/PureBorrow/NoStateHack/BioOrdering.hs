{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -Wno-name-shadowing -O2 -fno-state-hack -ffull-laziness #-}

{- | BIO closed-run allocation and reclaim-ordering kernels, built with @-fno-state-hack -ffull-laziness@.

Verifies that 'runBIO', 'runBIO_', 'runBIOLend' and 'execBIO' neither coalesce closed allocations nor serve stale reads of reclaimed owners when the state hack is disabled.
-}
module PureBorrow.NoStateHack.BioOrdering (
  twoMkRefBIO,
  twoMkRefBIOInline,
  twoMkRefRunBIO,
  callTwiceMkRefBIO,
  reclaimViaRunBIO,
  reclaimViaRunBIOLend,
  reclaimViaExecBIO,
  reclaimViaSrunBOBIO,
  ownerOldDupRunBIO,
  ownerOldDupExecBIO,
) where

import Control.Functor.Linear qualified as Control
import Control.Monad.Borrow.BO (evaluateBO)
import Control.Monad.Borrow.IO
import Control.Monad.Borrow.Lifetime.Token (SomeNow (..), endLifetime, newLifetime, withEnd)
import Control.Monad.Borrow.Pure
import Control.Monad.Borrow.Unsafe (unsafeBOToLinIO)
import Data.Ref.Linear qualified as Ref
import Data.Ref.Linear.Borrow qualified as RefB
import GHC.Exts (RealWorld)
import Prelude.Linear
import System.IO.Linear qualified as L
import Unsafe.Linear qualified as Unsafe
import Prelude qualified as NonLinear

readBoth :: Ref.Ref Int %1 -> Ref.Ref Int %1 -> Ur (Int, Int)
readBoth r1 r2 = case move (Ref.free r1) of
  Ur !a -> case move (Ref.free r2) of
    Ur !b -> Ur (a, b)

mkRefBIO :: L.IO (Ref.Ref Int)
{-# NOINLINE mkRefBIO #-}
mkRefBIO = runBIO_ (asksLinearly (Ref.new (0 :: Int)))

mkRefBIOInline :: L.IO (Ref.Ref Int)
{-# INLINE mkRefBIOInline #-}
mkRefBIOInline = runBIO_ (asksLinearly (Ref.new (0 :: Int)))

-- | Two closed 'runBIO_' allocations must be distinct references; expected @(k, 0)@.
twoMkRefBIO :: Int -> IO (Int, Int)
{-# NOINLINE twoMkRefBIO #-}
twoMkRefBIO k = L.withLinearIO Control.do
  r1 <- mkRefBIO
  r2 <- mkRefBIO
  Control.pure (readBoth (Ref.atomicModify_ (+ k) r1) r2)

-- | Two inlined closed 'runBIO_' allocations must be distinct references; expected @(k, 0)@.
twoMkRefBIOInline :: Int -> IO (Int, Int)
{-# NOINLINE twoMkRefBIOInline #-}
twoMkRefBIOInline k = L.withLinearIO Control.do
  r1 <- mkRefBIOInline
  r2 <- mkRefBIOInline
  Control.pure (readBoth (Ref.atomicModify_ (+ k) r1) r2)

mkRefRunBIO :: L.IO (Ref.Ref Int)
{-# NOINLINE mkRefRunBIO #-}
mkRefRunBIO = runBIO Control.do
  r <- asksLinearly (Ref.new (0 :: Int))
  pureAfter r

-- | Two closed 'runBIO' allocations must be distinct references; expected @(k, 0)@.
twoMkRefRunBIO :: Int -> IO (Int, Int)
{-# NOINLINE twoMkRefRunBIO #-}
twoMkRefRunBIO k = L.withLinearIO Control.do
  r1 <- mkRefRunBIO
  r2 <- mkRefRunBIO
  Control.pure (readBoth (Ref.atomicModify_ (+ k) r1) r2)

bumpFreshBIO :: Int -> IO Int
{-# NOINLINE bumpFreshBIO #-}
bumpFreshBIO k = L.withLinearIO Control.do
  r <- mkRefBIO
  case Ref.atomicModify (\x -> case move x of Ur y -> (y, y + k)) r of
    (old, r') -> case move old of
      Ur !old' -> Ref.free r' `lseq` Control.pure (Ur old')

-- | Calling a closed 'runBIO_' allocator twice must see 0 each time; expected @(0, 0)@.
callTwiceMkRefBIO :: IO (Int, Int)
{-# NOINLINE callTwiceMkRefBIO #-}
callTwiceMkRefBIO = do
  !a <- bumpFreshBIO 7
  !b <- bumpFreshBIO 8
  NonLinear.pure (a, b)

bump :: Mut α (Ref.Ref Int) %1 -> BIO α ()
bump m = consume Control.<$> RefB.modify (+ 1) m

-- | Reclaim through 'runBIO' after bumping; expected @seed + 1@.
reclaimViaRunBIO :: Int -> IO Int
{-# NOINLINE reclaimViaRunBIO #-}
reclaimViaRunBIO seed = withBIO Control.do
  (m, lend) <- borrowLinearlyM (Ref.new seed)
  bump m
  pureAfter (move (Ref.free (reclaim lend)))

-- | Reclaim through 'runBIOLend' after bumping; expected @seed + 1@.
reclaimViaRunBIOLend :: Int -> IO Int
{-# NOINLINE reclaimViaRunBIOLend #-}
reclaimViaRunBIOLend seed = L.withLinearIO Control.do
  r <- runBIOLend Control.do
    (m, lend) <- borrowLinearlyM (Ref.new seed)
    bump m
    Control.pure lend
  Control.pure (move (Ref.free r))

-- | Reclaim through explicit 'execBIO' + 'endLifetime' + 'withEnd'; expected @seed + 1@.
reclaimViaExecBIO :: Int -> IO Int
{-# NOINLINE reclaimViaExecBIO #-}
reclaimViaExecBIO seed = L.withLinearIO Control.do
  lin <- unsafeBOToLinIO (askLinearly @Static @RealWorld)
  case newLifetime lin of
    MkSomeNow now -> Control.do
      (finished, after) <-
        execBIO
          ( Control.do
              (m, lend) <- borrowLinearlyM (Ref.new seed)
              bump m
              pureAfter (move (Ref.free (reclaim lend)))
          )
          now
      case endLifetime finished of
        Ur end -> Control.pure $! withEnd end after

-- | Reclaim inside 'srunBO' inside 'BIO', forced before another effect; expected @seed + 1@.
reclaimViaSrunBOBIO :: Int -> IO Int
{-# NOINLINE reclaimViaSrunBOBIO #-}
reclaimViaSrunBOBIO seed = withBIO Control.do
  r <- asksLinearly (Ref.new seed)
  x <- srunBO Control.do
    (m, lend) <- borrowM r
    bump m
    Control.pure (upcast @_ @(After _ Int) (Ref.free Control.<$> reclaim' lend))
  !x <- evaluateBO x
  pureAfter (move x)

-- | Verbatim 0.1.0.0 'Dupable (Ref a)' probe: a pure pre-scope read that returns the same Ref.
oldDup :: Ref.Ref Int %1 -> Linearly %1 -> (Ref.Ref Int, Ref.Ref Int)
{-# INLINE oldDup #-}
oldDup = Unsafe.toLinear2 \r l -> case Ref.free r of !x -> (r, Ref.new x l)

-- | CSE must not serve post-'runBIO' 'Ref.free' from pre-scope 'oldDup'; expected @(1, 0)@.
ownerOldDupRunBIO :: IO (Int, Int)
{-# NOINLINE ownerOldDupRunBIO #-}
ownerOldDupRunBIO = L.withLinearIO Control.do
  lin <- unsafeBOToLinIO (askLinearly @Static @RealWorld)
  case dup2 lin of
    (l0, l1) -> case oldDup (Ref.new (0 :: Int) l0) l1 of
      (r1, r2) -> Control.do
        r1' <- runBIO Control.do
          (m, lend) <- borrowM r1
          bump m
          pureAfter (reclaim lend)
        Control.pure (readBoth r1' r2)

-- | CSE must not serve post-'execBIO' 'Ref.free' from pre-scope 'oldDup'; expected @(1, 0)@.
ownerOldDupExecBIO :: IO (Int, Int)
{-# NOINLINE ownerOldDupExecBIO #-}
ownerOldDupExecBIO = L.withLinearIO Control.do
  lin <- unsafeBOToLinIO (askLinearly @Static @RealWorld)
  case dup2 lin of
    (l0, lin') -> case dup2 lin' of
      (l1, l2) -> case oldDup (Ref.new (0 :: Int) l0) l1 of
        (r1, r2) -> case newLifetime l2 of
          MkSomeNow now -> Control.do
            (finished, after) <-
              execBIO
                ( Control.do
                    (m, lend) <- borrowM r1
                    bump m
                    pureAfter (reclaim lend)
                )
                now
            case endLifetime finished of
              Ur end -> case withEnd end after of
                !r1' -> Control.pure (readBoth r1' r2)
