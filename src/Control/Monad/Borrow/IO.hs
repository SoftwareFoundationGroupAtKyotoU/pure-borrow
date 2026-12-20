{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE NoImplicitPrelude #-}

{- | Borrowing with effects sequenced in 'System.IO.IO'.

Use 'runBIO' in linear 'L.IO', or 'withBIO' to return an unrestricted result in ordinary 'System.IO.IO'.
The borrowing operations in "Control.Monad.Borrow.BO" and the container modules work in both pure and impure worlds.
Use 'liftSystemIOU' for ordinary 'System.IO.IO' results that are already unrestricted.
'liftSystemIO' instead transfers its result into linear ownership and requires the freshness discipline documented by @linear-base@.

Parallel 'BIO' actions may observe nondeterministic 'System.IO.IO' effects, even though exclusive borrows remain disjoint.
'parBO' runs both branches unmasked on unbound worker threads regardless of the caller's masking state, so a 'BIO' branch that needs masking must install its own mask inside 'liftSystemIOU'.
On a branch exception, 'parBO' stops only its direct sibling and waits for it before rethrowing unchanged; nested 'parBO' grandchildren, 'Control.Concurrent.DivideConquer.Linear.divideAndConquer' workers, and branches after an asynchronous exception to the parent thread are not stopped or joined before unwinding.
Do not rely on an enclosing 'System.IO.IO' @bracket@, @withForeignPtr@, or custom-world arena cleanup to outlive parallel 'BIO' descendants.
-}
module Control.Monad.Borrow.IO (
  BIO,
  runBIO,
  runBIOLend,
  runBIO_,
  withBIO,
  execBIO,
  liftBO,
  MonadIO (..),
) where

import Control.Functor.Linear qualified as Control
import Control.Monad.Borrow.BO
import Control.Monad.Borrow.Internal (execBIO, unsafeBOToLinIO)
import Control.Monad.IO.Class.Linear (MonadIO (..))
import Prelude.Linear
import System.IO.Linear qualified as L

#ifdef PURE_BORROW_SLOW_SCOPES
import GHC.Exts (RealWorld)
#else
import Control.Monad.Borrow.Internal (endHere, withEndL)
#endif

{- | Run a 'BIO' computation and discharge its finalizer after its fresh lifetime ends.

The enclosing linear 'L.IO' action supplies the state token, so lifted effects are sequenced with surrounding 'System.IO.IO'.
-}
runBIO :: forall a. (forall α. BIO α (After α a)) %1 -> L.IO a
{-# INLINE runBIO #-}
#ifdef PURE_BORROW_SLOW_SCOPES
runBIO action = Control.do
  -- Soundness: 'L.IO' is linearly sequenced on 'RealWorld', so obtaining a 'Linearly' token inside it preserves linearity; the rank-2 @forall α.@ prevents borrows from escaping past 'endLifetime'.
  lin <- unsafeBOToLinIO (askLinearly @Static @RealWorld)
  case newLifetime lin of
    MkSomeNow now -> Control.do
      (finished, after) <- execBIO action now
      case endLifetime finished of
        Ur end -> Control.pure $! withEnd end after
#else
-- Soundness: 'BIO' is pinned to 'RealWorld', the rank-2 @forall α.@ prevents any borrow from escaping @action@, and 'endHere' sequences 'withEndL' after every effect of @action@ in the 'L.IO' state thread.
runBIO action = unsafeBOToLinIO Control.do
  !after <- action
  -- The token comes from the state thread, after the computation's effects: see Note [Owners handed back by reclaim] in "Control.Monad.Borrow.Internal".
  end <- endHere
  Control.pure $! withEndL end after
#endif

-- | Run a 'BIO' computation and reclaim the owner after its lifetime ends.
runBIOLend :: forall a. (forall α. BIO α (Lend α a)) %1 -> L.IO a
{-# INLINE runBIOLend #-}
runBIOLend action = runBIO (reclaim' Control.<$> action)

-- | Run a 'BIO' computation whose result does not mention its private lifetime.
runBIO_ :: forall a. (forall α. BIO α a) %1 -> L.IO a
{-# INLINE runBIO_ #-}
#ifdef PURE_BORROW_SLOW_SCOPES
runBIO_ action = runBIO Control.do
  a <- action
  pureAfter a
#else
-- Soundness: 'BIO' is pinned to 'RealWorld', the rank-2 @forall α.@ prevents borrows from escaping, and forcing @!a@ inside 'L.IO' matches '+slow' strictness.
runBIO_ action = unsafeBOToLinIO Control.do
  !a <- action
  Control.pure a
#endif

{- | Run borrowing in ordinary 'System.IO.IO' and return an unrestricted result.

The callback is unrestricted, so it cannot capture a linearly owned resource and can safely be executed again by 'System.IO.IO'.
-}
withBIO :: forall a. (forall α. BIO α (After α (Ur a))) -> IO a
{-# INLINE withBIO #-}
withBIO action = L.withLinearIO (runBIO action)
