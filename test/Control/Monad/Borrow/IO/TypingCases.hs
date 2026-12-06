{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE QualifiedDo #-}
{-# OPTIONS_GHC -O0 -fno-ignore-interface-pragmas #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}
{-# OPTIONS_GHC -fdefer-type-errors -Wno-deferred-type-errors #-}

module Control.Monad.Borrow.IO.TypingCases (
  module Control.Monad.Borrow.IO.TypingCases,
) where

import Control.Concurrent.DivideConquer.Linear (Conquer, DivideConquer)
import Control.Exception (evaluate)
import Control.Functor.Linear qualified as Control
import Control.Monad.Borrow.Affine (aff, pop)
import Control.Monad.Borrow.BO
import Control.Monad.Borrow.IO
import Control.Monad.Borrow.Unsafe (unsafeBOToLinIO, unsafeBOToST, unsafeLiftBIO)
import Control.Monad.ST.Strict (ST)
import Data.Coerce (coerce)
import Data.Coerce.Directed.Unsafe (Subtype1 (..), SubtypeWitness, subtype)
import Data.Vector qualified as Vector
import Data.Vector.Mutable qualified as MV
import Data.Vector.Mutable.Linear.Borrow qualified as BorrowVector
import GHC.Exts (RealWorld)
import Generics.Linear (Generic (..), Generic1 (..))
import Prelude.Linear qualified as Linear
import System.IO.Linear qualified as LinearIO

data CustomWorld

newtype WrappedIO = WrappedIO RealWorld

badWrappedWorldCoercion :: IO Int
badWrappedWorldCoercion =
  LinearIO.withLinearIO (runBIO_ (coerce (Control.pure (Linear.Ur 7) :: forall α. BO' WrappedIO α (Linear.Ur Int))))

badParWorldCoercion :: IO ()
badParWorldCoercion =
  evaluate ((coerce :: Par WrappedIO Static Int -> Par RealWorld Static Int) (Par (Control.pure 1)) `seq` ())

badDCWorldCoercion :: DivideConquer () Static WrappedIO [] Int () -> IO ()
badDCWorldCoercion dc =
  evaluate ((coerce :: DivideConquer () Static WrappedIO [] Int () -> DivideConquer () Static RealWorld [] Int ()) dc `seq` ())

badConquerWorldCoercion :: Conquer () Static WrappedIO [] Int () -> IO ()
badConquerWorldCoercion conq =
  evaluate ((coerce :: Conquer () Static WrappedIO [] Int () -> Conquer () Static RealWorld [] Int ()) conq `seq` ())

badPureLift :: IO Int
badPureLift =
  evaluate $
    Linear.unur
      ( linearly \lin ->
          runBO_ lin (liftSystemIOU (pure 7))
      )

launderWorld :: BIO α a -> BO α a
launderWorld = coerce

badWorldCoercion :: IO Int
badWorldCoercion =
  evaluate $
    Linear.unur
      ( linearly \lin ->
          runBO_ lin (launderWorld (Control.pure (Linear.Ur 7)))
      )

badPureUnsafeLift :: IO Int
badPureUnsafeLift =
  evaluate $
    Linear.unur
      ( linearly \lin ->
          runBO_ lin (unsafeLiftBIO (Control.pure (Linear.Ur 7)))
      )

badCustomRunner :: IO Int
badCustomRunner =
  LinearIO.withLinearIO $
    runBIO_ (Control.pure (Linear.Ur 7) :: forall α. BO' CustomWorld α (Linear.Ur Int))

badCustomExecSource :: IO Int
badCustomExecSource = LinearIO.withLinearIO Control.do
  now <- unsafeBOToLinIO (nowStatic @Static)
  (now, result) <- execBIO (Control.pure (Linear.Ur 7) :: BO' CustomWorld Static (Linear.Ur Int)) now
  pop (aff now) `Linear.lseq` Control.pure result

badCustomExecTarget :: IO Int
badCustomExecTarget = LinearIO.withLinearIO (unsafeBOToLinIO customTarget)
  where
    customTarget :: BO' CustomWorld Static (Linear.Ur Int)
    customTarget = Control.do
      now <- nowStatic
      (now, result) <- execBIO (Control.pure (Linear.Ur 7)) now
      pop (aff now) `Linear.lseq` Control.pure result

badPureRunBIO :: IO Int
badPureRunBIO =
  evaluate $
    Linear.unur
      ( linearly \lin ->
          runBO_ lin (Control.pure (Linear.Ur 7) :: forall α. BIO α (Linear.Ur Int))
      )

badPureRunBOLend :: IO Int
badPureRunBOLend =
  evaluate $
    Linear.unur
      ( linearly \lin ->
          runBOLend lin (Control.do (mut, lend) <- borrowM (Linear.Ur 7); Linear.consume mut `Linear.lseq` Control.pure lend :: forall α. BIO α (Lend α (Linear.Ur Int)))
      )

badPureExecBIO :: IO Int
badPureExecBIO =
  evaluate $
    Linear.unur
      ( linearly \lin ->
          runBO_ lin Control.do
            now <- nowStatic
            case execBO (Control.pure (Linear.Ur 7) :: BIO Static (Linear.Ur Int)) now of
              (now', r) -> Control.pure (pop (aff now') `Linear.lseq` r)
      )

badWithBIOEscapeLinearly :: IO Linearly
badWithBIOEscapeLinearly =
  withBIO Control.do
    lin <- askLinearly
    pureAfter lin

effectfulMutation :: Mut α (BorrowVector.Vector Int) %1 -> BIO α ()
effectfulMutation mut =
  Linear.consume mut `Linear.lseq` Control.do
    Linear.Ur () <- liftSystemIOU (pure ())
    Control.pure ()

badBoxedSTAdapter :: IO (Vector.Vector Int)
badBoxedSTAdapter = evaluate $ BorrowVector.modifyBoxedVector effectfulMutation (Vector.singleton 1)

badBoxedUnsafeSTAdapter :: MV.MVector s Int %1 -> ST s ()
badBoxedUnsafeSTAdapter = BorrowVector.unsafeModifyBoxedMVector effectfulMutation

badUnsafeBOToST :: ST s ()
badUnsafeBOToST = unsafeBOToST (Control.pure () :: BIO Static ())

badGenericBO' :: IO ()
badGenericBO' = evaluate (from (Control.pure () :: BIO Static ()) `seq` ())

badGeneric1BO' :: IO ()
badGeneric1BO' = evaluate (from1 (Control.pure () :: BIO Static ()) `seq` ())

badSubtype1Witness :: SubtypeWitness (BIO Static Int) (BO Static Int)
badSubtype1Witness = subtype1 @(BIO Static) @(BO Static) (subtype @Int @Int)
