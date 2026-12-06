{-# LANGUAGE BlockArguments #-}
{-# OPTIONS_GHC -Wno-missing-methods -Wno-orphans #-}

module Control.Monad.Borrow.IO.ForgedImpureSpec (
  module Control.Monad.Borrow.IO.ForgedImpureSpec,
) where

import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad.Borrow.BO
import Control.Monad.Borrow.Unsafe (unsafeBOToSystemIO)
import Control.Monad.IO.Class.Linear (liftSystemIOU)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import Prelude.Linear (Ur)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

data CustomUnguardedWorld

-- Keep this bodiless instance isolated from other tests: omitting 'liftLinIO' must fail at runtime rather than authorize IO.
instance Impure CustomUnguardedWorld

test_forgedImpure :: TestTree
test_forgedImpure = testCase "a bodiless Impure instance cannot run effects" do
  happened <- newIORef False
  let action :: BO' CustomUnguardedWorld Static (Ur ())
      action = liftSystemIOU (writeIORef happened True)
  result <- try @SomeException $ unsafeBOToSystemIO action >>= evaluate
  case result of
    Left exception ->
      assertBool ("unexpected exception: " <> displayException exception) $
        "liftLinIO" `isInfixOf` displayException exception
    Right _ -> assertFailure "a forged Impure instance ran successfully"
  readIORef happened >>= (@?= False)
