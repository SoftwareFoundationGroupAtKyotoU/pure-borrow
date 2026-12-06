{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE QualifiedDo #-}

module WorldsWithBIO where

import Control.Functor.Linear qualified as Control
import Control.Monad.Borrow.BO
import Control.Monad.Borrow.IO
import Data.Ref.Linear qualified as Ref
import Prelude.Linear qualified as Linear

-- This fixture must not typecheck: withBIO takes an unrestricted callback and
-- requires its result inside Ur, so neither escaping Linearly inside Ur nor
-- capturing an outer linearly bound resource is allowed.
-- EXPECT: Couldn't match type
-- EXPECT: arising from multiplicity of
-- EXPECT: pureAfter (Linear.Ur lin)
-- EXPECT: badCaptureLinearRef

badWithBIOEscapeLinearlyUr :: IO Linearly
badWithBIOEscapeLinearlyUr =
  withBIO Control.do
    lin <- askLinearly
    pureAfter (Linear.Ur lin)

badCaptureLinearRef :: Ref.Ref Int %1 -> IO Int
badCaptureLinearRef ref =
  withBIO Control.do
    pureAfter (Linear.move (Ref.free ref))
