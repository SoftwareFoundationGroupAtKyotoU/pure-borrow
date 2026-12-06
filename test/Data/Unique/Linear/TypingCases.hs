{-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -O0 -fno-ignore-interface-pragmas #-}
{-# OPTIONS_GHC -fdefer-type-errors -Wno-deferred-type-errors #-}

module Data.Unique.Linear.TypingCases (
  module Data.Unique.Linear.TypingCases,
) where

import Control.Monad.Borrow.Pure (BO, Borrow, Clone (..), Copyable (..), Share)
import Control.Monad.Borrow.Pure.Affine (Aff, Affine (..))
import Data.Unique.Linear (UniqueSource)
import Generics.Linear (Generic (..))
import Prelude.Linear

-- This must not typecheck: UniqueSource carries an Unsatisfiable Generic guard.
badGeneric :: UniqueSource %1 -> Rep UniqueSource x
badGeneric = from

-- This must not typecheck: UniqueSource is not Copyable.
badCopy :: Borrow bk α UniqueSource %1 -> UniqueSource
badCopy = copy

-- This must not typecheck: UniqueSource is not Movable.
badMove :: UniqueSource %1 -> Ur UniqueSource
badMove = move

-- This must not typecheck: UniqueSource is not Dupable.
badDup :: UniqueSource %1 -> (UniqueSource, UniqueSource)
badDup = dup

-- This must not typecheck: UniqueSource is not Clone.
badClone :: Share α UniqueSource %1 -> BO α UniqueSource
badClone = clone

-- This must not typecheck: UniqueSource is not Affine.
badAff :: UniqueSource %1 -> Aff UniqueSource
badAff = aff
