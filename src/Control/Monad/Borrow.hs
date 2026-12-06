{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE NoImplicitPrelude #-}

{- | Borrowing operations shared by pure, 'System.IO.IO', and downstream worlds.

'BO' is the pure specialization of 'BO\'', and 'BIO' is its 'System.IO.IO' specialization.
The world index is nominal, so a computation cannot change worlds through 'Data.Coerce.coerce' or 'upcast'.
Use "Control.Monad.Borrow.Pure" for the pure prelude and tutorial, or "Control.Monad.Borrow.IO" for effectful runners.
-}
module Control.Monad.Borrow (
  module Control.Monad.Borrow.BO,
  module Control.Monad.Borrow.Clone,
  module Control.Monad.Borrow.Copyable,
  mapConcurrentlyOf,
  forConcurrentlyOf,
  Consumable (..),
  Dupable (..),
  dup,
  dup3,
  Movable (..),
  Ur (..),
) where

import Control.Monad.Borrow.BO
import Control.Monad.Borrow.Clone
import Control.Monad.Borrow.Copyable
import Control.Optics.Linear (Traversal, traverseOf)
import Data.Unrestricted.Linear (Consumable (..), Dupable (..), Movable (..), Ur (..), dup, dup3)
import Prelude.Linear ((.))
import Prelude.Linear qualified as PL

{- | Run a computation on every element that a traversal visits, in parallel, through 'Par'.

The world @w@ must be 'Forkable'.
An exception from the computation of any element is rethrown unchanged, but unlike @mapConcurrently@ from @async@, the computations of the other elements are not all stopped.
The traversal pairs the computations as it combines them, through one 'parBO' for each pair.
A failure stops the computation it is paired with, then the one that its pair is paired with, and so on outwards, but never what a stopped computation started with a nested 'parBO'.
For a list, whose tail is nested to the right, a failure of the last element thus stops every other element, while a failure of the first stops only the computation of the tail, whose elements then run to completion.
In 'BIO', do not rely on an enclosing 'System.IO.IO' @bracket@ or @withForeignPtr@ to outlive those unstopped descendants.
See 'parBO' for when the exception arrives.
-}
mapConcurrentlyOf ::
  forall s t a b α w.
  (Forkable w) =>
  Traversal s t a b ->
  (a %1 -> BO' w α b) ->
  s %1 ->
  BO' w α t
{-# INLINE mapConcurrentlyOf #-}
mapConcurrentlyOf l f = runPar . traverseOf l (Par . f)

-- | 'mapConcurrentlyOf' with its arguments flipped.
forConcurrentlyOf ::
  forall s t a b α w.
  (Forkable w) =>
  Traversal s t a b ->
  s %1 ->
  (a %1 -> BO' w α b) ->
  BO' w α t
{-# INLINE forConcurrentlyOf #-}
forConcurrentlyOf l = PL.flip (mapConcurrentlyOf l)
