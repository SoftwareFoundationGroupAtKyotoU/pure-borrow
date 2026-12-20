{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -fno-spec-constr #-}
{-# OPTIONS_HADDOCK hide #-}

{- |
The FFT butterfly, kept in its own module solely so that
@-fno-spec-constr@ can apply to it and nothing else.

SpecConstr on this loop defeats the specialization that
@pure-borrow-inspection@ requires: at @-O2@ the @combine loop has no
type-class dictionaries@ assertion fails without the flag. Setting the flag
on "Control.Concurrent.DivideConquer.Linear" instead would also disable
SpecConstr for the scheduler, the Chase-Lev queue and the worker loop, which
measures up to 32% slower on @fft.worksteal@. The flag is module-scoped and
has no per-binding form, so a one-binding module is the only way to scope it
correctly.
-}
module Control.Concurrent.DivideConquer.Linear.Internal (
  combineLoop,
) where

import Control.Functor.Linear qualified as Control
import Control.Monad.Borrow.BO
import Data.Complex (Complex)
import Data.Vector.Generic qualified as G
import Data.Vector.Generic.Mutable.Linear.Borrow.Unrestricted qualified as Vector
import Prelude.Linear
import Prelude qualified as P

combineLoop ::
  forall v α w.
  (G.Vector v (Complex Double)) =>
  Int ->
  Complex Double ->
  Int ->
  Complex Double ->
  Mut α (Vector.Vector v (Complex Double)) %1 ->
  BO' w α ()
{-# INLINEABLE combineLoop #-}
combineLoop !half !root !index !weight vector0
  | index >= half =
      Control.pure (consume vector0)
  | otherwise = Control.do
      (Ur evenValue, vector1) <-
        Vector.unsafeGet index vector0
      (Ur oddValue, vector2) <-
        Vector.unsafeGet (half + index) vector1
      let !weightedOdd = weight P.* oddValue
      vector3 <-
        Vector.unsafeWrite
          index
          (evenValue P.+ weightedOdd)
          vector2
      vector4 <-
        Vector.unsafeWrite
          (half + index)
          (evenValue P.- weightedOdd)
          vector3
      combineLoop
        half
        root
        (index + 1)
        (weight P.* root)
        vector4
