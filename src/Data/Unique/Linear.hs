{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}

module Data.Unique.Linear (
  UniqueSource,
  new,
  sample,
  split,
  splitN,
  splitV,
  split3,
  split4,
  split5,
) where

import Control.Monad.Borrow.Pure.Lifetime.Token (Linearly)
import Data.Proxy (Proxy (Proxy))
import Data.V.Linear.Internal hiding (consume)
import Data.Vector qualified as V
import GHC.TypeError (ErrorMessage (..), Unsatisfiable, unsatisfiable)
import GHC.TypeNats (KnownNat, natVal)
import Generics.Linear (Generic (..), V1)
import Numeric.Natural (Natural)
import Prelude.Linear
import Unsafe.Linear qualified as Unsafe
import Prelude qualified as NL

{- | A linearly owned source of non-overlapping 'Int' values.

Uniqueness is scoped to a single 'new' call and the sources split from it; two separate 'new' calls emit the same sequence @0, 1, 2, …@.
Arithmetic is performed in 'Int', so ranges remain disjoint while the accumulated step fits within 'Int'.
-}
data UniqueSource where
  -- | Seed, multiplier, constant.
  UniqueSource :: !Int %1 -> !Int %1 -> !Int %1 -> UniqueSource
  deriving (Show, NL.Eq, NL.Ord)

-- A Generic instance derived for this abstract type would allow constructing duplicate unique sources without 'Linearly'.
instance
  ( Unsatisfiable
      ( 'ShowType UniqueSource
          ':<>: 'Text " has no Generic instance:"
          ':$$: 'Text "it is an abstract linear unique-value source, whose constructor is hidden."
      )
  ) =>
  Generic UniqueSource
  where
  type Rep UniqueSource = V1
  from = unsatisfiable
  to = unsatisfiable

instance Consumable UniqueSource where
  consume (UniqueSource seed multiplier constant) =
    seed `lseq`
      multiplier `lseq`
        consume constant
  {-# INLINE consume #-}

-- | Create a fresh 'UniqueSource' starting at @0@.
new :: Linearly %1 -> UniqueSource
new lin = lin `lseq` UniqueSource 0 1 0

-- | Draw the next value from a 'UniqueSource'.
sample :: UniqueSource %1 -> (Int, UniqueSource)
sample =
  Unsafe.toLinear \(UniqueSource x a b) ->
    (x * a + b, UniqueSource (x + 1) a b)

{- | Split a 'UniqueSource' into two, each with non-overlapping ranges.

See also 'splitN' and 'splitV'.
-}
split :: UniqueSource %1 -> (UniqueSource, UniqueSource)
split =
  Unsafe.toLinear \(UniqueSource x a b) ->
    (x `quotRem` 2) & \(q, r) ->
      if r == 0
        then
          ( UniqueSource q (a * 2) b
          , UniqueSource q (a * 2) (a + b)
          )
        else
          ( UniqueSource q (a * 2) (a + b)
          , UniqueSource (q + 1) (a * 2) b
          )

{- | Split a 'UniqueSource' into @n@ disjoint sources in a linear list.

Returns @[]@ (after consuming the source) when @n <= 0@.
-}
splitN :: Int -> UniqueSource %1 -> [UniqueSource]
-- SAFETY: 'Unsafe.toLinear' consumes the linear 'UniqueSource' once to read its
-- pure '!Int' arithmetic state and partitions its remaining range into @n@
-- disjoint linear sources returned in a linear list.
splitN n = Unsafe.toLinear \src@(UniqueSource x a b) ->
  if n <= 0
    then consume src `lseq` []
    else
      let !(q, r) = x `quotRem` n
          !an = a * n
          !splitPt = n - r
          go k
            | k >= n = []
            | k < splitPt =
                let !u = UniqueSource q an (b + a * (r + k))
                 in u : go (k + 1)
            | otherwise =
                let !u = UniqueSource (q + 1) an (b + a * (k - splitPt))
                 in u : go (k + 1)
       in go 0

-- | Split a 'UniqueSource' into a statically sized linear vector of @n@ disjoint sources.
splitV :: forall n. (KnownNat n) => UniqueSource %1 -> V n UniqueSource
{-# INLINE splitV #-}
-- SAFETY: 'Data.V.Linear.Internal.V' requires 'V.length vec == natVal (Proxy @n)'.
-- We inspect 'natVal (Proxy @n)' as a 'Natural' first so @0@ yields 'V.empty',
-- values exceeding 'maxBound :: Int' fail explicitly, and 'V.generate n' builds
-- a vector of exact length @n@ with disjoint linear 'UniqueSource' elements.
splitV = Unsafe.toLinear \src@(UniqueSource x a b) ->
  let nNat :: Natural
      nNat = natVal (Proxy @n)
   in if nNat NL.== 0
        then consume src `lseq` V V.empty
        else
          if nNat NL.> fromIntegral (maxBound :: Int)
            then consume src `lseq` error ("splitV: size " <> show nNat <> " exceeds maxBound :: Int")
            else
              let !n = fromIntegral nNat :: Int
                  !(q, r) = x `quotRem` n
                  !an = a * n
                  !splitPt = n - r
               in V $
                    V.generate n \k ->
                      if k < splitPt
                        then UniqueSource q an (b + a * (r + k))
                        else UniqueSource (q + 1) an (b + a * (k - splitPt))

split3 :: UniqueSource %1 -> (UniqueSource, UniqueSource, UniqueSource)
split3 = elim (,,) . splitV

split4 :: UniqueSource %1 -> (UniqueSource, UniqueSource, UniqueSource, UniqueSource)
split4 = elim (,,,) . splitV

split5 :: UniqueSource %1 -> (UniqueSource, UniqueSource, UniqueSource, UniqueSource, UniqueSource)
split5 = elim (,,,,) . splitV
