{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}

module UniqueSource where

import Control.Monad.Borrow.Pure (linearly)
import Data.Unique.Linear qualified as Unique
import Prelude.Linear

-- This fixture must not typecheck: a UniqueSource from new, splitN, or split3 cannot be duplicated or dropped.
-- EXPECT: Couldn't match type
-- EXPECT: arising from multiplicity of
-- EXPECT: dupNewSrc
-- EXPECT: dupSplitNSrc
-- EXPECT: dupSplit3Src
-- EXPECT: badDrop
badDupNew :: (Int, Int)
badDupNew = unur $ linearly \lin ->
  case Unique.new lin of
    dupNewSrc ->
      case Unique.sample dupNewSrc of
        (a, s1) ->
          case Unique.sample dupNewSrc of
            (b, s2) ->
              case (move a, move b) of
                (Ur a', Ur b') -> consume s1 `lseq` consume s2 `lseq` Ur (a', b')

badDupSplitN :: (Int, Int)
badDupSplitN = unur $ linearly \lin ->
  case Unique.splitN 2 (Unique.new lin) of
    [dupSplitNSrc, s1] ->
      case Unique.sample dupSplitNSrc of
        (a, s0a) ->
          case Unique.sample dupSplitNSrc of
            (b, s0b) ->
              case (move a, move b) of
                (Ur a', Ur b') -> consume s0a `lseq` consume s0b `lseq` consume s1 `lseq` Ur (a', b')
    ss -> consume ss `lseq` Ur (0, 0)

badDupSplit3 :: (Int, Int)
badDupSplit3 = unur $ linearly \lin ->
  case Unique.split3 (Unique.new lin) of
    (dupSplit3Src, s1, s2) ->
      case Unique.sample dupSplit3Src of
        (a, s0a) ->
          case Unique.sample dupSplit3Src of
            (b, s0b) ->
              case (move a, move b) of
                (Ur a', Ur b') -> consume s0a `lseq` consume s0b `lseq` consume s1 `lseq` consume s2 `lseq` Ur (a', b')

badDrop :: ()
badDrop = unur $ linearly \lin ->
  case Unique.new lin of
    _ -> Ur ()
