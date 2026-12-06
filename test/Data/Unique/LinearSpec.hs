{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | Specs for 'Data.Unique.Linear'.
module Data.Unique.LinearSpec (
  test_uniqueSource,
) where

import Control.Exception (ErrorCall (..), TypeError, displayException, evaluate, try)
import Control.Monad.Borrow.Pure (linearly)
import Data.List (isInfixOf)
import Data.Set qualified as Set
import Data.Unique.Linear qualified as Unique
import Data.Unique.Linear.TypingCases qualified as TypingCases
import Data.V.Linear qualified as V
import Prelude.Linear
import Test.Falsify.Generator qualified as G
import Test.Falsify.Predicate ((.$))
import Test.Falsify.Predicate qualified as P
import Test.Falsify.Range qualified as R
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.Falsify qualified as F
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Prelude qualified as NonLinear

drawN :: Int -> Unique.UniqueSource %1 -> (Ur [Int], Unique.UniqueSource)
drawN n src
  | n <= 0 = (Ur [], src)
  | otherwise = case Unique.sample src of
      (u, src') -> case move u of
        Ur u' -> case drawN (n - 1) src' of
          (Ur us, src'') -> (Ur (u' : us), src'')

drawAll :: Int -> [Unique.UniqueSource] %1 -> Ur [[Int]]
drawAll _ [] = Ur []
drawAll k (s : ss) =
  case drawN k s of
    (Ur us, s') ->
      consume s' `lseq`
        case drawAll k ss of
          Ur uss -> Ur (us : uss)

splitEach :: [Unique.UniqueSource] %1 -> [Unique.UniqueSource]
splitEach [] = []
splitEach (s : ss) =
  case Unique.split s of
    (l, r) -> l : r : splitEach ss

test_uniqueSource :: TestTree
test_uniqueSource =
  testGroup
    "Data.Unique.Linear"
    [ testProperty "sample draws pairwise distinct values" do
        n <- F.gen (G.int (R.between (0, 50)))
        let xs = unur $ linearly \lin ->
              case drawN n (Unique.new lin) of
                (us, src) -> consume src `lseq` us
        F.assert $ P.expect n .$ ("drawn count", NonLinear.length xs)
        F.assert $ P.expect n .$ ("unique count", Set.size (Set.fromList xs))
    , testCase "splitN returns [] for n <= 0 without throwing" do
        let neg = unur $ linearly \lin -> drawAll 3 (Unique.splitN (-2) (Unique.new lin))
            emptySplit = unur $ linearly \lin -> drawAll 3 (Unique.splitN 0 (Unique.new lin))
        neg @?= []
        emptySplit @?= []
    , testCase "splitV @0 returns an empty linear vector" do
        let res = unur $ linearly \lin ->
              move (V.elim () (Unique.splitV @0 (Unique.new lin)))
        res @?= ()
    , testCase "splitV rejects KnownNat exceeding maxBound :: Int" do
        res <-
          try @ErrorCall $
            evaluate $
              unur $
                linearly \lin ->
                  move (consume (Unique.splitV @18446744073709551616 (Unique.new lin)))
        case res of
          Left e ->
            assertBool
              ("unexpected error: " <> displayException e)
              ("exceeds maxBound" `isInfixOf` displayException e)
          Right _ -> assertFailure "expected splitV @(2^64) to fail"
    , testCase "split3, split4, and split5 produce disjoint streams from a linear source" do
        let (pre3, branches3) = unur $ linearly \lin ->
              case drawN 2 (Unique.new lin) of
                (Ur pre, src) ->
                  case Unique.split3 src of
                    (a, b, c) ->
                      case drawAll 4 [a, b, c] of
                        Ur bs -> Ur (pre, bs)
            (pre4, branches4) = unur $ linearly \lin ->
              case drawN 1 (Unique.new lin) of
                (Ur pre, src) ->
                  case Unique.split4 src of
                    (a, b, c, d) ->
                      case drawAll 3 [a, b, c, d] of
                        Ur bs -> Ur (pre, bs)
            (pre5, branches5) = unur $ linearly \lin ->
              case drawN 3 (Unique.new lin) of
                (Ur pre, src) ->
                  case Unique.split5 src of
                    (a, b, c, d, e) ->
                      case drawAll 3 [a, b, c, d, e] of
                        Ur bs -> Ur (pre, bs)
        NonLinear.map NonLinear.length branches3 @?= [4, 4, 4]
        Set.size (Set.fromList (pre3 <> NonLinear.concat branches3)) @?= 14
        NonLinear.map NonLinear.length branches4 @?= [3, 3, 3, 3]
        Set.size (Set.fromList (pre4 <> NonLinear.concat branches4)) @?= 13
        NonLinear.map NonLinear.length branches5 @?= [3, 3, 3, 3, 3]
        Set.size (Set.fromList (pre5 <> NonLinear.concat branches5)) @?= 18
    , testProperty "split produces two streams disjoint from each other and prior draws" do
        skip <- F.gen (G.int (R.between (0, 20)))
        perBranch <- F.gen (G.int (R.between (1, 15)))
        let (pre, branches) = unur $ linearly \lin ->
              case drawN skip (Unique.new lin) of
                (Ur ps, src) ->
                  case Unique.split src of
                    (l, r) ->
                      case drawAll perBranch [l, r] of
                        Ur bs -> Ur (ps, bs)
            allDrawn = pre <> NonLinear.concat branches
        F.assert $ P.expect [perBranch, perBranch] .$ ("branch lengths", NonLinear.map NonLinear.length branches)
        F.assert $ P.expect (skip + 2 * perBranch) .$ ("unique count", Set.size (Set.fromList allDrawn))
    , testProperty "splitN produces n streams disjoint from each other and prior draws" do
        skip <- F.gen (G.int (R.between (0, 25)))
        n <- F.gen (G.int (R.between (1, 12)))
        perBranch <- F.gen (G.int (R.between (1, 10)))
        let (pre, drawn) = unur $ linearly \lin ->
              case drawN skip (Unique.new lin) of
                (Ur ps, src) ->
                  case drawAll perBranch (Unique.splitN n src) of
                    Ur bs -> Ur (ps, bs)
            allDrawn = pre <> NonLinear.concat drawn
        F.assert $ P.expect n .$ ("branch count", NonLinear.length drawn)
        F.assert $ P.expect (NonLinear.replicate n perBranch) .$ ("branch lengths", NonLinear.map NonLinear.length drawn)
        F.assert $ P.expect (skip + n * perBranch) .$ ("unique count", Set.size (Set.fromList allDrawn))
    , testProperty "nested splitN and split preserve pairwise uniqueness" do
        skip <- F.gen (G.int (R.between (0, 15)))
        n <- F.gen (G.int (R.between (1, 8)))
        perBranch <- F.gen (G.int (R.between (1, 8)))
        let (pre, drawn) = unur $ linearly \lin ->
              case drawN skip (Unique.new lin) of
                (Ur ps, src) ->
                  case drawAll perBranch (splitEach (Unique.splitN n src)) of
                    Ur bs -> Ur (ps, bs)
            allDrawn = pre <> NonLinear.concat drawn
        F.assert $ P.expect (2 * n) .$ ("sub-branch count", NonLinear.length drawn)
        F.assert $ P.expect (skip + 2 * n * perBranch) .$ ("unique count", Set.size (Set.fromList allDrawn))
    , testGroup
        "typing boundaries"
        [ expectDeferredTypeError "Generic UniqueSource is refused" ["has no Generic instance"] TypingCases.badGeneric
        , expectDeferredTypeError "UniqueSource is not Copyable" ["No instance for", "Copyable"] TypingCases.badCopy
        , expectDeferredTypeError "UniqueSource is not Movable" ["No instance for", "Movable"] TypingCases.badMove
        , expectDeferredTypeError "UniqueSource is not Dupable" ["No instance for", "Dupable"] TypingCases.badDup
        , expectDeferredTypeError "UniqueSource is not Clone" ["No instance for", "Clone"] TypingCases.badClone
        , expectDeferredTypeError "UniqueSource is not Affine" ["No instance for", "Affine"] TypingCases.badAff
        ]
    ]
  where
    expectDeferredTypeError :: NonLinear.String -> [NonLinear.String] -> a -> TestTree
    expectDeferredTypeError description expectedFragments value =
      testCase description do
        result <- try @TypeError (evaluate value)
        case result of
          Left exception ->
            assertBool
              ("unexpected deferred type error: " <> displayException exception)
              (NonLinear.all (`isInfixOf` displayException exception) expectedFragments)
          Right _ -> assertFailure "expected a deferred type error"
