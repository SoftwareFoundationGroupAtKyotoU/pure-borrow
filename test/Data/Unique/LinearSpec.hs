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

advance :: Int -> Unique.UniqueSource %1 -> Unique.UniqueSource
advance n src
  | n <= 0 = src
  | otherwise = case Unique.sample src of
      (u, src') -> u `lseq` advance (n - 1) src'

test_uniqueSource :: TestTree
test_uniqueSource =
  testGroup
    "Data.Unique.Linear"
    [ testCase "sample produces consecutive non-negative integers from 0" do
        let xs = unur $ linearly \lin ->
              case drawN 5 (Unique.new lin) of
                (us, src) -> consume src `lseq` us
        xs @?= [0, 1, 2, 3, 4]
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
    , testCase "split3, split4, and split5 accept linearly bound UniqueSource" do
        let xs3 = unur $ linearly \lin ->
              case Unique.split3 (advance 2 (Unique.new lin)) of
                (a, b, c) -> drawAll 4 [a, b, c]
            xs4 = unur $ linearly \lin ->
              case Unique.split4 (Unique.new lin) of
                (a, b, c, d) -> drawAll 3 [a, b, c, d]
            xs5 = unur $ linearly \lin ->
              case Unique.split5 (Unique.new lin) of
                (a, b, c, d, e) -> drawAll 3 [a, b, c, d, e]
        sort (NonLinear.concat xs3) @?= [2 .. 13]
        sort (NonLinear.concat xs4) @?= [0 .. 11]
        sort (NonLinear.concat xs5) @?= [0 .. 14]
    , testProperty "split partitions the remaining stream into two disjoint streams" do
        skip <- F.gen (G.int (R.between (0, 20)))
        perBranch <- F.gen (G.int (R.between (1, 15)))
        let allDrawn = unur $ linearly \lin ->
              case Unique.split (advance skip (Unique.new lin)) of
                (l, r) -> drawAll perBranch [l, r]
            flat = NonLinear.concat allDrawn
        F.assert $
          P.expect [skip .. skip + 2 * perBranch - 1]
            .$ ("sorted union", sort flat)
    , testProperty "splitN partitions the remaining stream into n disjoint streams" do
        skip <- F.gen (G.int (R.between (0, 25)))
        n <- F.gen (G.int (R.between (1, 12)))
        perBranch <- F.gen (G.int (R.between (1, 10)))
        let drawn = unur $ linearly \lin ->
              drawAll perBranch (Unique.splitN n (advance skip (Unique.new lin)))
            flat = NonLinear.concat drawn
        F.assert $ P.expect n .$ ("branch count", NonLinear.length drawn)
        F.assert $ P.expect (n * perBranch) .$ ("unique count", Set.size (Set.fromList flat))
        F.assert $
          P.expect [skip .. skip + n * perBranch - 1]
            .$ ("sorted union", sort flat)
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
