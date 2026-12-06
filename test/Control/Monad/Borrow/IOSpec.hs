{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE QualifiedDo #-}

module Control.Monad.Borrow.IOSpec (
  module Control.Monad.Borrow.IOSpec,
) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Concurrent.DivideConquer.Linear qualified as DivideConquer
import Control.Exception (ErrorCall (..), TypeError, bracket, displayException, evaluate, throwIO, try, uninterruptibleMask_)
import Control.Functor.Linear qualified as Control
import Control.Monad.Borrow (mapConcurrentlyOf)
import Control.Monad.Borrow.Affine (aff, pop)
import Control.Monad.Borrow.BO
import Control.Monad.Borrow.IO
import Control.Monad.Borrow.IO.TypingCases
import Control.Monad.Borrow.Unsafe (unsafeBOToSystemIO)
import Control.Monad.ST.Strict (runST)
import Control.Optics.Linear (traversed)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import Data.Vector qualified as Vector
import Data.Vector.Generic.Mutable.Linear.Borrow.Unrestricted qualified as BorrowVector
import Data.Vector.Mutable qualified as MV
import GHC.Exts (RealWorld)
import Prelude.Linear qualified as Linear
import System.IO.Linear qualified as LinearIO
import System.Random (mkStdGen)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

data NonForkableWorld

test_runners :: TestTree
test_runners =
  testGroup
    "BIO runners"
    [ testCase "effects are ordered with surrounding IO" do
        events <- newIORef ["before"]
        observed <- withBIO Control.do
          Linear.Ur () <- liftSystemIOU (modifyIORef' events (<> ["inside"]))
          Linear.Ur snapshot <- liftSystemIOU (readIORef events)
          pureAfter (Linear.Ur snapshot)
        modifyIORef' events (<> ["after"])
        observed @?= ["before", "inside"]
        readIORef events >>= (@?= ["before", "inside", "after"])
    , testCase "runBIOLend returns the owner after the lifetime ends" do
        result <- LinearIO.withLinearIO $ runBIOLend Control.do
          (mut, lend) <- borrowM (Linear.Ur (41 :: Int))
          Linear.consume mut `Linear.lseq` Control.pure lend
        result @?= 41
    , testCase "runBIO_ returns a direct linear result" do
        result <- LinearIO.withLinearIO $ runBIO_ (Control.pure (Linear.Ur (42 :: Int)))
        result @?= 42
    , testCase "liftBO preserves a pure computation inside BIO" do
        result <- withBIO Control.do
          answer <- liftBO (Control.pure (Linear.Ur (43 :: Int)))
          pureAfter answer
        result @?= 43
    , testCase "nested borrow scopes preserve effect order and mutations" do
        events <- newIORef ([] :: [String])
        result <- withBIO Control.do
          (mut, lend) <- borrowLinearlyM (BorrowVector.fromVector (Vector.singleton (0 :: Int)))
          Linear.Ur () <- liftSystemIOU (modifyIORef' events (<> ["before"]))
          restored <- reborrowing_ mut \inner -> Control.do
            Linear.Ur () <- liftSystemIOU (modifyIORef' events (<> ["inside"]))
            updated <- BorrowVector.write 0 37 inner
            Linear.consume updated `Linear.lseq` Control.pure ()
          Linear.Ur () <- liftSystemIOU (modifyIORef' events (<> ["after"]))
          Linear.consume restored `Linear.lseq` pureAfter (BorrowVector.toVector (reclaim lend))
        result @?= Vector.singleton 37
        readIORef events >>= (@?= ["before", "inside", "after"])
    , testCase "sexecBO forces Now before running an effectful body" do
        ran <- newIORef False
        result <- try @ErrorCall $ withBIO Control.do
          (now, Linear.Ur ()) <-
            sexecBO @Static
              (liftSystemIOU (writeIORef ran True))
              (error "bottom Now")
          pop (aff now) `Linear.lseq` pureAfter (Linear.Ur ())
        case result of
          Left (ErrorCall message) -> assertBool ("unexpected error: " <> message) ("bottom Now" `isInfixOf` message)
          Right () -> assertFailure "sexecBO ran with a bottom Now"
        readIORef ran >>= (@?= False)
    , testCase "execBIO forces Now inside IO before running an effectful body" do
        ran <- newIORef False
        let action = execBIO @Static (liftSystemIOU (writeIORef ran True)) (error "bottom Now")
        _ <- evaluate action
        result <- try @ErrorCall $ LinearIO.withLinearIO Control.do
          (now, res) <- action
          pop (aff now) `Linear.lseq` Control.pure res
        case result of
          Left (ErrorCall message) -> assertBool ("unexpected error: " <> message) ("bottom Now" `isInfixOf` message)
          Right () -> assertFailure "execBIO ran with a bottom Now"
        readIORef ran >>= (@?= False)
    , testCase "parallel BIO branches mutate disjoint slices" do
        events <- newIORef ([] :: [Int])
        result <- withBIO Control.do
          (mut, lend) <- borrowLinearlyM (BorrowVector.fromVector (Vector.fromList [0 :: Int, 0]))
          case BorrowVector.splitAt 1 mut of
            (left, right) -> Control.do
              (leftResult, rightResult) <-
                parBO
                  ( Control.do
                      Linear.Ur () <- liftSystemIOU (atomicModifyIORef' events (\seen -> (seen <> [1], ())))
                      BorrowVector.write 0 10 left
                  )
                  ( Control.do
                      Linear.Ur () <- liftSystemIOU (atomicModifyIORef' events (\seen -> (seen <> [2], ())))
                      BorrowVector.write 0 20 right
                  )
              Linear.consume (leftResult, rightResult) `Linear.lseq`
                pureAfter (BorrowVector.toVector (reclaim lend))
        result @?= Vector.fromList [10, 20]
        seen <- readIORef events
        assertBool "both branches completed" (1 `elem` seen && 2 `elem` seen)
    , testCase "parBO at BIO runs sibling bracket cleanup before rethrowing branch failure" do
        acquired <- newEmptyMVar
        cleanedUp <- newIORef False
        result <- timeout 5_000_000 $ try @ErrorCall $ withBIO Control.do
          (Linear.Ur (), Linear.Ur ()) <-
            parBO
              ( liftSystemIOU do
                  takeMVar acquired
                  throwIO (ErrorCall "left boom")
              )
              ( liftSystemIOU $
                  bracket
                    (putMVar acquired ())
                    (\() -> writeIORef cleanedUp True)
                    (\() -> threadDelay 2_000_000)
              )
          pureAfter (Linear.Ur ())
        case result of
          Just (Left (ErrorCall message)) -> message @?= "left boom"
          other -> assertFailure ("expected left boom, got: " <> show other)
        readIORef cleanedUp >>= (@?= True)
    , testCase "parBO at BIO runs left sibling bracket cleanup when right branch fails" do
        acquired <- newEmptyMVar
        cleanedUp <- newIORef False
        result <- timeout 5_000_000 $ try @ErrorCall $ withBIO Control.do
          (Linear.Ur (), Linear.Ur ()) <-
            parBO
              ( liftSystemIOU $
                  bracket
                    (putMVar acquired ())
                    (\() -> writeIORef cleanedUp True)
                    (\() -> threadDelay 2_000_000)
              )
              ( liftSystemIOU do
                  takeMVar acquired
                  throwIO (ErrorCall "right boom")
              )
          pureAfter (Linear.Ur ())
        case result of
          Just (Left (ErrorCall message)) -> message @?= "right boom"
          other -> assertFailure ("expected right boom, got: " <> show other)
        readIORef cleanedUp >>= (@?= True)
    , testCase "Par and mapConcurrentlyOf work in BIO" do
        events <- newIORef (0 :: Int)
        result <- withBIO Control.do
          Linear.Ur summed <-
            runPar
              ( (\(Linear.Ur a) (Linear.Ur b) -> Linear.Ur (a + b))
                  Control.<$> Par (liftSystemIOU (atomicModifyIORef' events (\n -> (n + 1, 10 :: Int))))
                  Control.<*> Par (liftSystemIOU (atomicModifyIORef' events (\n -> (n + 1, 20 :: Int))))
              )
          mapped <-
            mapConcurrentlyOf
              traversed
              (\(Linear.Ur x) -> liftSystemIOU (atomicModifyIORef' events (\n -> (n + 1, x * 2))))
              [Linear.Ur (1 :: Int), Linear.Ur 2, Linear.Ur 3]
          pureAfter (Linear.move (summed, mapped))
        fmap (map (\(Linear.Ur x) -> x)) result @?= (30, [2, 4, 6])
        readIORef events >>= (@?= 5)
    , testCase "srunBO_ stays lazy in its result in BIO and BO" do
        events <- newIORef ([] :: [String])
        bioRes <- try @ErrorCall $ withBIO Control.do
          x <- srunBO_ (Control.pure (error "srunBO_ bio boom" :: Int))
          Linear.Ur () <- liftSystemIOU (writeIORef events ["after srunBO_"])
          Linear.consume x `Linear.lseq` pureAfter (Linear.Ur ())
        case bioRes of
          Left (ErrorCall msg) -> assertBool ("unexpected error: " <> msg) ("srunBO_ bio boom" `isInfixOf` msg)
          Right () -> assertFailure "expected error when consuming lazy srunBO_ result"
        readIORef events >>= (@?= ["after srunBO_"])
        boRes <-
          try @ErrorCall $
            evaluate
              ( Linear.unur
                  ( linearly \lin -> runBO_ lin Control.do
                      x <- srunBO_ (Control.pure (error "first" :: Int))
                      () <- evaluateBO (error "second" :: ())
                      Control.pure (Linear.consume x `Linear.lseq` Linear.Ur ())
                  )
              )
        case boRes of
          Left (ErrorCall msg) -> assertBool ("expected second, got: " <> msg) ("second" `isInfixOf` msg)
          Right () -> assertFailure "expected second error before consuming lazy srunBO_ result"
    , testCase "parBO at BIO does not deadlock when both branches fail under uninterruptibleMask_" do
        result <- timeout 5_000_000 $ try @ErrorCall $ uninterruptibleMask_ $ withBIO Control.do
          (Linear.Ur (), Linear.Ur ()) <-
            parBO
              (liftSystemIOU (threadDelay 20_000 >> throwIO (ErrorCall "left fail")))
              (liftSystemIOU (threadDelay 20_000 >> throwIO (ErrorCall "right fail")))
          pureAfter (Linear.Ur ())
        case result of
          Just (Left (ErrorCall message)) ->
            assertBool ("unexpected error: " <> message) (message `elem` ["left fail", "right fail"])
          other -> assertFailure ("expected one of the branch failures, got: " <> show other)
    , testCase "the BIO scheduler completes effectful callbacks before returning" do
        callbacks <- newIORef (0 :: Int, 0 :: Int)
        result <- withBIO Control.do
          (mut :: Mut α (BorrowVector.Vector Vector.Vector Int), lend) <-
            borrowLinearlyM (BorrowVector.fromVector (Vector.fromList [5 :: Int, 2, 4, 1, 3]))
          let workload = DivideConquer.qsortDC' @Vector.Vector @Int @α 2
              effectful =
                workload
                  { DivideConquer.divide = \context slice -> Control.do
                      Linear.Ur () <- liftSystemIOU (atomicModifyIORef' callbacks (\(started, finished) -> ((started + 1, finished), ())))
                      step <- DivideConquer.divide workload context slice
                      Linear.Ur () <- liftSystemIOU (atomicModifyIORef' callbacks (\(started, finished) -> ((started, finished + 1), ())))
                      Control.pure step
                  }
          sorted <- DivideConquer.divideAndConquer (mkStdGen 42) 2 effectful mut
          Linear.consume sorted `Linear.lseq`
            pureAfter (BorrowVector.toVector (reclaim lend))
        result @?= Vector.fromList [1, 2, 3, 4, 5]
        (started, finished) <- readIORef callbacks
        assertBool "at least one effectful divide callback ran" (started > 0)
        finished @?= started
    , testCase "divideAndConquer' and naiveDivideAndConquer' run effectful Conquer callbacks in BIO" do
        conquers <- newIORef (0 :: Int)
        let sumDC :: DivideConquer.DivideConquer () α RealWorld DivideConquer.Pair (BorrowVector.Vector Vector.Vector Int) (Linear.Ur Int)
            sumDC =
              DivideConquer.DivideConquer
                { DivideConquer.initialise = \slice -> Control.pure (Linear.move (Linear.consume slice))
                , DivideConquer.divide = \() slice ->
                    case BorrowVector.size slice of
                      (Linear.Ur 0, s) -> Linear.consume s `Linear.lseq` Control.pure (DivideConquer.Done (Linear.Ur 0))
                      (Linear.Ur 1, s) -> Control.do
                        (Linear.Ur x, s') <- BorrowVector.unsafeGet 0 s
                        Linear.consume s' `Linear.lseq` Control.pure (DivideConquer.Done (Linear.Ur x))
                      (Linear.Ur n, s) ->
                        case BorrowVector.splitAt (n `quot` 2) s of
                          (lo, hi) -> Control.pure (DivideConquer.Continue (DivideConquer.Pair (Linear.Ur (), lo) (Linear.Ur (), hi)))
                , DivideConquer.conquer =
                    DivideConquer.Conquer \() slice (DivideConquer.Pair (Linear.Ur l) (Linear.Ur r)) -> Control.do
                      Linear.Ur () <- liftSystemIOU (atomicModifyIORef' conquers (\c -> (c + 1, ())))
                      Linear.consume slice `Linear.lseq` Control.pure (Linear.Ur (l + r))
                }
        (dcSum, naiveSum) <- withBIO Control.do
          (mut1, lend1) <- borrowLinearlyM (BorrowVector.fromVector (Vector.fromList [1 :: Int .. 8]))
          (Linear.Ur s1, mut1') <- DivideConquer.divideAndConquer' (mkStdGen 7) 2 sumDC mut1
          (Linear.Ur s2, mut1'') <- DivideConquer.naiveDivideAndConquer' sumDC mut1'
          Linear.consume mut1'' `Linear.lseq`
            pureAfter (Linear.consume (reclaim lend1) `Linear.lseq` Linear.Ur (s1, s2))
        (dcSum, naiveSum) @?= (36, 36)
        readIORef conquers >>= (@?= 14)
    , testCase "sequentialDivideAndConquer runs qsortDC' in a non-Forkable custom world" do
        let action :: BO' NonForkableWorld Static (Linear.Ur (Vector.Vector Int))
            action = srunBO Control.do
              (mut, lend) <- borrowLinearlyM (BorrowVector.fromVector (Vector.fromList [4 :: Int, 1, 3, 2]))
              sorted <- DivideConquer.sequentialDivideAndConquer (DivideConquer.qsortDC' 2) mut
              Linear.consume sorted `Linear.lseq`
                Control.pure (upcast (BorrowVector.toVector Control.<$> reclaim' lend))
        Linear.Ur sorted <- unsafeBOToSystemIO action
        sorted @?= Vector.fromList [1, 2, 3, 4]
    ]

test_worldBoundaries :: TestTree
test_worldBoundaries =
  testGroup
    "world boundaries (deferred type errors)"
    [ expectDeferred "BO rejects IO lifting" ["Pure", "Cannot perform IO effects"] badPureLift
    , expectDeferred "nominal roles prevent BIO-to-BO coercion" ["Pure", "RealWorld"] badWorldCoercion
    , expectDeferred "nominal roles prevent newtype-wrapped world coercion on BO'" ["WrappedIO", "RealWorld"] badWrappedWorldCoercion
    , expectDeferred "nominal roles prevent newtype-wrapped world coercion on Par" ["WrappedIO", "RealWorld"] badParWorldCoercion
    , expectDeferred "nominal roles prevent newtype-wrapped world coercion on DivideConquer" ["WrappedIO", "RealWorld"] (badDCWorldCoercion (error "unused"))
    , expectDeferred "nominal roles prevent newtype-wrapped world coercion on Conquer" ["WrappedIO", "RealWorld"] (badConquerWorldCoercion DivideConquer.NoConquer)
    , expectDeferred "unsafeLiftBIO still requires an impure destination" ["Pure", "Cannot perform IO effects"] badPureUnsafeLift
    , expectDeferred "runBIO_ rejects a custom world" ["CustomWorld", "RealWorld"] badCustomRunner
    , expectDeferred "execBIO rejects a custom source world" ["CustomWorld", "RealWorld"] badCustomExecSource
    , expectDeferred "execBIO returns L.IO rather than a polymorphic custom world" ["BO'", "IO"] badCustomExecTarget
    , expectDeferred "runBO_ rejects BIO" ["Pure", "RealWorld"] badPureRunBIO
    , expectDeferred "runBOLend rejects BIO" ["Pure", "RealWorld"] badPureRunBOLend
    , expectDeferred "execBO rejects BIO" ["Pure", "RealWorld"] badPureExecBIO
    , expectDeferred "withBIO rejects escaping Linearly" ["Ur", "Linearly"] badWithBIOEscapeLinearly
    , expectDeferred "modifyBoxedVector rejects BIO callbacks" ["Pure", "RealWorld"] badBoxedSTAdapter
    , expectDeferred "unsafeModifyBoxedMVector rejects BIO callbacks" ["Pure", "RealWorld"] (evaluate (runST (MV.new 1 >>= \v -> badBoxedUnsafeSTAdapter v)))
    , expectDeferred "unsafeBOToST rejects BIO" ["Pure", "RealWorld"] (evaluate (runST badUnsafeBOToST))
    , expectDeferred "BO' has no Generic instance" ["has no Generic instance"] badGenericBO'
    , expectDeferred "BO' has no Generic1 instance" ["has no Generic1 instance"] badGeneric1BO'
    , expectDeferred "Subtype1 rejects cross-world BO' witness" ["Subtype1", "BIO", "BO"] (evaluate badSubtype1Witness)
    ]
  where
    expectDeferred description fragments action = testCase description do
      result <- try @TypeError (action >>= evaluate)
      case result of
        Left exception ->
          assertBool ("unexpected deferred type error: " <> displayException exception) $
            all (`isInfixOf` displayException exception) fragments
        Right _ -> assertFailure "an operation crossed a protected world boundary"
