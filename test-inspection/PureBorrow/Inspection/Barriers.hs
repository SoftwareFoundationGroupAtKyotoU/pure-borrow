{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -dsuppress-coercions #-}
{-# OPTIONS_GHC -dsuppress-idinfo #-}
{-# OPTIONS_GHC -dsuppress-module-prefixes #-}
{-# OPTIONS_GHC -dsuppress-type-applications #-}
{-# OPTIONS_GHC -dsuppress-type-signatures #-}
{-# OPTIONS_GHC -dsuppress-uniques #-}

{- |
The barriers of Note [Owners handed back by reclaim] in "Control.Monad.Borrow.Internal" that every run and every 'reclaim' goes through must survive as calls in optimized Core.

Each barrier is @OPAQUE@; made @INLINE@, or replaced by a @case@, it would vanish from the Core of its callers, and with it the ordering it provides.
Made @NOINLINE@, it would stay a call, but worker/wrapper would split it into a worker that drops its token, which the obligations here also catch: they name the barrier itself, which its callers then no longer use.
So each obligation here states that a probe /uses/ its barrier: it is a 'doesNotUse' that is expected to fail.
An expected failure passes whatever made the obligation fail, including a probe that inspection-testing cannot inspect at all, such as one imported from another module; the obligation that the probe uses no 'unmentioned' name must therefore pass, and turns the group red if the probe stops being inspectable.
"PureBorrow.Inspection.Sublifetime" states the same for the delimiters' own barriers, next to its probes.

The probe is exported, as the probes of "PureBorrow.Inspection.Sublifetime" are: GHC 9.14 drops a binding that only a Template Haskell name quote mentions, and inspection-testing then reports that it is not a local name.
-}
module PureBorrow.Inspection.Barriers (
  test_barriers,
  runBOReclaimAt,
  runBIOReclaimAt,
  runBIOTrivialAt,
  runBIO_At,
  execBIOReclaimAt,
) where

import Control.Functor.Linear qualified as Control
import Control.Monad.Borrow.IO (execBIO, runBIO, runBIO_)
import Control.Monad.Borrow.Internal (endHere, reviveNow, reviveOwner)
import Control.Monad.Borrow.Lifetime.Token (Now, SomeNow (..), endLifetime, newLifetime, withEnd)
import Control.Monad.Borrow.Pure
import Data.Ref.Linear (Ref)
import Data.Ref.Linear qualified as Ref
import Data.Ref.Linear.Borrow qualified as RefB
import Prelude.Linear
import PureBorrow.Inspection.Flags (expectFailIfBecause, isSlowAPI)
import System.IO.Linear qualified as L
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.ExpectedFailure (expectFailBecause)
import Test.Tasty.Inspection

-- | A run that bumps a reference through a borrow and reclaims its owner: 'runBO' ends a lifetime, and 'reclaim' hands the owner back.
runBOReclaimAt :: Ref Int %1 -> Linearly %1 -> Int
{-# NOINLINE runBOReclaimAt #-}
runBOReclaimAt ref lin = runBO lin Control.do
  (m, lend) <- borrowM ref
  bumped <- RefB.modify (+ 1) m
  Control.pure (consume bumped)
  pureAfter (Ref.free (reclaim lend))

-- | A 'runBIO' run that bumps a reference through a borrow and reclaims its owner.
runBIOReclaimAt :: Ref Int %1 -> L.IO Int
{-# NOINLINE runBIOReclaimAt #-}
runBIOReclaimAt ref = runBIO Control.do
  (m, lend) <- borrowM ref
  bumped <- RefB.modify (+ 1) m
  Control.pure (consume bumped)
  pureAfter (Ref.free (reclaim lend))

-- | A trivial 'runBIO' probe without 'borrowM', verifying that erased 'runBIO' itself neither calls 'askLinearly' nor carries 'Now' or 'Linearly'.
runBIOTrivialAt :: Int -> L.IO Int
{-# NOINLINE runBIOTrivialAt #-}
runBIOTrivialAt x = runBIO (pureAfter x)

-- | A 'runBIO_' run that allocates and frees a reference without 'After' overhead.
runBIO_At :: Int -> L.IO Int
{-# NOINLINE runBIO_At #-}
runBIO_At seed = runBIO_ Control.do
  ref <- asksLinearly (Ref.new seed)
  Control.pure (Ref.free ref)

-- | An explicit 'execBIO' run that bumps a reference through a borrow and reclaims its owner.
execBIOReclaimAt :: Ref Int %1 -> Linearly %1 -> L.IO Int
{-# NOINLINE execBIOReclaimAt #-}
execBIOReclaimAt ref lin = case newLifetime lin of
  MkSomeNow now -> Control.do
    (finished, after) <-
      execBIO
        ( Control.do
            (m, lend) <- borrowM ref
            bumped <- RefB.modify (+ 1) m
            Control.pure (consume bumped)
            pureAfter (Ref.free (reclaim lend))
        )
        now
    case endLifetime finished of
      Ur end -> Control.pure $! withEnd end after

-- | A name that nothing mentions, for the obligation that says the probe can be inspected at all.
unmentioned :: ()
{-# NOINLINE unmentioned #-}
unmentioned = ()

-- | Turn a 'doesNotUse' obligation into the statement that the probe uses the name.
uses :: TestTree -> TestTree
uses = expectFailBecause "the probe must call the barrier"

test_barriers :: TestTree
test_barriers =
  testGroup
    "barriers survive as calls"
    [ $( inspectTest
           ( (doesNotUse 'runBOReclaimAt 'unmentioned)
               { testName = Just "the probe can be inspected"
               }
           )
       )
    , uses
        $( inspectTest
             ( (doesNotUse 'runBOReclaimAt 'reviveOwner)
                 { testName = Just "reclaim hands the owner back through reviveOwner"
                 }
             )
         )
    , uses
        $( inspectTest
             ( (doesNotUse 'runBOReclaimAt 'reviveNow)
                 { testName = Just "runBO hands its Now back through reviveNow"
                 }
             )
         )
    , uses
        $( inspectTest
             ( (doesNotUse 'runBOReclaimAt 'endLifetime)
                 { testName = Just "runBO ends the lifetime through endLifetime"
                 }
             )
         )
    , $( inspectTest
           ( (doesNotUse 'runBIOReclaimAt 'unmentioned)
               { testName = Just "the runBIO probe can be inspected"
               }
           )
       )
    , uses
        $( inspectTest
             ( (doesNotUse 'runBIOReclaimAt 'reviveOwner)
                 { testName = Just "runBIO reclaim hands the owner back through reviveOwner"
                 }
             )
         )
    , expectFailIfBecause
        (not isSlowAPI)
        "erased runBIO takes its EndToken from endHere"
        $( inspectTest
             ( (doesNotUse 'runBIOReclaimAt 'endHere)
                 { testName = Just "erased runBIO uses endHere (and +slow does not)"
                 }
             )
         )
    , expectFailIfBecause
        isSlowAPI
        "+slow runBIO hands its Now back through reviveNow"
        $( inspectTest
             ( (doesNotUse 'runBIOReclaimAt 'reviveNow)
                 { testName = Just "+slow runBIO uses reviveNow (and erased does not)"
                 }
             )
         )
    , expectFailIfBecause
        isSlowAPI
        "+slow runBIO ends its lifetime through endLifetime"
        $( inspectTest
             ( (doesNotUse 'runBIOReclaimAt 'endLifetime)
                 { testName = Just "+slow runBIO uses endLifetime (and erased does not)"
                 }
             )
         )
    , expectFailIfBecause
        isSlowAPI
        "+slow runBIO allocates a Now token"
        $( inspectTest
             ( (hasNoType 'runBIOReclaimAt ''Now)
                 { testName = Just "erased runBIO carries no Now type"
                 }
             )
         )
    , expectFailIfBecause
        isSlowAPI
        "+slow runBIO calls askLinearly to create its lifetime"
        $( inspectTest
             ( (doesNotUse 'runBIOTrivialAt 'askLinearly)
                 { testName = Just "erased runBIO does not call askLinearly"
                 }
             )
         )
    , expectFailIfBecause
        isSlowAPI
        "+slow runBIO carries Linearly to create its lifetime"
        $( inspectTest
             ( (hasNoType 'runBIOTrivialAt ''Linearly)
                 { testName = Just "erased runBIO carries no Linearly type"
                 }
             )
         )
    , $( inspectTest
           ( (doesNotUse 'runBIO_At 'unmentioned)
               { testName = Just "the runBIO_ probe can be inspected"
               }
           )
       )
    , expectFailIfBecause
        isSlowAPI
        "+slow runBIO_ goes through runBIO and reviveNow"
        $( inspectTest
             ( (doesNotUseAnyOf 'runBIO_At ['endHere, 'reviveNow, 'endLifetime])
                 { testName = Just "erased runBIO_ uses no lifetime-ending barriers"
                 }
             )
         )
    , $( inspectTest
           ( (doesNotUse 'execBIOReclaimAt 'unmentioned)
               { testName = Just "the execBIO probe can be inspected"
               }
           )
       )
    , uses
        $( inspectTest
             ( (doesNotUse 'execBIOReclaimAt 'reviveOwner)
                 { testName = Just "execBIO reclaim hands the owner back through reviveOwner"
                 }
             )
         )
    , uses
        $( inspectTest
             ( (doesNotUse 'execBIOReclaimAt 'reviveNow)
                 { testName = Just "execBIO hands its Now back through reviveNow"
                 }
             )
         )
    , uses
        $( inspectTest
             ( (doesNotUse 'execBIOReclaimAt 'endLifetime)
                 { testName = Just "execBIO ends its lifetime through endLifetime"
                 }
             )
         )
    ]
