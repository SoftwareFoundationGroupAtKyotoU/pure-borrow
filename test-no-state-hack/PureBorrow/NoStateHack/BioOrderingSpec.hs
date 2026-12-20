{-# LANGUAGE BlockArguments #-}

module PureBorrow.NoStateHack.BioOrderingSpec (test_bioOrdering) where

import PureBorrow.NoStateHack.BioOrdering
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

test_bioOrdering :: TestTree
test_bioOrdering =
  testGroup
    "BIO ordering and closed runs without the state hack"
    [ testCase "two references from closed runBIO_ calls are distinct" do
        twoMkRefBIO 5 >>= (@?= (5, 0))
    , testCase "two references from inlined closed runBIO_ calls are distinct" do
        twoMkRefBIOInline 5 >>= (@?= (5, 0))
    , testCase "two references from closed runBIO calls are distinct" do
        twoMkRefRunBIO 5 >>= (@?= (5, 0))
    , testCase "a reference allocated by closed runBIO_ is fresh on every call" do
        callTwiceMkRefBIO >>= (@?= (0, 0))
    , testCase "reclaim via runBIO sees prior writes" do
        reclaimViaRunBIO 0 >>= (@?= 1)
    , testCase "reclaim via runBIOLend sees prior writes" do
        reclaimViaRunBIOLend 0 >>= (@?= 1)
    , testCase "reclaim via execBIO sees prior writes" do
        reclaimViaExecBIO 0 >>= (@?= 1)
    , testCase "reclaim via srunBO inside BIO sees prior writes" do
        reclaimViaSrunBOBIO 0 >>= (@?= 1)
    , testCase "oldDup pre-scope read does not CSE with post-runBIO free" do
        ownerOldDupRunBIO >>= (@?= (1, 0))
    , testCase "oldDup pre-scope read does not CSE with post-execBIO free" do
        ownerOldDupExecBIO >>= (@?= (1, 0))
    ]
