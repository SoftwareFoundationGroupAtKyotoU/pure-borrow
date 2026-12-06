{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module PureBorrow.Inspection.QSort (
  test_qsort,
  unboxedQsort,
  unboxedBioQsort,
  parBOAtBO,
  parBOAtBIO,
  liftIOAtBIO,
  liftBOAtBIO,
) where

import Control.Concurrent.DivideConquer.Linear (qsort)
import Control.Monad.Borrow.BO (BIO, BO, Mut, liftBO, parBO)
import Control.Monad.Borrow.IO (liftIO)
import Data.Vector.Generic qualified as GenericVector
import Data.Vector.Generic.Mutable qualified as Generic
import Data.Vector.Generic.Mutable.Linear.Borrow.Unrestricted qualified as Vector
import Data.Vector.Mutable qualified as Boxed
import Data.Vector.Unboxed qualified as Unboxed
import Prelude.Linear
import System.IO.Linear qualified as L
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Inspection

{-# SPECIALIZE qsort ::
  Word ->
  Mut α (Vector.Vector Unboxed.Vector Int) %1 ->
  BO α ()
  #-}

unboxedQsort ::
  Word ->
  Mut α (Vector.Vector Unboxed.Vector Int) %1 ->
  BO α ()
{-# NOINLINE unboxedQsort #-}
unboxedQsort = qsort

{-# SPECIALIZE qsort ::
  Word ->
  Mut α (Vector.Vector Unboxed.Vector Int) %1 ->
  BIO α ()
  #-}

unboxedBioQsort ::
  Word ->
  Mut α (Vector.Vector Unboxed.Vector Int) %1 ->
  BIO α ()
{-# NOINLINE unboxedBioQsort #-}
unboxedBioQsort = qsort

parBOAtBO :: BO α a %1 -> BO α b %1 -> BO α (a, b)
{-# NOINLINE parBOAtBO #-}
parBOAtBO = parBO

parBOAtBIO :: BIO α a %1 -> BIO α b %1 -> BIO α (a, b)
{-# NOINLINE parBOAtBIO #-}
parBOAtBIO = parBO

liftIOAtBIO :: L.IO a %1 -> BIO α a
{-# NOINLINE liftIOAtBIO #-}
liftIOAtBIO = liftIO

liftBOAtBIO :: BO α a %1 -> BIO α a
{-# NOINLINE liftBOAtBIO #-}
liftBOAtBIO = liftBO

test_qsort :: TestTree
test_qsort =
  testGroup
    "qsort"
    [ $( inspectTest
           ( ( hasNoTypeClassesExcept
                 'unboxedQsort
                 [''GenericVector.Vector, ''Ord]
             )
               { testName =
                   Just
                     "specialization retains only Vector and Ord dictionaries"
               }
           )
       )
    , $( inspectTest
           ( (hasNoType 'unboxedQsort ''Boxed.MVector)
               { testName =
                   Just "root has no boxed-vector backing"
               }
           )
       )
    , $( inspectTest
           ( ( doesNotUseAnyOf
                 'unboxedQsort
                 [ 'qsort
                 , 'Vector.unsafeGet
                 , 'Vector.unsafeSwap
                 , 'Generic.unsafeRead
                 , 'Generic.unsafeSwap
                 , 'Generic.unsafeWrite
                 , 'Generic.basicUnsafeRead
                 , 'Generic.basicUnsafeWrite
                 ]
             )
               { testName =
                   Just "root contains no listed generic-vector operations"
               }
           )
       )
    , $( inspectTest
           ( ( hasNoTypeClassesExcept
                 'unboxedBioQsort
                 [''GenericVector.Vector, ''Ord]
             )
               { testName =
                   Just
                     "BIO specialization retains only Vector and Ord dictionaries"
               }
           )
       )
    , $( inspectTest
           ( (hasNoType 'unboxedBioQsort ''Boxed.MVector)
               { testName =
                   Just "BIO root has no boxed-vector backing"
               }
           )
       )
    , $( inspectTest
           ( ( doesNotUseAnyOf
                 'unboxedBioQsort
                 [ 'qsort
                 , 'Vector.unsafeGet
                 , 'Vector.unsafeSwap
                 , 'Generic.unsafeRead
                 , 'Generic.unsafeSwap
                 , 'Generic.unsafeWrite
                 , 'Generic.basicUnsafeRead
                 , 'Generic.basicUnsafeWrite
                 ]
             )
               { testName =
                   Just "BIO root contains no listed generic-vector operations"
               }
           )
       )
    , $( inspectTest
           ( (hasNoTypeClasses 'parBOAtBO)
               { testName =
                   Just "parBO at BO drops its Forkable dictionary"
               }
           )
       )
    , $( inspectTest
           ( (hasNoTypeClasses 'parBOAtBIO)
               { testName =
                   Just "parBO at BIO drops its Forkable dictionary"
               }
           )
       )
    , $( inspectTest
           ( (hasNoTypeClasses 'liftIOAtBIO)
               { testName =
                   Just "liftIO at BIO drops its Impure and MonadIO dictionaries"
               }
           )
       )
    , $( inspectTest
           ( (hasNoTypeClasses 'liftBOAtBIO)
               { testName =
                   Just "liftBO at BIO drops its Forkable dictionary"
               }
           )
       )
    ]
