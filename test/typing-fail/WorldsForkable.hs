{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LinearTypes #-}

module WorldsForkable where

import Control.Concurrent.DivideConquer.Linear qualified as DivideConquer
import Control.Functor.Linear qualified as Control
import Control.Monad.Borrow (forConcurrentlyOf, mapConcurrentlyOf)
import Control.Monad.Borrow.BO
import Control.Optics.Linear (Traversal)
import Data.Complex (Complex)
import Data.Functor.Linear qualified as Data
import Data.Vector qualified as Vector
import Data.Vector.Generic.Mutable.Linear.Borrow.Unrestricted qualified as BorrowVector
import Data.Vector.Mutable.Linear.Borrow qualified as BoxedVector
import System.Random (mkStdGen)

-- Distinct world tags per binding so GHC reports every missing Forkable instance separately.
data NoForkPar

data NoForkParCtrl

data NoForkParData

data NoForkMapConc

data NoForkForConc

data NoForkQSort

data NoForkDCQSort

data NoForkNaiveDC

data NoForkNaiveDC'

data NoForkDC

data NoForkDC'

data NoForkQSortDC

data NoForkFftDC

data NoForkLiftBO

-- EXPECT: No instance for
-- EXPECT: Forkable NoForkPar
-- EXPECT: Forkable NoForkParCtrl
-- EXPECT: Forkable NoForkParData
-- EXPECT: Forkable NoForkMapConc
-- EXPECT: Forkable NoForkForConc
-- EXPECT: Forkable NoForkQSort
-- EXPECT: Forkable NoForkDCQSort
-- EXPECT: Forkable NoForkNaiveDC
-- EXPECT: Forkable NoForkNaiveDC'
-- EXPECT: Forkable NoForkDC
-- EXPECT: Forkable NoForkDC'
-- EXPECT: Forkable NoForkQSortDC
-- EXPECT: Forkable NoForkFftDC
-- EXPECT: Forkable NoForkLiftBO

badParBO :: BO' NoForkPar Static ((), ())
badParBO = parBO (Control.pure ()) (Control.pure ())

badParControlApplicative :: Par NoForkParCtrl Static ()
badParControlApplicative = Control.pure ()

badParDataApplicative :: Par NoForkParData Static ()
badParDataApplicative = Data.pure ()

badMapConcurrentlyOf :: Traversal s t a b -> (a %1 -> BO' NoForkMapConc α b) -> s %1 -> BO' NoForkMapConc α t
badMapConcurrentlyOf = mapConcurrentlyOf

badForConcurrentlyOf :: Traversal s t a b -> s %1 -> (a %1 -> BO' NoForkForConc α b) -> BO' NoForkForConc α t
badForConcurrentlyOf = forConcurrentlyOf

badBoxedQSort :: Mut α (BoxedVector.Vector Int) %1 -> BO' NoForkQSort α ()
badBoxedQSort = BoxedVector.qsort 4

badDCQSort :: Mut α (BorrowVector.Vector Vector.Vector Int) %1 -> BO' NoForkDCQSort α ()
badDCQSort = DivideConquer.qsort 4

badNaiveDC :: Mut α (BorrowVector.Vector Vector.Vector Int) %1 -> BO' NoForkNaiveDC α (Mut α (BorrowVector.Vector Vector.Vector Int))
badNaiveDC = DivideConquer.naiveDivideAndConquer (DivideConquer.qsortDC' 2)

badNaiveDC' :: Mut α (BorrowVector.Vector Vector.Vector Int) %1 -> BO' NoForkNaiveDC' α ((), Mut α (BorrowVector.Vector Vector.Vector Int))
badNaiveDC' = DivideConquer.naiveDivideAndConquer' (DivideConquer.qsortDC' 2)

badDC :: Mut α (BorrowVector.Vector Vector.Vector Int) %1 -> BO' NoForkDC α (Mut α (BorrowVector.Vector Vector.Vector Int))
badDC = DivideConquer.divideAndConquer (mkStdGen 42) 2 (DivideConquer.qsortDC' 2)

badDC' :: Mut α (BorrowVector.Vector Vector.Vector Int) %1 -> BO' NoForkDC' α ((), Mut α (BorrowVector.Vector Vector.Vector Int))
badDC' = DivideConquer.divideAndConquer' (mkStdGen 42) 2 (DivideConquer.qsortDC' 2)

badQSortDC :: Mut α (BorrowVector.Vector Vector.Vector Int) %1 -> BO' NoForkQSortDC α (Mut α (BorrowVector.Vector Vector.Vector Int))
badQSortDC = DivideConquer.qsortDC (mkStdGen 42) 2 2

badFftDC :: Mut α (BorrowVector.Vector Vector.Vector (Complex Double)) %1 -> BO' NoForkFftDC α (Mut α (BorrowVector.Vector Vector.Vector (Complex Double)))
badFftDC = DivideConquer.fftDC (mkStdGen 42) 2 2

badLiftBO :: BO' NoForkLiftBO Static ((), ())
badLiftBO = liftBO (parBO (Control.pure ()) (Control.pure ()))
