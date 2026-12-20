{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE UndecidableInstances #-}

module WorldsForkableForbidden where

import Control.Functor.Linear qualified as Control
import Control.Monad.Borrow.BO
import GHC.TypeError (ErrorMessage (Text), Unsatisfiable)

data ForbiddenWorld

data ForbiddenLiftWorld

instance (Unsatisfiable (Text "ForbiddenWorld actions must remain on their original thread")) => Forkable ForbiddenWorld

instance (Unsatisfiable (Text "ForbiddenLiftWorld cannot lift pure parallel BO")) => Forkable ForbiddenLiftWorld

-- Kept separate from WorldsForkable.hs because an Unsatisfiable error suppresses ordinary missing-instance errors in the same module.
-- EXPECT: ForbiddenWorld actions must remain on their original thread
-- EXPECT: ForbiddenLiftWorld cannot lift pure parallel BO

badForbiddenWorld :: BO' ForbiddenWorld Static ((), ())
badForbiddenWorld = parBO (Control.pure ()) (Control.pure ())

badForbiddenLiftBO :: BO' ForbiddenLiftWorld Static ((), ())
badForbiddenLiftBO = liftBO (parBO (Control.pure ()) (Control.pure ()))
