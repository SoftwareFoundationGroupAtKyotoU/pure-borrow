{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE UndecidableInstances #-}

module WorldsDerivingVia where

import Control.Monad.Borrow.BO
import Data.Coerce.Directed (Subtype1)
import Data.Functor.Linear qualified as Data
import GHC.Exts (RealWorld)

data CustomImpure

data CustomPar

newtype WrappedIO = WrappedIO RealWorld

-- This fixture must not typecheck: nominal roles on BO' and Par must block
-- DerivingVia across both distinct worlds and newtype-wrapped worlds.
-- EXPECT: Couldn't match type
-- EXPECT: instance BIO α a <: BO α a
-- EXPECT: instance Subtype1 (BIO α) (BO α)
-- EXPECT: instance Impure CustomImpure
-- EXPECT: instance Data.Applicative (Par CustomPar α)
-- EXPECT: instance Impure WrappedIO
-- EXPECT: instance Data.Applicative (Par WrappedIO α)

deriving via (BIO α a) instance BIO α a <: BO α a

deriving via (BIO α) instance Subtype1 (BIO α) (BO α)

deriving via RealWorld instance Impure CustomImpure

deriving via (Par RealWorld α) instance Data.Applicative (Par CustomPar α)

deriving via RealWorld instance Impure WrappedIO

deriving via (Par RealWorld α) instance Data.Applicative (Par WrappedIO α)
