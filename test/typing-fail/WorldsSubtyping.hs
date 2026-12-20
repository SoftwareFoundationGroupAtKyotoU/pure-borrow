{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

module WorldsSubtyping where

import Control.Monad.Borrow.BO
import Data.Coerce.Directed (Subtype1, upcast)
import GHC.Exts (RealWorld)
import Generics.Linear.TH (deriveGenericAnd1)
import Prelude.Linear.Generically (Generically1 (..))

data CustomWorld

newtype WrappedIO = WrappedIO RealWorld

newtype Wrap w α a = Wrap (BO' w α a)

deriveGenericAnd1 ''Wrap

deriving via Generically1 (Wrap w β) instance (α >= β) => Subtype1 (Wrap w α) (Wrap w β)

deriving via Generically1 (Wrap w β) b instance (α >= β, a <: b) => Wrap w α a <: Wrap w β b

-- This fixture must not typecheck: upcast ignores its dictionary,
-- so cross-world subtyping rejections must be verified at compile time.
-- EXPECT: badUpcastBIOToBO = upcast
-- EXPECT: badUpcastBOToBIO = upcast
-- EXPECT: badUpcastCustomToBIO = upcast
-- EXPECT: badUpcastWrappedIOToBIO = upcast
-- EXPECT: badWrapUpcast = upcast

badUpcastBIOToBO :: BIO α a %1 -> BO α a
badUpcastBIOToBO = upcast

badUpcastBOToBIO :: BO α a %1 -> BIO α a
badUpcastBOToBIO = upcast

badUpcastCustomToBIO :: BO' CustomWorld α a %1 -> BIO α a
badUpcastCustomToBIO = upcast

badUpcastWrappedIOToBIO :: BO' WrappedIO α a %1 -> BIO α a
badUpcastWrappedIOToBIO = upcast

badWrapUpcast :: Wrap RealWorld α Int %1 -> Wrap Pure α Int
badWrapUpcast = upcast
