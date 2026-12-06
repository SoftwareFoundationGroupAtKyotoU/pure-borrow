{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

module WorldsSubtyping1 where

import Control.Monad.Borrow.BO
import Data.Coerce.Directed (Subtype1, upcast1)
import GHC.Exts (RealWorld)
import Generics.Linear.TH (deriveGenericAnd1)
import Prelude.Linear.Generically (Generically1 (..))

newtype Wrap w α a = Wrap (BO' w α a)

deriveGenericAnd1 ''Wrap

deriving via Generically1 (Wrap w β) instance (α >= β) => Subtype1 (Wrap w α) (Wrap w β)

-- Kept separate from WorldsSubtyping.hs because upcast's nominal-equality errors suppress missing Subtype1 errors in the same module.
-- EXPECT: badUpcast1BIOToBO = upcast1
-- EXPECT: badWrapUpcast1 = upcast1

badUpcast1BIOToBO :: BIO α Int %1 -> BO α Int
badUpcast1BIOToBO = upcast1

badWrapUpcast1 :: Wrap RealWorld α Int %1 -> Wrap Pure α Int
badWrapUpcast1 = upcast1
