{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}
{-# OPTIONS_HADDOCK hide #-}

-- | Trusted representation of the borrow-aware Robin Hood hash table.
module Data.HashMap.RobinHood.Mutable.Linear.Borrow.Internal (
  module Data.HashMap.RobinHood.Mutable.Linear.Borrow.Internal,
) where

import Control.Functor.Linear qualified as Control
import Control.Monad.Borrow.BO
import Control.Monad.Borrow.Clone
import Control.Monad.Borrow.Copyable
import Control.Monad.Borrow.Unsafe
import Control.Monad.Borrow.Utils (coerceLin, unsafeLeak)
import Data.HashMap.RobinHood.Mutable.Linear.Internal qualified as Raw
import Data.Ref.Linear (Ref)
import Data.Ref.Linear.Internal qualified as Ref
import GHC.TypeError
import Generics.Linear (Generic (..), Generic1 (..), V1)
import Prelude.Linear
import Unsafe.Linear qualified as Unsafe

-- The table sits behind a 'Ref', since growing replaces its array and a borrow has nowhere to thread the new table back.

-- | A borrow-aware Robin Hood hash table, whose keys and values are GC-owned.
newtype HashMap k v = HashMap (Ref (Raw.HashMap k v))
  deriving newtype (LinearOnly, Consumable, Dupable, Clone)

-- A Generic instance derived for this abstract type would expose the hidden constructor.
instance
  ( Unsatisfiable
      ( 'ShowType (HashMap k v)
          ':<>: 'Text " has no Generic instance:"
          ':$$: 'Text "it is an abstract linear hash map, whose constructor is hidden."
      )
  ) =>
  Generic (HashMap k v)
  where
  type Rep (HashMap k v) = V1
  from = unsatisfiable
  to = unsatisfiable

instance
  ( Unsatisfiable
      ( 'ShowType (HashMap k)
          ':<>: 'Text " has no Generic1 instance:"
          ':$$: 'Text "it is an abstract linear hash map, whose constructor is hidden."
      )
  ) =>
  Generic1 (HashMap k)
  where
  type Rep1 (HashMap k) = V1
  from1 = unsatisfiable
  to1 = unsatisfiable

-- | A plan that 'Data.HashMap.RobinHood.Mutable.Linear.Borrow.Unsafe.lookupForInsert' made on a miss, good for one 'Data.HashMap.RobinHood.Mutable.Linear.Borrow.Unsafe.unsafeInsertPrepared' into the same table before anything else changes it.
newtype InsertPlan k = InsertPlan (Raw.InsertPlan k)

-- Nominal in the key: the plan caches a fingerprint and bucket index for the key's Hashable/Eq instances.
type role InsertPlan nominal

-- A Generic instance derived for this abstract type would expose the hidden constructor.
instance
  ( Unsatisfiable
      ( 'ShowType (InsertPlan k)
          ':<>: 'Text " has no Generic instance:"
          ':$$: 'Text "it is an abstract hash-map insertion plan, whose constructor is hidden."
      )
  ) =>
  Generic (InsertPlan k)
  where
  type Rep (InsertPlan k) = V1
  from = unsatisfiable
  to = unsatisfiable

instance
  ( Unsatisfiable
      ( 'ShowType InsertPlan
          ':<>: 'Text " has no Generic1 instance:"
          ':$$: 'Text "it is an abstract hash-map insertion plan, whose constructor is hidden."
      )
  ) =>
  Generic1 InsertPlan
  where
  type Rep1 InsertPlan = V1
  from1 = unsatisfiable
  to1 = unsatisfiable

{- | A 'HashMap' cannot be 'Copyable', because it owns a mutable reference.

Cloning one is still possible inside 'BO', through the derived 'Clone'.
-}
instance
  (Unsatisfiable (ShowType (HashMap k v) :<>: Text " cannot be copied!" :$$: Text "It is mutable: clone a shared borrow of it inside BO with 'clone' instead.")) =>
  Copyable (HashMap k v)
  where
  copy = unsatisfiable

-- | Release the reference of an owned table.
inner :: HashMap k v %1 -> Ref (Raw.HashMap k v)
{-# INLINE inner #-}
inner = coerceLin

coerceBor ::
  forall k v bk α.
  Borrow bk α (HashMap k v) %1 ->
  Borrow bk α (Ref (Raw.HashMap k v))
{-# INLINE coerceBor #-}
coerceBor = coerceLin

recoerceBor ::
  forall k v bk α.
  Borrow bk α (Ref (Raw.HashMap k v)) %1 ->
  Borrow bk α (HashMap k v)
{-# INLINE recoerceBor #-}
recoerceBor = coerceLin

{-
Note [Reading through a borrow leaks an alias]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'askRaw' and 'askRawUr' hand a query the table that the 'Ref' still owns, so
what the query threads back out is an alias, not a resource this scope may
release. Both therefore drop it with 'unsafeLeak' rather than treating it as
owned, and hand the caller back the borrow they came in with.

Dropping it is a genuine no-op rather than a leak. The table's keys and values
are GC-owned (see Note [Element ownership] in
"Data.HashMap.RobinHood.Mutable.Linear.Internal"), so consuming a table
bottoms out in dropping a reference to its backing array -- which the 'Ref'
still holds, and which the garbage collector reclaims once the lender frees
the whole structure.

Returning the input borrow unchanged is sound for the same reason it is in
'Data.Vector.Mutable.Growable.Linear.Borrow.size': the occurrence handed back
is the one that was consumed, so no second live borrow of the table is
created, and a mutable caller still holds exactly one.

Neither helper may be used with a query that *replaces* the backing array:
a growth would be written into an alias and then discarded, and the 'Ref'
would keep serving the old array. Every mutating operation goes through
'Ref.update' or 'Ref.modify' instead, which write the returned table back.
-}

{- | Run a table query that threads the table through, and return the borrow.

The query must not replace the table's backing array.
-}
askRaw ::
  forall k v a bk α w.
  (Raw.HashMap k v %1 -> (a, Raw.HashMap k v)) %1 ->
  Borrow bk α (HashMap k v) %1 ->
  BO' w α (a, Borrow bk α (HashMap k v))
{-# INLINE askRaw #-}
-- See Note [Reading through a borrow leaks an alias].
askRaw = Unsafe.toLinear2 \f borrow ->
  case borrow of
    UnsafeAlias (HashMap ref) -> Control.do
      -- Read inside 'BO'', and run the query in the continuation, so both are
      -- ordered after every earlier effect: see Note [Growable header reads]
      -- in "Data.Vector.Mutable.Growable.Linear.Borrow.Internal".
      raw <- Ref.unsafeReadRefBO ref
      case f raw of
        (!res, !raw) -> unsafeLeak raw `lseq` Control.pure (res, borrow)

{- | Run a table query that consumes the table and materializes its result.

The query must not replace the table's backing array.
-}
askRawUr ::
  forall k v a bk α w.
  (Raw.HashMap k v %1 -> Ur a) %1 ->
  Borrow bk α (HashMap k v) %1 ->
  BO' w α (Ur a, Borrow bk α (HashMap k v))
{-# INLINE askRawUr #-}
-- See Note [Reading through a borrow leaks an alias].
askRawUr = Unsafe.toLinear2 \f borrow ->
  case borrow of
    UnsafeAlias (HashMap ref) -> Control.do
      raw <- Ref.unsafeReadRefBO ref
      case f raw of
        Ur !res -> Control.pure (Ur res, borrow)

{- | Force a queried value to WHNF.

A mutation reports the value it displaced, and that value may be a thunk
reading the table it was displaced from. Forcing it before the mutation
returns keeps the thunk from being evaluated against a later state of the
table.
-}
forceMay :: Maybe a %1 -> Maybe a
{-# INLINE forceMay #-}
forceMay Nothing = Nothing
forceMay (Just !x) = Just x
