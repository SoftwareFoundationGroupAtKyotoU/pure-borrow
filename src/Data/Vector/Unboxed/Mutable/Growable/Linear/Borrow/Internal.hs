{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ImpredicativeTypes #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}
{-# OPTIONS_HADDOCK hide #-}

module Data.Vector.Unboxed.Mutable.Growable.Linear.Borrow.Internal (
  module Data.Vector.Unboxed.Mutable.Growable.Linear.Borrow.Internal,
) where

import Control.Functor.Linear qualified as Control
import Control.Monad.Borrow.BO
import Control.Monad.Borrow.Clone
import Control.Monad.Borrow.Copyable
import Control.Monad.Borrow.Internal (unsafeSrunBO_)
import Control.Monad.Borrow.Lifetime.Token.Unsafe (
  LinearOnly (..),
  LinearOnlyWitness (..),
 )
import Control.Monad.Borrow.Unsafe
import Data.Ref.Linear.Internal qualified as Ref
import Data.Unrestricted.Linear qualified as Ur
import Data.Vector.Unboxed qualified as U
import Data.Vector.Unboxed.Mutable qualified as UM
import Data.Vector.Unboxed.Mutable.Linear.Borrow qualified as Fixed
import Data.Vector.Unboxed.Mutable.Linear.Borrow.Internal qualified as Fixed.Internal
import GHC.Exts qualified as GHC
import GHC.Stack (HasCallStack)
import GHC.TypeError
import Generics.Linear (Generic (..), Generic1 (..), V1)
import Prelude.Linear hiding (getContents, head, last)
import System.IO.Unsafe (unsafePerformIO)
import Unsafe.Linear qualified as Unsafe
import Prelude qualified as NonLinear

data Header a where
  Header ::
    {-# UNPACK #-} !Int ->
    !(UM.IOVector a) %1 ->
    Header a

-- | Growable unboxed linear mutable vector.
data GrowableVector a where
  GrowableVector :: !(Ref.Ref (Header a)) %1 -> GrowableVector a

type role Header nominal

type role GrowableVector nominal

-- A Generic instance derived for this abstract type would expose the hidden constructor.
instance
  ( Unsatisfiable
      ( 'ShowType (GrowableVector a)
          ':<>: 'Text " has no Generic instance:"
          ':$$: 'Text "it is an abstract linear unboxed growable vector, whose constructor is hidden."
      )
  ) =>
  Generic (GrowableVector a)
  where
  type Rep (GrowableVector a) = V1
  from = unsatisfiable
  to = unsatisfiable

instance
  ( Unsatisfiable
      ( 'ShowType GrowableVector
          ':<>: 'Text " has no Generic1 instance:"
          ':$$: 'Text "it is an abstract linear unboxed growable vector, whose constructor is hidden."
      )
  ) =>
  Generic1 GrowableVector
  where
  type Rep1 GrowableVector = V1
  from1 = unsatisfiable
  to1 = unsatisfiable

instance LinearOnly (GrowableVector a) where
  linearOnly = UnsafeLinearOnly
  {-# INLINE linearOnly #-}

instance
  (Unsatisfiable (ShowType (GrowableVector a) :<>: Text " cannot be copied!" :$$: Text "It is mutable: clone a shared borrow of it inside BO with 'clone' instead.")) =>
  Copyable (GrowableVector a)
  where
  copy = unsatisfiable

{- | Each element is cloned through a shared borrow of it, with its own 'Clone', into a fresh vector of the same size and capacity.
See the lazy-field caveat in "Control.Monad.Borrow.Clone#lazy".
-}
instance (U.Unbox a, Clone a) => Clone (GrowableVector a) where
  -- See Note [Cloning the contents of a shared borrow] in "Data.Ref.Linear.Internal".
  clone :: forall α w. Share α (GrowableVector a) %1 -> BO' w α (GrowableVector a)
  clone = Unsafe.toLinear \(UnsafeAlias growable) -> Control.do
    Ur (logicalSize, buffer) <- readHeader growable
    cloned <- unsafeSystemIOToBO do
      target <- UM.unsafeNew (UM.length buffer)
      let go !index
            | index >= logicalSize = NonLinear.pure ()
            | otherwise = do
                value <- UM.unsafeRead buffer index
                !copied <- unsafeBOToSystemIO (clone @a @α @w (UnsafeAlias value))
                UM.unsafeWrite target index copied
                go (index + 1)
      go 0
      NonLinear.pure target
    linear <- askLinearly
    Control.pure (GrowableVector (Ref.new (Header logicalSize cloned) linear))
  {-# INLINE clone #-}

instance (U.Unbox a, Consumable a) => Consumable (GrowableVector a) where
  consume =
    Unsafe.toLinear \(GrowableVector ref) ->
      case Ref.free ref of
        Header logicalSize buffer -> consumeInitialized logicalSize buffer
  -- Reaches 'unsafePerformIO' through 'consumeInitialized'. See the note
  -- there: this must not be duplicated across call sites.
  {-# NOINLINE consume #-}

allocateBuffer ::
  (U.Unbox a) =>
  Int ->
  Linearly %1 ->
  UM.IOVector a
{-# NOINLINE allocateBuffer #-}
allocateBuffer =
  GHC.noinline \count linear ->
    linear `lseq` unsafePerformIO (UM.unsafeNew count)

cloneBuffer ::
  (U.Unbox a) =>
  U.Vector a ->
  Linearly %1 ->
  UM.IOVector a
{-# NOINLINE cloneBuffer #-}
cloneBuffer =
  GHC.noinline \source linear ->
    linear `lseq` unsafePerformIO (U.thaw source)

-- | \(O(1)\). Construct an empty vector with zero capacity.
empty :: (U.Unbox a) => Linearly %1 -> GrowableVector a
{-# NOINLINE empty #-}
empty = withCapacity 0

-- | \(O(n)\). Construct @n@ initialized copies of a value.
constant ::
  (U.Unbox a) =>
  Int ->
  a ->
  Linearly %1 ->
  GrowableVector a
{-# NOINLINE constant #-}
constant =
  GHC.noinline \count value linear ->
    fromVector (U.replicate count value) linear

{- | \(O(n)\). Move a linear list into a new vector.

Each element is evaluated to weak head normal form as it is stored, as the fixed unboxed vector's @fromList@ does; see [Contents that are not evaluated yet]("Control.Monad.Borrow.Clone#lazy").
-}
fromList ::
  (U.Unbox a) =>
  [a] %1 ->
  Linearly %1 ->
  GrowableVector a
{-# NOINLINE fromList #-}
fromList =
  GHC.noinline $
    Unsafe.toLinear2 \values linear ->
      dup linear & \(bufferLinear, refLinear) ->
        case Fixed.fromList values bufferLinear of
          Fixed.Internal.Vector buffer ->
            GrowableVector
              (Ref.new (Header (UM.length buffer) buffer) refLinear)

{- | \(O(1)\). Construct an empty vector with requested capacity.

The capacity must be non-negative. Spare storage is not initialized.
-}
withCapacity ::
  (HasCallStack, U.Unbox a) =>
  Int ->
  Linearly %1 ->
  GrowableVector a
{-# NOINLINE withCapacity #-}
withCapacity =
  GHC.noinline \requested linear ->
    if requested < 0
      then error ("withCapacity: negative capacity " <> show requested) linear
      else
        dup linear & \(bufferLinear, refLinear) ->
          GrowableVector
            (Ref.new (Header 0 (allocateBuffer requested bufferLinear)) refLinear)

-- | \(O(n)\). Copy an immutable unboxed vector into a new owner.
fromVector ::
  (U.Unbox a) =>
  U.Vector a ->
  Linearly %1 ->
  GrowableVector a
{-# NOINLINE fromVector #-}
fromVector =
  GHC.noinline \source linear ->
    dup linear & \(bufferLinear, refLinear) ->
      GrowableVector
        ( Ref.new
            (Header (U.length source) (cloneBuffer source bufferLinear))
            refLinear
        )

{- | \(O(1)\). Take ownership of a mutable unboxed vector.

The complete source slice must be initialized, and the caller must retain no
alias or overlapping slice.
-}
unsafeFromMutable ::
  (U.Unbox a) =>
  UM.MVector state a %1 ->
  Linearly %1 ->
  GrowableVector a
{-# INLINE unsafeFromMutable #-}
unsafeFromMutable =
  Unsafe.toLinear \source linear ->
    GrowableVector
      ( Ref.new
          (Header (UM.length source) (Unsafe.coerce source))
          linear
      )

{- | \(O(1)\). Unsafely take ownership of immutable unboxed storage.

No immutable alias, including an overlapping slice, may be observed after
this operation.
-}
unsafeFromVector ::
  (U.Unbox a) =>
  U.Vector a %1 ->
  Linearly %1 ->
  GrowableVector a
{-# NOINLINE unsafeFromVector #-}
unsafeFromVector =
  GHC.noinline $
    Unsafe.toLinear \source linear ->
      GrowableVector
        ( Ref.new
            ( Header
                (U.length source)
                (unsafePerformIO (U.unsafeThaw source))
            )
            linear
        )

{- | \(O(n)\). Move every initialized element into GC ownership, then freeze
that prefix.

Spare capacity is not exposed.
-}
toVector ::
  (U.Unbox a, Movable a) =>
  GrowableVector a %1 ->
  Ur (U.Vector a)
{-# NOINLINE toVector #-}
toVector =
  GHC.noinline $
    Unsafe.toLinear \(GrowableVector ref) ->
      case Ref.free ref of
        Header logicalSize buffer ->
          let !frozen =
                unsafePerformIO do
                  moveInitialized logicalSize buffer
                  U.unsafeFreeze (UM.unsafeTake logicalSize buffer)
           in Ur frozen

-- | \(O(n)\). Consume the owner and materialize its initialized prefix.
toList ::
  (U.Unbox a, Movable a) =>
  GrowableVector a %1 ->
  Ur [a]
{-# INLINE toList #-}
toList = Ur.lift U.toList . toVector

moveInitialized ::
  (U.Unbox a, Movable a) =>
  Int ->
  UM.IOVector a ->
  NonLinear.IO ()
{-# INLINE moveInitialized #-}
moveInitialized !logicalSize buffer = go 0
  where
    go !index
      | index >= logicalSize = NonLinear.pure ()
      | otherwise = do
          value <- UM.unsafeRead buffer index
          case move value of
            Ur !moved -> UM.unsafeWrite buffer index moved
          go (index + 1)

{- | Consume the initialized prefix, releasing each element exactly once.

The traversal only reads the buffer, but it runs under 'unsafePerformIO'.
That makes the binding a trusted boundary rather than an ordinary pure
function: were it inlined, GHC could duplicate the call across use sites, or
float it out of a scope, and each copy would consume the elements again. The
'NOINLINE' keeps exactly one occurrence, so the exactly-once discipline the
linear types promise is preserved in the generated code too.
-}
consumeInitialized ::
  (U.Unbox a, Consumable a) =>
  Int ->
  UM.IOVector a %1 ->
  ()
{-# NOINLINE consumeInitialized #-}
consumeInitialized =
  Unsafe.toLinear2 \logicalSize buffer ->
    let go !index
          | index >= logicalSize = NonLinear.pure ()
          | otherwise = do
              value <- UM.unsafeRead buffer index
              let !() = consume value
              go (index + 1)
     in unsafePerformIO (go 0)

-- | Read the header inside 'BO'.
readHeader :: forall a β w. GrowableVector a -> BO' w β (Ur (Int, UM.IOVector a))
{-# INLINE readHeader #-}
-- See Note [Growable header reads] in "Data.Vector.Mutable.Growable.Linear.Borrow.Internal".
readHeader (GrowableVector ref) =
  (Unsafe.toLinear \(Header logicalSize buffer) -> Ur (logicalSize, buffer))
    Control.<$> Ref.unsafeReadRefBO ref

-- | Read, transform and write back the header inside 'BO'.
withHeader ::
  forall α β a result w.
  (α >= β) =>
  (Header a %1 -> BO' w β (result, Header a)) %1 ->
  Mut α (GrowableVector a) %1 ->
  BO' w β (result, Mut α (GrowableVector a))
{-# INLINE withHeader #-}
-- See Note [Growable header reads] in "Data.Vector.Mutable.Growable.Linear.Borrow.Internal".
withHeader =
  Unsafe.toLinear2 \action vector@(UnsafeAlias (GrowableVector ref)) -> Control.do
    header <- Ref.unsafeReadRefBO ref
    (result, header) <- action header
    () <- Ref.unsafeWriteRefBO ref header
    Control.pure (result, vector)

-- | \(O(1)\). Return logical size and thread the borrow.
size ::
  forall a α β bk w.
  (U.Unbox a, α >= β) =>
  Borrow bk α (GrowableVector a) %1 ->
  BO' w β (Ur Int, Borrow bk α (GrowableVector a))
{-# INLINE size #-}
size =
  Unsafe.toLinear \vector@(UnsafeAlias growable) -> Control.do
    Ur (logicalSize, _) <- readHeader growable
    Control.pure (Ur logicalSize, vector)

-- | \(O(1)\). Return allocation capacity and thread the borrow.
capacity ::
  forall a α β bk w.
  (U.Unbox a, α >= β) =>
  Borrow bk α (GrowableVector a) %1 ->
  BO' w β (Ur Int, Borrow bk α (GrowableVector a))
{-# INLINE capacity #-}
capacity =
  Unsafe.toLinear \vector@(UnsafeAlias growable) -> Control.do
    Ur (_, buffer) <- readHeader growable
    Control.pure (Ur (UM.length buffer), vector)

-- | Borrow an initialized element at an index.
get ::
  forall a α β bk w.
  (HasCallStack, U.Unbox a, α >= β) =>
  Int ->
  Borrow bk α (GrowableVector a) %1 ->
  BO' w β (Borrow bk α a)
{-# INLINE get #-}
get index =
  Unsafe.toLinear \(UnsafeAlias growable) -> Control.do
    Ur (logicalSize, buffer) <- readHeader growable
    if index < 0 || index >= logicalSize
      then
        error
          ( "get: index "
              <> show index
              <> " out of bounds for length "
              <> show logicalSize
          )
      else
        UnsafeAlias
          Control.<$> unsafeSystemIOToBO (UM.unsafeRead buffer index)

-- | Unchecked 'get'. The index must satisfy @0 <= index < size@.
unsafeGet ::
  forall a α β bk w.
  (U.Unbox a, α >= β) =>
  Int ->
  Borrow bk α (GrowableVector a) %1 ->
  BO' w β (Borrow bk α a)
{-# INLINE unsafeGet #-}
unsafeGet index =
  Unsafe.toLinear \(UnsafeAlias growable) -> Control.do
    Ur (_, buffer) <- readHeader growable
    UnsafeAlias
      Control.<$> unsafeSystemIOToBO (UM.unsafeRead buffer index)

-- | Borrow the first initialized element.
head ::
  forall a α β bk w.
  (HasCallStack, U.Unbox a, α >= β) =>
  Borrow bk α (GrowableVector a) %1 ->
  BO' w β (Borrow bk α a)
{-# INLINE head #-}
head = get 0

-- | Unchecked 'head'. The vector must be non-empty.
unsafeHead ::
  forall a α β bk w.
  (U.Unbox a, α >= β) =>
  Borrow bk α (GrowableVector a) %1 ->
  BO' w β (Borrow bk α a)
{-# INLINE unsafeHead #-}
unsafeHead = unsafeGet 0

-- | Borrow the last initialized element.
last ::
  forall a α β bk w.
  (HasCallStack, U.Unbox a, α >= β) =>
  Borrow bk α (GrowableVector a) %1 ->
  BO' w β (Borrow bk α a)
{-# INLINE last #-}
last =
  Unsafe.toLinear \(UnsafeAlias growable) -> Control.do
    Ur (logicalSize, buffer) <- readHeader growable
    if logicalSize <= 0
      then error "last: empty vector"
      else
        UnsafeAlias
          Control.<$> unsafeSystemIOToBO (UM.unsafeRead buffer (logicalSize - 1))

-- | Unchecked 'last'. The vector must be non-empty.
unsafeLast ::
  forall a α β bk w.
  (U.Unbox a, α >= β) =>
  Borrow bk α (GrowableVector a) %1 ->
  BO' w β (Borrow bk α a)
{-# INLINE unsafeLast #-}
unsafeLast =
  Unsafe.toLinear \(UnsafeAlias growable) -> Control.do
    Ur (logicalSize, buffer) <- readHeader growable
    UnsafeAlias
      Control.<$> unsafeSystemIOToBO (UM.unsafeRead buffer (logicalSize - 1))

-- | Copy an initialized element through a shared borrow.
copyAt ::
  forall a α β w.
  (HasCallStack, U.Unbox a, Copyable a, α >= β) =>
  Int ->
  Share α (GrowableVector a) ->
  BO' w β (Ur a)
{-# INLINE copyAt #-}
copyAt index (UnsafeAlias growable) = Control.do
  Ur (logicalSize, buffer) <- readHeader growable
  if index < 0 || index >= logicalSize
    then
      error
        ( "copyAt: index "
            <> show index
            <> " out of bounds for length "
            <> show logicalSize
        )
    else copyElement buffer index

-- | Copy an element out of a buffer view obtained from 'readHeader'.
copyElement :: forall a β w. (U.Unbox a, Copyable a) => UM.IOVector a -> Int -> BO' w β (Ur a)
{-# INLINE copyElement #-}
copyElement buffer index = unsafeSystemIOToBO do
  !value <- UM.unsafeRead buffer index
  let !copied = copy (UnsafeAlias value)
  NonLinear.pure (Ur copied)

-- | Copy an initialized element and retain the mutable borrow.
copyAtMut ::
  forall a α β w.
  (HasCallStack, U.Unbox a, Copyable a, α >= β) =>
  Int ->
  Mut α (GrowableVector a) %1 ->
  BO' w β (Ur a, Mut α (GrowableVector a))
{-# INLINE copyAtMut #-}
copyAtMut index =
  Unsafe.toLinear \vector@(UnsafeAlias growable) -> Control.do
    Ur (logicalSize, buffer) <- readHeader growable
    if index < 0 || index >= logicalSize
      then
        error
          ( "copyAtMut: index "
              <> show index
              <> " out of bounds for length "
              <> show logicalSize
          )
      else (\(Ur copied) -> (Ur copied, vector)) Control.<$> copyElement buffer index

-- | Replace an initialized element and return the displaced value.
set ::
  forall a α β w.
  (HasCallStack, U.Unbox a, α >= β) =>
  Int ->
  a %1 ->
  Mut α (GrowableVector a) %1 ->
  BO' w β (a, Mut α (GrowableVector a))
{-# INLINE set #-}
set index =
  -- The value is evaluated with a bang, which GHC can turn into strictness of a caller, unlike the boxed vectors' writes: hiding the demand would make a caller that computes an unboxed element build a thunk for it, which tripled the allocation of an update loop.
  -- See Note [Stored contents are evaluated after noDuplicate#] in "Data.Ref.Linear.Unlifted.Internal".
  Unsafe.toLinear2 \ !value vector@(UnsafeAlias growable) -> Control.do
    Ur (logicalSize, buffer) <- readHeader growable
    if index < 0 || index >= logicalSize
      then
        error
          ( "set: index "
              <> show index
              <> " out of bounds for length "
              <> show logicalSize
          )
      else unsafeSystemIOToBO do
        !oldValue <- UM.unsafeExchange buffer index value
        NonLinear.pure (oldValue, vector)

-- | Unchecked 'set'. The index must satisfy @0 <= index < size@.
unsafeSet ::
  forall a α β w.
  (U.Unbox a, α >= β) =>
  Int ->
  a %1 ->
  Mut α (GrowableVector a) %1 ->
  BO' w β (a, Mut α (GrowableVector a))
{-# INLINE unsafeSet #-}
unsafeSet index =
  Unsafe.toLinear2 \ !value vector@(UnsafeAlias growable) -> Control.do
    Ur (_, buffer) <- readHeader growable
    unsafeSystemIOToBO do
      !oldValue <- UM.unsafeExchange buffer index value
      NonLinear.pure (oldValue, vector)

-- | Linearly transform an initialized element and return an auxiliary result.
update ::
  forall a α β result w.
  (HasCallStack, U.Unbox a, α >= β) =>
  Int ->
  (a %1 -> BO' w β (result, a)) %1 ->
  Mut α (GrowableVector a) %1 ->
  BO' w β (result, Mut α (GrowableVector a))
{-# INLINE update #-}
update index =
  Unsafe.toLinear2 \action vector@(UnsafeAlias growable) -> Control.do
    Ur (logicalSize, buffer) <- readHeader growable
    if index < 0 || index >= logicalSize
      then
        error
          ( "update: index "
              <> show index
              <> " out of bounds for length "
              <> show logicalSize
          )
      else updateElement buffer index action vector

-- | Update an element of a buffer view obtained from 'readHeader', then hand back the growable borrow.
updateElement ::
  forall a β result α w.
  (U.Unbox a) =>
  UM.IOVector a ->
  Int ->
  (a %1 -> BO' w β (result, a)) ->
  Mut α (GrowableVector a) ->
  BO' w β (result, Mut α (GrowableVector a))
{-# INLINE updateElement #-}
updateElement buffer index action vector = Control.do
  value <- unsafeSystemIOToBO (UM.unsafeRead buffer index)
  (!result, !updatedValue) <- action value
  () <-
    unsafeSystemIOToBO
      (Unsafe.toLinear3 UM.unsafeWrite buffer index updatedValue)
  Control.pure (result, vector)

{- | Unchecked 'update'. The index must satisfy @0 <= index < size@.

The callback must return exactly one replacement before the growable borrow is
restored. No exceptional owner recovery is claimed.
-}
unsafeUpdate ::
  forall a α β result w.
  (U.Unbox a, α >= β) =>
  Int ->
  (a %1 -> BO' w β (result, a)) %1 ->
  Mut α (GrowableVector a) %1 ->
  BO' w β (result, Mut α (GrowableVector a))
{-# INLINE unsafeUpdate #-}
unsafeUpdate index =
  Unsafe.toLinear2 \action vector@(UnsafeAlias growable) -> Control.do
    Ur (_, buffer) <- readHeader growable
    updateElement buffer index action vector

-- | Linearly transform an initialized element.
modify ::
  forall a α β w.
  (HasCallStack, U.Unbox a, α >= β) =>
  Int ->
  (a %1 -> a) %1 ->
  Mut α (GrowableVector a) %1 ->
  BO' w β (Mut α (GrowableVector a))
{-# INLINE modify #-}
modify index function vector = Control.do
  ((), vector) <-
    update
      index
      (\value -> Control.pure ((), function value))
      vector
  Control.pure vector

-- | Swap two initialized elements.
swap ::
  forall a α β w.
  (HasCallStack, U.Unbox a, α >= β) =>
  Mut α (GrowableVector a) %1 ->
  Int ->
  Int ->
  BO' w β (Mut α (GrowableVector a))
{-# INLINE swap #-}
swap =
  Unsafe.toLinear3 \vector@(UnsafeAlias growable) first second -> Control.do
    Ur (logicalSize, buffer) <- readHeader growable
    if first < 0 || first >= logicalSize || second < 0 || second >= logicalSize
      then
        error
          ( "swap: indices "
              <> show (first, second)
              <> " out of bounds for length "
              <> show logicalSize
          )
      else unsafeSystemIOToBO do
        UM.unsafeSwap buffer first second
        NonLinear.pure vector

-- | Unchecked 'swap'. Both indices must satisfy @0 <= index < size@.
unsafeSwap ::
  forall a α β w.
  (U.Unbox a, α >= β) =>
  Mut α (GrowableVector a) %1 ->
  Int ->
  Int ->
  BO' w β (Mut α (GrowableVector a))
{-# INLINE unsafeSwap #-}
unsafeSwap =
  Unsafe.toLinear3 \vector@(UnsafeAlias growable) first second -> Control.do
    Ur (_, buffer) <- readHeader growable
    unsafeSystemIOToBO do
      UM.unsafeSwap buffer first second
      NonLinear.pure vector

-- | Ensure at least the requested absolute capacity.
reserve ::
  forall a α β w.
  (HasCallStack, U.Unbox a, α >= β) =>
  Int ->
  Mut α (GrowableVector a) %1 ->
  BO' w β (Mut α (GrowableVector a))
{-# INLINE reserve #-}
reserve requested vector
  | requested < 0 =
      error ("reserve: negative capacity " <> show requested) vector
  | otherwise = Control.do
      ((), vector) <-
        withHeader
          ( Unsafe.toLinear \(Header logicalSize buffer) -> Control.do
              grown <- growTo logicalSize requested buffer
              Control.pure ((), Header logicalSize grown)
          )
          vector
      Control.pure vector

-- | Ensure capacity for at least current size plus the requested amount.
reserveAdditional ::
  forall a α β w.
  (HasCallStack, U.Unbox a, α >= β) =>
  Int ->
  Mut α (GrowableVector a) %1 ->
  BO' w β (Mut α (GrowableVector a))
{-# INLINE reserveAdditional #-}
reserveAdditional additional vector
  | additional < 0 =
      error
        ("reserveAdditional: negative additional capacity " <> show additional)
        vector
  | otherwise = Control.do
      ((), vector) <-
        withHeader
          ( Unsafe.toLinear \(Header logicalSize buffer) ->
              let !required =
                    checkedAdd "reserveAdditional" logicalSize additional
               in Control.do
                    grown <- growTo logicalSize required buffer
                    Control.pure ((), Header logicalSize grown)
          )
          vector
      Control.pure vector

-- | Append one linearly supplied element.
push ::
  forall a α β w.
  (HasCallStack, U.Unbox a, α >= β) =>
  a %1 ->
  Mut α (GrowableVector a) %1 ->
  BO' w β (Mut α (GrowableVector a))
{-# INLINE push #-}
push =
  Unsafe.toLinear2 \ !value vector -> Control.do
    ((), vector) <-
      withHeader
        ( Unsafe.toLinear \(Header logicalSize buffer) ->
            let !required = checkedAdd "push" logicalSize 1
                !target = growthTarget (UM.length buffer) required
             in Control.do
                  grown <- growTo logicalSize target buffer
                  grown <- writeAt logicalSize value grown
                  Control.pure ((), Header required grown)
        )
        vector
    Control.pure vector

-- | Append copies of all elements of an immutable unboxed vector.
extend ::
  forall a α β w.
  (HasCallStack, U.Unbox a, α >= β) =>
  U.Vector a ->
  Mut α (GrowableVector a) %1 ->
  BO' w β (Mut α (GrowableVector a))
{-# INLINE extend #-}
extend source vector = Control.do
  ((), vector) <-
    withHeader
      ( Unsafe.toLinear \(Header logicalSize buffer) ->
          let !sourceSize = U.length source
              !required = checkedAdd "extend" logicalSize sourceSize
              !target = growthTarget (UM.length buffer) required
           in Control.do
                grown <- growTo logicalSize target buffer
                grown <- copyImmutableInto source logicalSize grown
                Control.pure ((), Header required grown)
      )
      vector
  Control.pure vector

copyImmutable ::
  (U.Unbox a) =>
  U.Vector a ->
  Int ->
  UM.IOVector a ->
  NonLinear.IO ()
{-# INLINE copyImmutable #-}
copyImmutable source offset target =
  U.copy (UM.unsafeSlice offset (U.length source) target) source

copyImmutableInto ::
  forall a β w.
  (U.Unbox a) =>
  U.Vector a ->
  Int ->
  UM.IOVector a %1 ->
  BO' w β (UM.IOVector a)
{-# INLINE copyImmutableInto #-}
copyImmutableInto source offset =
  Unsafe.toLinear \target -> unsafeSystemIOToBO do
    copyImmutable source offset target
    NonLinear.pure target

writeAt ::
  forall a β w.
  (U.Unbox a) =>
  Int ->
  a %1 ->
  UM.IOVector a %1 ->
  BO' w β (UM.IOVector a)
{-# INLINE writeAt #-}
writeAt =
  Unsafe.toLinear3 \index value target -> unsafeSystemIOToBO do
    UM.unsafeWrite target index value
    NonLinear.pure target

growTo ::
  forall a β w.
  (U.Unbox a) =>
  Int ->
  Int ->
  UM.IOVector a %1 ->
  BO' w β (UM.IOVector a)
{-# INLINE growTo #-}
growTo =
  Unsafe.toLinear3 \logicalSize requested buffer ->
    let !oldCapacity = UM.length buffer
     in if requested <= oldCapacity
          then Control.pure buffer
          else unsafeSystemIOToBO do
            grown <- UM.unsafeNew requested
            UM.unsafeCopy
              (UM.unsafeTake logicalSize grown)
              (UM.unsafeTake logicalSize buffer)
            NonLinear.pure grown

growthTarget :: Int -> Int -> Int
{-# INLINE growthTarget #-}
growthTarget oldCapacity required
  | required <= oldCapacity = oldCapacity
  | oldCapacity <= 0 = required `max` 1
  | oldCapacity > maxBound `quot` 2 = required
  | otherwise = required `max` (oldCapacity * 2)

checkedAdd :: (HasCallStack) => NonLinear.String -> Int -> Int -> Int
{-# INLINE checkedAdd #-}
checkedAdd operation left right
  | right > maxBound - left =
      error (operation <> ": capacity overflow")
  | otherwise = left + right

{- | Project a growable borrow to its fixed initialized prefix.

The projection preserves borrow kind and lifetime and exposes no spare capacity or growth operation.
It reads the header inside 'BO', so the prefix it sees is the one current at this point of the computation.
A shared result is bound linearly, like the result of any 'BO' action, while readers such as 'Data.Vector.Unboxed.Mutable.Linear.Borrow.copyAt' take a 'Share' unrestricted, so 'move' it before its first read: @Ur content \<- move Control.\<$\> getContents shared@.
-}
getContents ::
  forall a α β bk w.
  (U.Unbox a, α >= β) =>
  Borrow bk α (GrowableVector a) %1 ->
  BO' w β (Borrow bk α (Fixed.Vector a))
{-# INLINE getContents #-}
getContents =
  Unsafe.toLinear \(UnsafeAlias growable) -> Control.do
    Ur (logicalSize, buffer) <- readHeader growable
    Control.pure $! UnsafeAlias (Fixed.Internal.unsafeFromMutableSlice 0 logicalSize buffer)

-- | Borrow the fixed initialized prefix in a rank-2 no-growth scope.
withContent ::
  forall a bk α result w.
  (U.Unbox a) =>
  Borrow bk α (GrowableVector a) %1 ->
  ( forall β.
    Borrow bk (β /\ α) (Fixed.Vector a) %1 ->
    BO' w (β /\ α) result
  ) %1 ->
  BO' w α (result, Borrow bk α (GrowableVector a))
{-# INLINE withContent #-}
withContent =
  Unsafe.toLinear2 \vector action ->
    -- The growable borrow is handed back through `reviveAlias`, as the scalar delimiters do: see Note [Restoring a borrow must break its Core identity] in "Control.Monad.Borrow.Internal".
    unsafeSrunBO_ Control.do
      contents <- getContents (Unsafe.coerce vector)
      result <- action contents
      (result,) Control.<$> reviveAlias vector

-- | A result-discarding variant of 'withContent'.
withContent_ ::
  forall a result bk α w.
  (U.Unbox a, Consumable result) =>
  Borrow bk α (GrowableVector a) %1 ->
  ( forall β.
    Borrow bk (β /\ α) (Fixed.Vector a) %1 ->
    BO' w (β /\ α) result
  ) %1 ->
  BO' w α (Borrow bk α (GrowableVector a))
{-# INLINE withContent_ #-}
withContent_ vector action =
  withContent vector action Control.<&> \(result, vector) ->
    consume result `lseq` vector
