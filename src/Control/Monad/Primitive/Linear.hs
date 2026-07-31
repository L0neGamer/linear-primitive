{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeData #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE RequiredTypeArguments #-}

-- | Refer to @Control.Monad.Primitive@ for documentation.

module Control.Monad.Primitive.Linear
  ( PrimMonad
    ( PrimState
    , primitive
    )
  , RealWorld
  , primitive_
  , PrimBase (internal)
  , MonadPrim
  , MonadPrimBase
  , liftPrim
  , primToPrim
  , primToIO
  , primToST
  , ioToPrim
  , stToPrim
  , unsafePrimToPrim
  , unsafePrimToIO
  , unsafePrimToST
  , unsafeSTToPrim
  , unsafeIOToPrim
  , unsafeInlinePrim
  , unsafeInlineIO
  , unsafeInlineST
  , keepAliveWith
  , evalPrim
  -- , unsafeInterleave
  -- , unsafeDupableInterleave
  -- , noDuplicate
  )
  where

import Control.Functor.Linear qualified as Control
import Control.Functor.Linear (Monad (..))
import GHC.Prim as Prim
import System.IO.Linear as Linear
import Control.Monad.ST.Linear
import GHC.Int (Int (I#))
-- import Data.ByteArray.Linear
import Data.Primitive.Types qualified as Prim
-- import Data.Primitive.ByteArray qualified
import Unsafe.Linear qualified as Unsafe
import Data.Kind (Type)
import GHC.Base (Levity (..), RuntimeRep (..))
import GHC.Base qualified
import Unsafe.Coerce (unsafeCoerce#)

type Result# s a = (# State# s, a #)
type ResultPrim# m a = Result# (PrimState m) a

class Control.Monad m => PrimMonad m where
  type PrimState m

  primitive :: (State# (PrimState m) %1 -> ResultPrim# m a) %1 -> m a

primitive_ :: PrimMonad m => (State# (PrimState m) %1 -> (# State# (PrimState m) #)) %1 -> m ()
primitive_ f = primitive \s -> case f s of
  (# s' #) -> (# s', () #)

instance PrimMonad Linear.IO where
  type PrimState Linear.IO = RealWorld

  primitive = IO

instance PrimMonad (ST s) where
  type PrimState (ST s) = s

  primitive = ST

class PrimMonad m => PrimBase m where
  internal :: m a %1 -> State# (PrimState m) %1 -> ResultPrim# m a

instance PrimBase Linear.IO where
  internal (IO f) = f

instance PrimBase (ST s) where
  internal (ST f) = f

class (PrimMonad m, s ~ PrimState m) => MonadPrim s m
instance (PrimMonad m, s ~ PrimState m) => MonadPrim s m

class (PrimBase m, MonadPrim s m) => MonadPrimBase s m 
instance (PrimBase m, MonadPrim s m) => MonadPrimBase s m

liftPrim
  :: (PrimBase m1, PrimMonad m2, PrimState m1 ~ PrimState m2) => m1 a -> m2 a
{-# INLINE liftPrim #-}
liftPrim = primToPrim

primToPrim :: (PrimBase m1, PrimMonad m2, PrimState m1 ~ PrimState m2)
        => m1 a -> m2 a
{-# INLINE primToPrim #-}
primToPrim m = primitive (internal m)

primToIO :: (PrimBase m, PrimState m ~ RealWorld) => m a -> Linear.IO a
{-# INLINE primToIO #-}
primToIO = primToPrim

primToST :: PrimBase m => m a -> ST (PrimState m) a
{-# INLINE primToST #-}
primToST = primToPrim

ioToPrim :: (PrimMonad m, PrimState m ~ RealWorld) => Linear.IO a -> m a
{-# INLINE ioToPrim #-}
ioToPrim = primToPrim

stToPrim :: PrimMonad m => ST (PrimState m) a -> m a
{-# INLINE stToPrim #-}
stToPrim = primToPrim

unsafePrimToPrim :: forall m1 m2 a .(PrimBase m1, PrimMonad m2) => m1 a -> m2 a
{-# INLINE unsafePrimToPrim #-}
unsafePrimToPrim m = primitive
  ( unsafeCoerceLinear#
    (State# (PrimState m1) %1 -> ResultPrim# m1 a)
    (State# (PrimState m2) %1 -> ResultPrim# m2 a)
    (internal m)
  )

unsafePrimToST :: PrimBase m => m a -> ST s a
{-# INLINE unsafePrimToST #-}
unsafePrimToST = unsafePrimToPrim

unsafePrimToIO :: PrimBase m => m a -> Linear.IO a
{-# INLINE unsafePrimToIO #-}
unsafePrimToIO = unsafePrimToPrim

unsafeSTToPrim :: PrimMonad m => ST s a -> m a
{-# INLINE unsafeSTToPrim #-}
unsafeSTToPrim = unsafePrimToPrim

unsafeIOToPrim :: PrimMonad m => Linear.IO a -> m a
{-# INLINE unsafeIOToPrim #-}
unsafeIOToPrim = unsafePrimToPrim

unsafeInlinePrim :: PrimBase m => m a -> a
{-# INLINE unsafeInlinePrim #-}
unsafeInlinePrim m = unsafeInlineIO (unsafePrimToIO m)

unsafeInlineIO :: Linear.IO a -> a
{-# INLINE unsafeInlineIO #-}
unsafeInlineIO m = case internal' m realWorld# of (# _, r #) -> r
  where
  internal' (IO f) = f

unsafeInlineST :: ST s a -> a
{-# INLINE unsafeInlineST #-}
unsafeInlineST = unsafeInlinePrim

-- | Differs from usual keepAlive by giving the value to keep alive to the
-- computation.
--
-- My understanding is that usually the value is being used in the computation,
-- so let's make it explicit.
--
-- If a user wants to retrieve their `a`, they should be able to.
keepAliveWith :: forall {l :: Levity} (m :: Type -> Type) (a :: TYPE (BoxedRep l)) r . PrimBase m
  => a -- ^ Value @x@ to keep alive while computation @k@ runs.
  %1 -> (a %1 -> m r) -- ^ Computation @k@, given @x@
  %1 -> m r
keepAliveWith = unsafeCoerceLinear#
  (GHC.Base.Any %1 -> (GHC.Base.Any %1 -> m r) %1 -> m r)
  (a %1 -> (a %1 -> m r) %1 -> m r)
  (Unsafe.toLinear keepAliveSub)
  where
  keepAliveRealWorld :: forall p (b :: TYPE (TupleRep [GHC.Base.ZeroBitRep, GHC.Base.LiftedRep])) . p %1 -> State# RealWorld %1 -> (State# RealWorld %1 -> b) %1 -> b
  keepAliveRealWorld p s f =
    Unsafe.toLinear3 keepAlive# p s (Unsafe.toLinear f)

  keepAliveSub :: GHC.Base.Any -> (GHC.Base.Any %1 -> m r) %1 -> m r
  keepAliveSub b comp =
    primitive \s ->
      unsafeCoerceLinear# (Result# RealWorld r) (ResultPrim# m r)
      ( Unsafe.toLinear3 keepAliveRealWorld
        b
        (unsafeCoerceLinear# (State# (PrimState m)) (State# RealWorld) s)
        ( unsafeCoerceLinear#
            (State# (PrimState m) %1 -> ResultPrim# m r)
            (State# RealWorld %1 -> Result# RealWorld r)
          (internal (comp b))
        )
        
      )

unsafeCoerceLinear# :: forall (r :: RuntimeRep) .
  forall (t0 :: TYPE r) -> forall (t1 :: TYPE r) -> t0 %1 -> t1
unsafeCoerceLinear# t0 t1 = (unsafeCoerce# :: ((Any %1 -> Any) -> (t0 %1 -> t1)))
  (Unsafe.toLinear (unsafeCoerce# :: Any -> Any))

evalPrim :: forall a m . PrimMonad m => a -> m a
evalPrim a = primitive (\s -> Unsafe.toLinear2 GHC.Base.seq# a s)

-- noDuplicate :: PrimMonad m => m ()
-- noDuplicate = primitive \ s -> (# Unsafe.toLinear noDuplicate# s, () #)

-- unsafeInterleave, unsafeDupableInterleave :: PrimBase m => m a -> m a
-- unsafeInterleave x = unsafeDupableInterleave (noDuplicate >> x)
-- unsafeDupableInterleave x = primitive \ s ->
--   (# s, case internal x s of (# _, r #) -> r #)
--   -- let r' = case internal x s of (# _, r #) -> r in (# s, r' #)
-- {-# INLINE unsafeInterleave #-}
-- {-# NOINLINE unsafeDupableInterleave #-}
-- -- See Note [unsafeDupableInterleaveIO should not be inlined]
-- -- in GHC.IO.Unsafe

die :: String -> String -> a
die fun problem = error $ "Control.Monad.Primitive.Linear." ++ fun ++ ": " ++ problem

