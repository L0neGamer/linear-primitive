{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE TypeData #-}
{-# LANGUAGE UnliftedNewtypes #-}
{-# LANGUAGE ViewPatterns #-}

module Data.ByteArray.Linear
  ( ByteArray (..),
    MutableByteArray (..),
    Pinnedness (..),
    GetPinned (..),
    SPinnedness (..),
    newByteArrayPoly,
    newByteArray,
    newPinnedByteArray,
    newAlignedPinnedByteArray,
    -- , resizeMutableByteArray -- not yet!
    shrinkMutableByteArray,
    readByteArray,
    writeByteArray,
    indexByteArray,
    emptyByteArray,
    byteArrayFromList,
    byteArrayFromListN,
    foldrByteArray,
    freezeByteArray,
    thawByteArray,
    -- , runByteArray
    -- , createByteArray
  )
where

import BasePrelude (fmap)
import Control.Functor.Linear (Monad (..))
import Control.Functor.Linear qualified as Control
import Control.Monad.Primitive.Linear
import Control.Monad.ST.Linear
import Data.Kind (Type)
import Data.Primitive.ByteArray qualified as Prim
import Data.Primitive.Types qualified as Prim
import Data.Proxy (Proxy (Proxy))
import Data.Word (Word8)
import GHC.Base (Levity (..), RuntimeRep (..))
import GHC.Base qualified
import GHC.Exts
import GHC.Int (Int (I#))
import GHC.Prim as Prim
import System.IO.Linear as Linear
import Unsafe.Coerce (unsafeCoerce#)
import Unsafe.Linear qualified as Unsafe

type data Pinnedness = Pinned | Unpinned

data SPinnedness (p :: Pinnedness) where
  SPinned :: SPinnedness Pinned
  SUnpinned :: SPinnedness Unpinned

class GetPinned (p :: Pinnedness) where
  getPinned :: SPinnedness p

instance GetPinned Pinned where getPinned = SPinned

instance GetPinned Unpinned where getPinned = SUnpinned

type role MutableByteArray nominal nominal

data MutableByteArray (p :: Pinnedness) s
  = MkUnsafeMutableByteArray
      (MutableByteArray# s)

type role ByteArray nominal

data ByteArray (p :: Pinnedness)
  = MkUnsafeByteArray
      ByteArray#

instance Consumable (MutableByteArray p s) where
  consume = Unsafe.toLinear $ \(MkUnsafeMutableByteArray _) -> ()

instance Consumable (ByteArray p) where
  consume = Unsafe.toLinear $ \(MkUnsafeByteArray _) -> ()

newByteArrayPoly :: forall p m. (PrimMonad m, GetPinned p) => Int %1 -> m (MutableByteArray p (PrimState m))
{-# INLINE newByteArrayPoly #-}
newByteArrayPoly = case getPinned @p of
  SPinned -> newPinnedByteArray
  SUnpinned -> newByteArray

newByteArray :: (PrimMonad m) => Int %1 -> m (MutableByteArray Unpinned (PrimState m))
{-# INLINE newByteArray #-}
newByteArray (I# n#) =
  primitive func
  where
    func s# = case Unsafe.toLinear2 newByteArray# n# s# of
      (# s'#, arr# #) -> (# s'#, MkUnsafeMutableByteArray arr# #)

newPinnedByteArray :: (PrimMonad m) => Int %1 -> m (MutableByteArray Pinned (PrimState m))
{-# INLINE newPinnedByteArray #-}
newPinnedByteArray (I# n#) =
  primitive func
  where
    func s# = case Unsafe.toLinear2 newPinnedByteArray# n# s# of
      (# s'#, arr# #) -> (# s'#, MkUnsafeMutableByteArray arr# #)

newAlignedPinnedByteArray :: (PrimMonad m) => Int %1 -> Int %1 -> m (MutableByteArray Pinned (PrimState m))
{-# INLINE newAlignedPinnedByteArray #-}
newAlignedPinnedByteArray (I# n#) (I# k#) =
  primitive func
  where
    func s# = case Unsafe.toLinear3 newAlignedPinnedByteArray# n# k# s# of
      (# s'#, arr# #) -> (# s'#, MkUnsafeMutableByteArray arr# #)

-- Commented out for now because resize mutable bytearray additional options
-- are not in GHC yet.
-- -- | Either resizes in place or returns a new array. The new array would be unpinned,
-- -- so the return of this is Unpinned.
-- resizeMutableByteArray :: PrimMonad m => MutableByteArray p (PrimState m) %1 -> Int %1 -> m (MutableByteArray Unpinned (PrimState m))
-- resizeMutableByteArray (MkUnsafeMutableByteArray arr#) (I# n#)
--   = primitive func
--   where
--   func s# = case Unsafe.toLinear3 resizeMutableByteArray# arr# n# s# of
--     (# s'#, arr'# #) -> (# s'#, MkUnsafeMutableByteArray arr'# #)

-- | Shrinking must result in a smaller array
shrinkMutableByteArray :: (PrimMonad m) => MutableByteArray p (PrimState m) %1 -> Int %1 -> m (MutableByteArray p (PrimState m))
shrinkMutableByteArray (MkUnsafeMutableByteArray arr#) (I# n#) =
  primitive (Unsafe.toLinear3 func arr# n#)
  where
    func arr n s = (# shrinkMutableByteArray# arr n s, MkUnsafeMutableByteArray arr #)

readByteArray :: (Prim.Prim a, PrimMonad m) => MutableByteArray p (PrimState m) %1 -> Int %1 -> m (MutableByteArray p (PrimState m), a)
{-# INLINE readByteArray #-}
readByteArray (MkUnsafeMutableByteArray arr#) (I# i#) =
  primitive (Unsafe.toLinear3 func arr# i#)
  where
    func arr n s = case Prim.readByteArray# arr n s of
      (# s', a #) -> (# s', (MkUnsafeMutableByteArray arr, a) #)

writeByteArray :: (Prim.Prim a, PrimMonad m) => MutableByteArray p (PrimState m) %1 -> Int %1 -> a %1 -> m (MutableByteArray p (PrimState m))
{-# INLINE writeByteArray #-}
writeByteArray (MkUnsafeMutableByteArray arr#) (I# i#) x =
  primitive (Unsafe.toLinearN @4 func arr# i# x)
  where
    func arr n x' s = (# Prim.writeByteArray# arr n x' s, MkUnsafeMutableByteArray arr #)

indexByteArray :: (Prim.Prim a) => ByteArray p %1 -> Int %1 -> (ByteArray p, a)
{-# INLINE indexByteArray #-}
indexByteArray = Unsafe.toLinear2 $
  \(MkUnsafeByteArray arr#) (I# i#) -> (MkUnsafeByteArray arr#, Prim.indexByteArray# arr# i#)

emptyByteArray :: forall p. (GetPinned p) => ByteArray p
emptyByteArray = runST (newByteArrayPoly @p 0 >>= freezeByteArray)

byteArrayFromList :: forall a p. (Prim.Prim a, GetPinned p) => [a] %1 -> ByteArray p
byteArrayFromList ys =
  let !(Ur n, xs) = length ys
   in byteArrayFromListN n xs

byteArrayFromListN :: forall a p. (Prim.Prim a, GetPinned p) => Int %1 -> [a] %1 -> ByteArray p
byteArrayFromListN n ys = runST body
  where
    body :: ST s (ByteArray p)
    body = Control.do
      let !(size, n') = dup2 n
      mba <- newByteArrayPoly @p size
      go ys n' 0 mba Control.>>= freezeByteArray

    go :: [a] %1 -> Int %1 -> Int %1 -> MutableByteArray p s %1 -> ST s (MutableByteArray p s)
    go as size index' mba = case as of
      [] -> if size == index' then Control.return mba else mba `lseq` error "byteArrayFromListN" "list length less than specified size"
      x : xs -> Control.do
        let !(writeIndex, nextIndex) = dup2 index'
        mba' <- writeByteArray mba writeIndex x
        go xs size (nextIndex + 1) mba'

freezeByteArray :: (PrimMonad m) => MutableByteArray p (PrimState m) %1 -> m (ByteArray p)
freezeByteArray (MkUnsafeMutableByteArray arr#) =
  primitive func
  where
    func s# = case Unsafe.toLinear2 unsafeFreezeByteArray# arr# s# of
      (# s'#, arr'# #) -> (# s'#, MkUnsafeByteArray arr'# #)

thawByteArray :: (PrimMonad m) => ByteArray p %1 -> m (MutableByteArray p (PrimState m))
thawByteArray (MkUnsafeByteArray arr#) =
  primitive func
  where
    func s# = case Unsafe.toLinear2 unsafeThawByteArray# arr# s# of
      (# s'#, arr'# #) -> (# s'#, MkUnsafeMutableByteArray arr'# #)

-- | Right-fold over the elements of a 'ByteArray'.
foldrByteArray :: forall a b p. (Prim.Prim a) => (a %1 -> b %1 -> b) -> b %1 -> ByteArray p %1 -> (b, ByteArray p)
{-# INLINE foldrByteArray #-}
foldrByteArray f z arrInput = go 0 z arrSizeOf'
  where
    !(Ur maxI, arrSizeOf') =
      let !(Ur i, arrSizeOf) = sizeofByteArray arrInput
       in (Ur (i `quot` Prim.sizeOfType @a), arrSizeOf)
    go :: Int -> b %1 -> ByteArray p %1 -> (b, ByteArray p)
    go ind z' arr
      | ind < maxI =
          let !(arr', a) = indexByteArray arr ind
              !(recB, retArr) = go (ind + 1) z' arr'
           in (f a recB, retArr)
      | otherwise = (z', arr)

sizeofByteArray :: ByteArray p %1 -> (Ur Int, ByteArray p)
sizeofByteArray = Unsafe.toLinear \(MkUnsafeByteArray arr#) ->
  (Ur (I# (sizeofByteArray# arr#)), MkUnsafeByteArray arr#)

-- -- | Copy a slice of an immutable byte array to a mutable byte array.
-- --
-- -- /Note:/ this function does not do bounds or overlap checking.
-- copyByteArray
--   :: PrimMonad m
--   => MutableByteArray p (PrimState m) -- ^ destination array
--   %1 -> Int                            -- ^ offset into destination array
--   %1 -> ByteArray p'                      -- ^ source array
--   %1 -> Int                            -- ^ offset into source array
--   %1 -> Int                            -- ^ number of bytes to copy
--   %1 -> m ()
-- {-# INLINE copyByteArray #-}
-- copyByteArray (MutableByteArray dst#) doff (ByteArray src#) soff sz
--   = primitive_ (copyByteArray# src# (unI# soff) dst# (unI# doff) (unI# sz))

-- -- | Copy a slice of a mutable byte array into another array. The two slices
-- -- may not overlap.
-- --
-- -- /Note:/ this function does not do bounds or overlap checking.
-- copyMutableByteArray
--   :: PrimMonad m
--   => MutableByteArray p (PrimState m) -- ^ destination array
--   %1 -> Int                            -- ^ offset into destination array
--   %1 -> MutableByteArray p (PrimState m) -- ^ source array
--   %1 -> Int                            -- ^ offset into source array
--   %1 -> Int                            -- ^ number of bytes to copy
--   %1 -> m ()
-- {-# INLINE copyMutableByteArray #-}
-- copyMutableByteArray (MutableByteArray dst#) doff
--                      (MutableByteArray src#) soff sz
--   = primitive_ (op src# (unI# soff) dst# (unI# doff) (unI# sz))
--   where
--     op = copyMutableByteArrayNonOverlapping#

-- -- | Copy a slice of a byte array to an unmanaged pointer address. These must not
-- -- overlap. The offset and length are given in elements, not in bytes.
-- --
-- -- /Note:/ this function does not do bounds or overlap checking.
-- --
-- -- @since 0.7.1.0
-- copyByteArrayToPtr
--   :: forall m a p. (PrimMonad m, Prim.Prim a)
--   => Ptr a -- ^ destination
--   %1-> ByteArray p -- ^ source array
--   %1-> Int -- ^ offset into source array, interpreted as elements of type @a@
--   %1-> Int -- ^ number of elements to copy
--   %1-> m ()
-- {-# INLINE copyByteArrayToPtr #-}
-- copyByteArrayToPtr (Ptr dst#) (ByteArray src#) soff sz
--   = primitive_ (copyByteArrayToAddr# src# (unI# soff *# siz#) dst# (unI# sz *# siz#))
--   where
--   siz# = sizeOfType# (Proxy :: Proxy a)

-- -- | Copy from an unmanaged pointer address to a byte array. These must not
-- -- overlap. The offset and length are given in elements, not in bytes.
-- --
-- -- /Note:/ this function does not do bounds or overlap checking.
-- copyPtrToMutableByteArray :: forall m a p. (PrimMonad m, Prim.Prim a)
--   => MutableByteArray p (PrimState m) -- ^ destination array
--   %1 -> Int   -- ^ destination offset given in elements of type @a@
--   %1 -> Ptr a -- ^ source pointer
--   %1 -> Int   -- ^ number of elements
--   %1 -> m ()
-- {-# INLINE copyPtrToMutableByteArray #-}
-- copyPtrToMutableByteArray (MutableByteArray ba#) (I# doff#) (Ptr addr#) (I# n#) =
--   primitive_ (copyAddrToByteArray# addr# ba# (doff# *# siz#) (n# *# siz#))
--   where
--   siz# = sizeOfType# (Proxy :: Proxy a)

-- -- | Copy a slice of a mutable byte array to an unmanaged pointer address.
-- -- These must not overlap. The offset and length are given in elements, not
-- -- in bytes.
-- --
-- -- /Note:/ this function does not do bounds or overlap checking.
-- --
-- -- @since 0.7.1.0
-- copyMutableByteArrayToPtr
--   :: forall m a p. (PrimMonad m, Prim.Prim a)
--   => Ptr a -- ^ destination
--   %1 -> MutableByteArray p (PrimState m) -- ^ source array
--   %1 -> Int -- ^ offset into source array, interpreted as elements of type @a@
--   %1 -> Int -- ^ number of elements to copy
--   %1 -> m ()
-- {-# INLINE copyMutableByteArrayToPtr #-}
-- copyMutableByteArrayToPtr (Ptr dst#) (MutableByteArray src#) soff sz
--   = primitive_ (copyMutableByteArrayToAddr# src# (unI# soff *# siz#) dst# (unI# sz *# siz#))
--   where
--   siz# = sizeOfType# (Proxy :: Proxy a)

-- ------
-- --- These latter two should be DEPRECATED
-- -----

-- -- | Copy a slice of a byte array to an unmanaged address. These must not
-- -- overlap.
-- --
-- -- Note: This function is just 'copyByteArrayToPtr' where @a@ is 'Word8'.
-- --
-- -- @since 0.6.4.0
-- copyByteArrayToAddr
--   :: PrimMonad m
--   => Ptr Word8 -- ^ destination
--   -> ByteArray -- ^ source array
--   -> Int -- ^ offset into source array
--   -> Int -- ^ number of bytes to copy
--   -> m ()
-- {-# INLINE copyByteArrayToAddr #-}
-- copyByteArrayToAddr (Ptr dst#) (ByteArray src#) soff sz
--   = primitive_ (copyByteArrayToAddr# src# (unI# soff) dst# (unI# sz))

-- -- | Copy a slice of a mutable byte array to an unmanaged address. These must
-- -- not overlap.
-- --
-- -- Note: This function is just 'copyMutableByteArrayToPtr' where @a@ is 'Word8'.
-- --
-- -- @since 0.6.4.0
-- copyMutableByteArrayToAddr
--   :: PrimMonad m
--   => Ptr Word8 -- ^ destination
--   -> MutableByteArray (PrimState m) -- ^ source array
--   -> Int -- ^ offset into source array
--   -> Int -- ^ number of bytes to copy
--   -> m ()
-- {-# INLINE copyMutableByteArrayToAddr #-}
-- copyMutableByteArrayToAddr (Ptr dst#) (MutableByteArray src#) soff sz
--   = primitive_ (copyMutableByteArrayToAddr# src# (unI# soff) dst# (unI# sz))

-- -- | Copy a slice of a mutable byte array into another, potentially
-- -- overlapping array.
-- moveByteArray
--   :: PrimMonad m
--   => MutableByteArray (PrimState m) -- ^ destination array
--   -> Int                            -- ^ offset into destination array
--   -> MutableByteArray (PrimState m) -- ^ source array
--   -> Int                            -- ^ offset into source array
--   -> Int                            -- ^ number of bytes to copy
--   -> m ()
-- {-# INLINE moveByteArray #-}
-- moveByteArray (MutableByteArray dst#) doff
--               (MutableByteArray src#) soff sz
--   = primitive_ (copyMutableByteArray# src# (unI# soff) dst# (unI# doff) (unI# sz))

-- -- | Fill a slice of a mutable byte array with a value. The offset and length
-- -- are given in elements of type @a@ rather than in bytes.
-- --
-- -- /Note:/ this function does not do bounds checking.
-- setByteArray
--   :: (Prim.Prim a, PrimMonad m)
--   => MutableByteArray (PrimState m) -- ^ array to fill
--   -> Int                            -- ^ offset into array
--   -> Int                            -- ^ number of values to fill
--   -> a                              -- ^ value to fill with
--   -> m ()
-- {-# INLINE setByteArray #-}
-- setByteArray (MutableByteArray dst#) (I# doff#) (I# sz#) x
--   = primitive_ (setByteArray# dst# doff# sz# x)

-- -- | Fill a slice of a mutable byte array with a byte.
-- --
-- -- /Note:/ this function does not do bounds checking.
-- fillByteArray
--   :: PrimMonad m
--   => MutableByteArray (PrimState m) -- ^ array to fill
--   -> Int                            -- ^ offset into array
--   -> Int                            -- ^ number of bytes to fill
--   -> Word8                          -- ^ byte to fill with
--   -> m ()
-- {-# INLINE fillByteArray #-}
-- fillByteArray = setByteArray

-- type data Pinnedness = Pinned | Unpinned

-- type role MutableByteArray nominal nominal
-- data MutableByteArray (p :: Pinnedness) s = MkUnsafeMutableByteArray
--   (MutableByteArray# s)

-- mkPinnedMutableByteArray :: MutableByteArray# s -> Maybe (MutableByteArray Pinned s)
-- mkPinnedMutableByteArray mba
--   | isTrue# (isMutableByteArrayPinned# mba) = Just $ MkUnsafeMutableByteArray mba
--   | otherwise = Nothing

-- mkUnpinnedMutableByteArray :: MutableByteArray# s -> Maybe (MutableByteArray Unpinned s)
-- mkUnpinnedMutableByteArray mba
--   | not (isTrue# (isMutableByteArrayPinned# mba)) = Just $ MkUnsafeMutableByteArray mba
--   | otherwise = Nothing

-- -- unMutableByteArray :: MutableByteArray p s -> MutableByteArray#

-- pattern MutableByteArrayPinned :: MutableByteArray# s -> MutableByteArray Pinned s
-- pattern MutableByteArrayPinned arr <- (mkPinnedMutableByteArray -> Just (MkUnsafeMutableByteArray arr))
--   where MutableByteArrayPinned arr = MkUnsafeMutableByteArray arr

-- pattern MutableByteArrayUnpinned :: MutableByteArray# s -> MutableByteArray Unpinned s
-- pattern MutableByteArrayUnpinned arr <- (mkUnpinnedMutableByteArray -> Just (MkUnsafeMutableByteArray arr))
--   where MutableByteArrayUnpinned arr = MkUnsafeMutableByteArray arr

-- {-# COMPLETE MutableByteArrayPinned, MutableByteArrayUnpinned #-}

-- newByteArray :: forall a. Int %1 -> (forall s. MutableByteArray Unpinned s %1 -> a) %1 -> a
-- newByteArray i withArr = runST $ Control.do
--     mba <- newByteArray i
--     pure $ withArr (MkUnsafeMutableByteArray mbda)

-- ST (\s -> case newByteArray# i s of
--   (# s', arr #) -> (# s', withArr $ MkUnsafeMutableByteArray arr #) )
