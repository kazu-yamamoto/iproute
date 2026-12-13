{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- | Low-level parts of "Data.IP.FIB.DXR": the C search and uninitialized
--   or copied unboxed arrays.
module Data.IP.FIB.DXR.Prim (
    searchBelow,
    newU,
    grow,
    growM,
    shrinkM,
) where

import Control.Monad.ST (ST)
import Data.Array.Base (STUArray (..), UArray (..))
import Data.Word
import GHC.Exts (
    ByteArray#,
    Int (..),
    copyByteArray#,
    copyMutableByteArray#,
    newByteArray#,
    shrinkMutableByteArray#,
    (*#),
 )
import GHC.ST (ST (..))

foreign import ccall unsafe "iproute_dxr_walk"
    c_walk
        :: ByteArray#
        -> ByteArray#
        -> ByteArray#
        -> ByteArray#
        -> ByteArray#
        -> ByteArray#
        -> ByteArray#
        -> ByteArray#
        -> Word32
        -> Word64
        -> Word64
        -> Word32

-- | The search below a direct table entry for a key, given the
--   second-level tables, the large chunks and the range tables; see
--   cbits/iproute_dxr.c.
searchBelow
    :: UArray Int Word32
    -> UArray Int Word64
    -> UArray Int Word32
    -> UArray Int Word64
    -> UArray Int Word64
    -> UArray Int Word32
    -> UArray Int Word64
    -> UArray Int Word32
    -> Word32
    -> Word64
    -> Word64
    -> Word32
searchBelow
    (UArray _ _ _ l2)
    (UArray _ _ _ big)
    (UArray _ _ _ r16)
    (UArray _ _ _ r32)
    (UArray _ _ _ s64)
    (UArray _ _ _ v64)
    (UArray _ _ _ s128)
    (UArray _ _ _ v128) =
        c_walk l2 big r16 r32 s64 v64 s128 v128
{-# INLINE searchBelow #-}

-- | An uninitialized array of n elements of sz bytes.
newU :: Int -> Int -> ST s (STUArray s Int e)
newU (I# sz) n@(I# n#) = ST $ \s0 -> case newByteArray# (sz *# n#) s0 of
    (# s1, mba #) -> (# s1, STUArray 0 (n - 1) n mba #)

-- | A new array of n elements of sz bytes, starting with a copy of the
--   first m of a.
grow :: Int -> UArray Int e -> Int -> Int -> ST s (STUArray s Int e)
grow sz@(I# sz#) (UArray _ _ _ ba) (I# m) n = do
    STUArray l u k mba <- newU sz n
    ST $ \s0 -> case copyByteArray# ba 0# mba 0# (sz# *# m) s0 of
        s1 -> (# s1, STUArray l u k mba #)

-- | 'grow' from a mutable array.
growM :: Int -> STUArray s Int e -> Int -> Int -> ST s (STUArray s Int e)
growM sz@(I# sz#) (STUArray _ _ _ src) (I# m) n = do
    STUArray l u k mba <- newU sz n
    ST $ \s0 -> case copyMutableByteArray# src 0# mba 0# (sz# *# m) s0 of
        s1 -> (# s1, STUArray l u k mba #)

-- | Shrinks an array of elements of sz bytes to n elements, in place.
shrinkM :: Int -> STUArray s Int e -> Int -> ST s (STUArray s Int e)
shrinkM (I# sz#) (STUArray _ _ _ mba) n@(I# n#) =
    ST $ \s0 -> case shrinkMutableByteArray# mba (sz# *# n#) s0 of
        s1 -> (# s1, STUArray 0 (n - 1) n mba #)
