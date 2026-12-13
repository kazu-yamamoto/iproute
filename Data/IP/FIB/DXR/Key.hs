-- | 128-bit keys of "Data.IP.FIB.DXR", as two words, for building and
--   updating without 'Integer'.
module Data.IP.FIB.DXR.Key (
    Key (..),
    maxKey,
    succKey,
    orKey,
    setLow,
    lowZero,
    shiftRKey,
    shiftLKey,
    bitsAt,
) where

import Data.Bits
import Data.Word

-- | The high and the low word, ordered as one 128-bit number.
data Key = Key Word64 Word64
    deriving (Eq, Ord, Show)

maxKey :: Key
maxKey = Key maxBound maxBound

-- | The next key; wraps at 'maxKey'.
succKey :: Key -> Key
succKey (Key h l)
    | l == maxBound = Key (h + 1) 0
    | otherwise = Key h (l + 1)

orKey :: Key -> Key -> Key
orKey (Key h1 l1) (Key h2 l2) = Key (h1 .|. h2) (l1 .|. l2)

-- The lowest w bits set, for w from 0 to 64.
mask :: Int -> Word64
mask w
    | w >= 64 = maxBound
    | otherwise = bit w - 1

-- | Setting the lowest w bits, for w from 0 to 128.
setLow :: Key -> Int -> Key
setLow (Key h l) w
    | w >= 64 = Key (h .|. mask (w - 64)) maxBound
    | otherwise = Key h (l .|. mask w)

-- | Whether the lowest w bits are zero, for w from 0 to 128.
lowZero :: Key -> Int -> Bool
lowZero (Key h l) w
    | w >= 64 = l == 0 && h .&. mask (w - 64) == 0
    | otherwise = l .&. mask w == 0

-- | Shifts by 0 to 128 bits.
shiftRKey :: Key -> Int -> Key
shiftRKey (Key h l) s
    | s >= 64 = Key 0 (h `shiftR` (s - 64))
    | otherwise = Key (h `shiftR` s) (l `shiftR` s .|. h `shiftL` (64 - s))

shiftLKey :: Key -> Int -> Key
shiftLKey (Key h l) s
    | s >= 64 = Key (l `shiftL` (s - 64)) 0
    | otherwise = Key (h `shiftL` s .|. l `shiftR` (64 - s)) (l `shiftL` s)

-- | The w bits from bit s, for w up to 64.
bitsAt :: Key -> Int -> Int -> Word64
bitsAt k s w = case shiftRKey k s of
    Key _ l -> l .&. mask w
