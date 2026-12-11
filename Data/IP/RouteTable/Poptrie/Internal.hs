{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- | Internals of "Data.IP.RouteTable.Poptrie": the layout, the C walk and
--   construction with explicit limits.
module Data.IP.RouteTable.Poptrie.Internal where

import Control.Monad (forM_, zipWithM_)
import Control.Monad.ST (ST, runST)
import Data.Array (Array, listArray)
import Data.Array.Base (UArray (..), unsafeAt, unsafeFreeze, unsafeWrite)
import Data.Array.ST (STUArray, newArray, runSTUArray)
import Data.Bits
import Data.List (partition, sortOn)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Data.STRef
import qualified Data.Set as S
import Data.Word
import GHC.Exts (ByteArray#)
import Prelude hiding (lookup)

import Data.IP.Addr
import Data.IP.Range
import Data.IP.RouteTable.Internal (IPRTable, Routable)
import qualified Data.IP.RouteTable.Internal as RT

----------------------------------------------------------------

-- | Addresses that a t'Poptrie' can be keyed by: 'IPv4' and 'IPv6'.
class Routable k => PoptrieKey k where
    -- The key as 128 bits, left-aligned.
    keyHi :: k -> Word64
    keyLo :: k -> Word64

instance PoptrieKey IPv4 where
    keyHi (IP4 w) = fromIntegral w `unsafeShiftL` 32
    keyLo _ = 0
    {-# INLINE keyHi #-}
    {-# INLINE keyLo #-}

instance PoptrieKey IPv6 where
    keyHi (IP6W h _) = h
    keyLo (IP6W _ l) = l
    {-# INLINE keyHi #-}
    {-# INLINE keyLo #-}

-- | A read-only routing table keyed by @k@ ('IPv4' or 'IPv6').
data Poptrie k a
    = Poptrie
        (UArray Int Word32)
        -- ^ Direct table for the top 'dpBits' bits: a leaf (flagged) or a node
        (UArray Int Word64)
        -- ^ Three words per node: child bitmap, leaf bitmap, leaf base .|. child base << 32
        (UArray Int Word32)
        -- ^ Leaves: value index + 1, or 0 for no route
        (Array Int a)
        -- ^ Distinct values

dpBits :: Int
dpBits = 18

stride :: Int
stride = 6

leafFlag :: Word32
leafFlag = 0x80000000

----------------------------------------------------------------
-- Lookup

-- Walks the nodes from node n; see cbits/iproute_poptrie.c.
foreign import ccall unsafe "iproute_poptrie_walk"
    c_walk :: ByteArray# -> ByteArray# -> Word64 -> Word64 -> Word64 -> Word32

-- | Longest-prefix match: the value of the most specific route that
--   contains the address.
lookup :: PoptrieKey k => k -> Poptrie k a -> Maybe a
lookup k (Poptrie dir (UArray _ _ _ nodes) (UArray _ _ _ leaves) vals)
    | d .&. leafFlag /= 0 = value (d .&. complement leafFlag)
    | otherwise = value (c_walk nodes leaves hi (keyLo k) (fromIntegral d))
  where
    hi = keyHi k
    d = unsafeAt dir (fromIntegral (hi `unsafeShiftR` (64 - dpBits)))
    value 0 = Nothing
    value i = Just (unsafeAt vals (fromIntegral i - 1))
{-# INLINE lookup #-}

----------------------------------------------------------------
-- Construction

-- | Why a t'Poptrie' cannot be built: the table is too large for its
--   32-bit indices.
data PoptrieError
    = -- | More than 2^31 - 1 distinct values.
      TooManyValues
    | -- | More than 2^32 - 1 nodes.
      TooManyNodes
    | -- | More than 2^32 - 1 leaves.
      TooManyLeaves
    deriving (Eq, Show)

-- | The largest numbers of values, nodes and leaves.
data Limits = Limits
    { limitValues :: Integer
    , limitNodes :: Integer
    , limitLeaves :: Integer
    }

-- | The limits of the layout.
defaultLimits :: Limits
defaultLimits =
    Limits
        { limitValues = toInteger leafFlag - 1
        , limitNodes = 0xffffffff
        , limitLeaves = 0xffffffff
        }

-- | Building a t'Poptrie' from a list.
fromList
    :: (PoptrieKey k, Ord a) => [(AddrRange k, a)] -> Either PoptrieError (Poptrie k a)
fromList = fromIPRTable . RT.fromList

-- | Building a t'Poptrie' from an 'IPRTable'.
--   'Ord' is used to share equal values.
fromIPRTable
    :: (PoptrieKey k, Ord a) => IPRTable k a -> Either PoptrieError (Poptrie k a)
fromIPRTable = fromIPRTableWith defaultLimits

-- | 'fromIPRTable' with the given limits.
fromIPRTableWith
    :: (PoptrieKey k, Ord a)
    => Limits -> IPRTable k a -> Either PoptrieError (Poptrie k a)
fromIPRTableWith lim rib
    | toInteger nvals > limitValues lim = Left TooManyValues
    | toInteger nNodes > limitNodes lim = Left TooManyNodes
    | toInteger nLeaves > limitLeaves lim = Left TooManyLeaves
    | otherwise = Right (runST (layout dirDefs tops nNodes nLeaves vals))
  where
    ents = RT.toList rib
    vs = S.toAscList (S.fromList (map snd ents))
    nvals = length vs
    vals = listArray (0, nvals - 1) vs
    ids = M.fromDistinctAscList (zip vs [1 ..])
    routes =
        [ Route (keyHi a) (keyLo a) (mlen r) (ids M.! v)
        | (r, v) <- ents
        , let a = addr r
        ]
    (shallow, deep) = partition (\(Route _ _ l _) -> l <= dpBits) routes
    dirDefs =
        paint dpBits (\h _ -> fromIntegral (h `unsafeShiftR` (64 - dpBits))) 0 0 shallow
    groups = M.fromListWith (++) [(topIndex r, [r]) | r <- deep]
    tops = [(i, build dpBits (unsafeAt dirDefs i) g) | (i, g) <- M.toAscList groups]
    nNodes = sum (map (countN . snd) tops)
    nLeaves = sum (map (countL . snd) tops)
    countN (PNode _ _ _ ks) = 1 + sum (map countN ks) :: Int
    countL (PNode _ _ ls ks) = length ls + sum (map countL ks) :: Int

topIndex :: Route -> Int
topIndex (Route h _ _ _) = fromIntegral (h `unsafeShiftR` (64 - dpBits))

-- A route: key, mask length and leaf.
data Route = Route Word64 Word64 Int Word32

-- A node before layout: child bitmap, leaf bitmap, leaves and children.
data PNode = PNode Word64 Word64 [Word32] [PNode]

-- The 6 bits of a key at bit d.
chunk :: Word64 -> Word64 -> Int -> Int
chunk hi lo d
    | d + stride <= 64 = fromIntegral ((hi `unsafeShiftL` d) `unsafeShiftR` 58)
    | d >= 64 = fromIntegral ((lo `unsafeShiftL` (d - 64)) `unsafeShiftR` 58)
    | otherwise =
        fromIntegral
            (((hi `unsafeShiftL` d) `unsafeShiftR` 58) .|. (lo `unsafeShiftR` (122 - d)))

-- Paints the slots of a level of 2^bits slots starting at depth: shorter
-- routes first so that longer ones win.
paint
    :: Int
    -> (Word64 -> Word64 -> Int)
    -> Word32
    -> Int
    -> [Route]
    -> UArray Int Word32
paint bits index def depth rs = runSTUArray $ do
    m <- newArray (0, (1 `unsafeShiftL` bits) - 1) def
    forM_ (sortOn (\(Route _ _ l _) -> l) rs) $ \(Route h o l v) -> do
        let start = index h o
            end = start + (1 `unsafeShiftL` (depth + bits - l)) - 1
        forM_ [start .. end] $ \i -> unsafeWrite m i v
    return m

-- Builds the node at depth whose slots default to def.
build :: Int -> Word32 -> [Route] -> PNode
build depth def rs = PNode vec leafvec (reverse leavesRev) kids
  where
    (shallow, deep) = partition (\(Route _ _ l _) -> l <= depth + stride) rs
    defs = paint stride (\h o -> chunk h o depth) def depth shallow
    groups = M.fromListWith (++) [(chunk h o depth, [r]) | r@(Route h o _ _) <- deep]
    vec = M.foldlWithKey' (\v c _ -> setBit v c) 0 groups :: Word64
    kids = [build (depth + stride) (unsafeAt defs c) g | (c, g) <- M.toAscList groups]
    -- A leaf is stored only where a run of equal values starts.
    (leafvec, leavesRev, _) = L.foldl' step (0, [], Nothing) [0 .. 63]
    step acc@(lv, ls, prev) c
        | testBit vec c = acc
        | Just v == prev = acc
        | otherwise = (setBit lv c, v : ls, Just v)
      where
        v = unsafeAt defs c

-- Lays the nodes out so that the children of a node are contiguous.
layout
    :: UArray Int Word32
    -> [(Int, PNode)]
    -> Int
    -> Int
    -> Array Int a
    -> ST s (Poptrie k a)
layout dirDefs tops nNodes nLeaves vals = do
    dirA <- newW32 dirSize
    nodesA <- newW64 (3 * nNodes)
    leavesA <- newW32 nLeaves
    forM_ [0 .. dirSize - 1] $ \i ->
        unsafeWrite dirA i (leafFlag .|. unsafeAt dirDefs i)
    nextN <- newSTRef (length tops)
    nextL <- newSTRef 0
    let place s (PNode vec lv ls ks) = do
            b1 <- readSTRef nextN
            writeSTRef nextN (b1 + length ks)
            b0 <- readSTRef nextL
            writeSTRef nextL (b0 + length ls)
            zipWithM_ (unsafeWrite leavesA) [b0 ..] ls
            unsafeWrite nodesA (3 * s) vec
            unsafeWrite nodesA (3 * s + 1) lv
            unsafeWrite
                nodesA
                (3 * s + 2)
                (fromIntegral b0 .|. (fromIntegral b1 `unsafeShiftL` 32))
            zipWithM_ place [b1 ..] ks
    forM_ (zip [0 ..] tops) $ \(s, (i, n)) -> do
        unsafeWrite dirA i (fromIntegral s)
        place s n
    Poptrie
        <$> unsafeFreeze dirA
        <*> unsafeFreeze nodesA
        <*> unsafeFreeze leavesA
        <*> pure vals
  where
    dirSize = 1 `unsafeShiftL` dpBits

newW32 :: Int -> ST s (STUArray s Int Word32)
newW32 n = newArray (0, n - 1) 0

newW64 :: Int -> ST s (STUArray s Int Word64)
newW64 n = newArray (0, n - 1) 0
