{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RecordWildCards #-}
{-# OPTIONS_HADDOCK hide #-}

-- | The current implementation of "Data.IP.FIB",
--   <https://doi.org/10.1145/2378956.2378961 DXR>: the layout, the C search,
--   construction, updates and compaction.  Exposed only for the tests;
--   not a stable API.
module Data.IP.FIB.DXR where

import Control.Monad (filterM, forM_, when, zipWithM_)
import Control.Monad.ST (ST, runST)
import Control.Monad.ST.Unsafe (unsafeIOToST)
import Data.Array (Array, listArray, (!))
import Data.Array.Base (
    STUArray (..),
    UArray (..),
    numElements,
    unsafeAt,
    unsafeFreezeSTUArray,
    unsafeRead,
    unsafeThawSTUArray,
    unsafeWrite,
 )
import qualified Data.Array.Base as A
import Data.Array.ST (STArray, newArray)
import Data.Array.Unsafe (unsafeFreeze, unsafeThaw)
import Data.Bits
import Data.IORef (IORef, atomicModifyIORef', atomicWriteIORef, newIORef)
import Data.STRef (STRef, newSTRef, readSTRef, writeSTRef)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Word
import Prelude hiding (lookup)

import Data.IP.Addr
import Data.IP.FIB.DXR.Key
import Data.IP.FIB.DXR.Prim
import Data.IP.Op (makeAddrRange)
import Data.IP.Range
import Data.IP.RIB (RIB)
import Data.IP.RouteTable.Internal (Routable)
import qualified Data.IP.RouteTable.Internal as RT

----------------------------------------------------------------

-- | Addresses that a t'FIB' can be keyed by: t'IPv4' and t'IPv6'.
class KeyBits k => FIBKey k

instance FIBKey IPv4
instance FIBKey IPv6

-- The conversions between addresses and keys, apart from 'FIBKey' so
-- that they stay out of the documentation.
class Routable k => KeyBits k where
    -- The key as 128 bits, left-aligned.
    keyHi :: k -> Word64
    keyLo :: k -> Word64

    -- The address of the 128 bits.
    fromKey :: Word64 -> Word64 -> k

instance KeyBits IPv4 where
    keyHi (IP4 w) = fromIntegral w `unsafeShiftL` 32
    keyLo _ = 0
    fromKey h _ = IP4 (fromIntegral (h `unsafeShiftR` 32))
    {-# INLINE keyHi #-}
    {-# INLINE keyLo #-}

instance KeyBits IPv6 where
    keyHi (IP6W h _) = h
    keyLo (IP6W _ l) = l
    fromKey = IP6W
    {-# INLINE keyHi #-}
    {-# INLINE keyLo #-}

-- An entry (of the direct table or a second-level table) is a Word32:
--
-- * 1 << 31 | value: a leaf.
-- * f << 28 | (n - 1) << 21 | base: n ranges of format f (0 to 3).
-- * 4 << 28 | block: a second-level table of secondLevelBits bits.
-- * 5 << 28 | i: the ranges described by dxLargeChunks ! i.
--
-- The ranges of a chunk are sorted starts with values, in one of four
-- formats: 16-bit starts and 16-bit values packed, 32-bit and 32-bit
-- packed, 64-bit starts, or 128-bit starts.

-- | A routing table for fast lookups, keyed by @k@, t'IPv4' or t'IPv6'.
data FIB k a = FIB
    { dxDirectTable :: UArray Int Word32
    -- ^ Entries for the top 'directTableBits' bits
    , dxSecondLevelTables :: UArray Int Word32
    -- ^ Second-level tables, 2 ^ 'secondLevelBits' entries each
    , dxLargeChunks :: UArray Int Word64
    -- ^ Chunks whose ranges do not fit in an entry: @f << 61 | n << 32 | base@
    , dxRangeTable16 :: UArray Int Word32
    -- ^ @start << 16 | value@
    , dxRangeTable32 :: UArray Int Word64
    -- ^ @start << 32 | value@
    , dxRangeTable64Starts :: UArray Int Word64
    , dxRangeTable64Values :: UArray Int Word32
    , dxRangeTable128Starts :: UArray Int Word64
    -- ^ Two words per start
    , dxRangeTable128Values :: UArray Int Word32
    , dxUsed :: Used
    -- ^ The used part of the arrays; the rest is room for appending
    , dxTip :: IORef Used
    -- ^ The used part of the newest t'FIB' sharing the arrays: only it may
    --   append to them, since the others do not look beyond theirs
    , dxValues :: Array Int a
    -- ^ Distinct values, as many as dxValueIndices; the rest is room for
    --   appending
    , dxValuesTip :: IORef Int
    -- ^ The number of values of the newest t'FIB' sharing dxValues
    , dxValueIndices :: M.Map a Word32
    -- ^ Value to its index + 1
    , dxLiveSize :: Int
    -- ^ The size of the arrays at the last build or compaction
    , dxLiveValues :: Int
    -- ^ Values at the last build or compaction
    , dxThreshold :: Int
    -- ^ Chunks with more ranges get a second-level table
    }

-- | Used entries of the arrays: ranges of each format, big entries and
--   second-level entries.
data Used = Used
    { usedRangeTable16 :: Int
    , usedRangeTable32 :: Int
    , usedRangeTable64 :: Int
    , usedRangeTable128 :: Int
    , usedLargeChunks :: Int
    , usedSecondLevelTables :: Int
    }
    deriving (Eq, Show)

total :: Used -> Int
total (Used a b c d e f) = a + b + c + d + e + f

directTableBits :: Int
directTableBits = 16

secondLevelBits :: Int
secondLevelBits = 8

-- | The default threshold for second-level tables.
defaultThreshold :: Int
defaultThreshold = 128

leafFlag :: Word32
leafFlag = 0x80000000

-- Entries can index 2 ^ 28 blocks or big entries, 2 ^ 21 ranges inline,
-- and 2 ^ 32 ranges from big entries.
tooLarge :: a
tooLarge = error "Data.IP.FIB: the table is too large"

----------------------------------------------------------------
-- Lookup

-- | Longest-prefix match: the value of the most specific route that
--   contains the address.
lookup :: FIBKey k => k -> FIB k a -> Maybe a
lookup k d
    | e .&. leafFlag /= 0 = value (e .&. complement leafFlag)
    | otherwise =
        value $
            searchBelow
                (dxSecondLevelTables d)
                (dxLargeChunks d)
                (dxRangeTable16 d)
                (dxRangeTable32 d)
                (dxRangeTable64Starts d)
                (dxRangeTable64Values d)
                (dxRangeTable128Starts d)
                (dxRangeTable128Values d)
                e
                hi
                (keyLo k)
  where
    hi = keyHi k
    e = unsafeAt (dxDirectTable d) (fromIntegral (hi `unsafeShiftR` (64 - directTableBits)))
    value 0 = Nothing
    value i = Just (unsafeAt (dxValues d) (fromIntegral i - 1))
{-# INLINE lookup #-}

----------------------------------------------------------------
-- Ranges

-- Prefixes as (first, last, value index), in the order of 'RT.toList' (by
-- address, outer first), to the points where the value changes.
changePoints :: [(Key, Key, Word32)] -> [(Key, Word32)]
changePoints = go [(maxKey, 0)] [(Key 0 0, 0)]
  where
    go st acc [] = reverse (popAll st acc)
    go st acc rs@((s, e, v) : rest) = case st of
        (t, _) : st'@((_, w) : _) | t < s -> go st' (emit (succKey t) w acc) rs
        _ -> go ((e, v) : st) (emit s v acc) rest
    -- Nothing follows a prefix that ends the address space.
    popAll ((t, _) : st@((_, w) : _)) acc
        | t == maxKey = popAll st acc
        | otherwise = popAll st (emit (succKey t) w acc)
    popAll _ acc = acc
    -- Points come in order: the last value at a point wins, and a point
    -- with the value before it is dropped.
    emit p v acc = case acc of
        (q, _) : rest | q == p -> push rest
        _ -> push acc
      where
        push a@((_, w) : _) | w == v = a
        push a = (p, v) : a

-- | A chunk: one value, or the ranges from its start.
data Chunk = Leaf Word32 | Ranges [(Key, Word32)]

-- The n chunks of sh bits from lo0, with the value cur before them.
chunksIn :: Key -> Int -> Int -> Word32 -> [(Key, Word32)] -> [Chunk]
chunksIn lo0 sh n = go 0
  where
    go c cur pts
        | c == n = []
        | otherwise =
            let lo = orKey lo0 (shiftLKey (Key 0 (fromIntegral c)) sh)
                hi = setLow lo sh
                (here, rest) = span ((<= hi) . fst) pts
                (atStart, inner) = span ((== lo) . fst) here
                cur' = if null atStart then cur else snd (last atStart)
             in if null inner
                    then Leaf cur' : go (c + 1) cur' rest
                    else Ranges ((lo, cur') : inner) : go (c + 1) (snd (last inner)) rest

-- The narrowest format for the ranges of a chunk at depth dep.
formatOf :: Int -> Int -> [(Key, Word32)] -> Int
formatOf dep nvals rs
    | aligned 16 && nvals < 0x10000 = 0
    | aligned 32 = 1
    | aligned 64 = 2
    | otherwise = 3
  where
    aligned w = all (\(p, _) -> lowZero p (128 - dep - w)) rs

----------------------------------------------------------------
-- Construction

-- The arrays being built, which grow when full, and their used parts.
data Building s = Building
    { buildingUsed :: STRef s Used
    , buildingRangeTable16 :: STRef s (STUArray s Int Word32)
    , buildingRangeTable32 :: STRef s (STUArray s Int Word64)
    , buildingRangeTable64Starts :: STRef s (STUArray s Int Word64)
    , buildingRangeTable64Values :: STRef s (STUArray s Int Word32)
    , buildingRangeTable128Starts :: STRef s (STUArray s Int Word64)
    , buildingRangeTable128Values :: STRef s (STUArray s Int Word32)
    , buildingLargeChunks :: STRef s (STUArray s Int Word64)
    , buildingSecondLevelTables :: STRef s (STUArray s Int Word32)
    }

-- Empty arrays.
newBuilding :: ST s (Building s)
newBuilding = do
    buildingUsed <- newSTRef (Used 0 0 0 0 0 0)
    buildingRangeTable16 <- newU 4 1024 >>= newSTRef
    buildingRangeTable32 <- newU 8 1024 >>= newSTRef
    buildingRangeTable64Starts <- newU 8 1024 >>= newSTRef
    buildingRangeTable64Values <- newU 4 1024 >>= newSTRef
    buildingRangeTable128Starts <- newU 8 1024 >>= newSTRef
    buildingRangeTable128Values <- newU 4 1024 >>= newSTRef
    buildingLargeChunks <- newU 8 1024 >>= newSTRef
    buildingSecondLevelTables <- newU 4 1024 >>= newSTRef
    return Building{..}

-- The arrays of d to append to: themselves when owned, otherwise copies
-- with room.
buildingFrom :: Bool -> FIB k a -> ST s (Building s)
buildingFrom owned d = do
    let arr sz a m
            | owned = unsafeThawSTUArray a
            | otherwise = grow sz a m (m + m `div` 2 + 64)
    buildingUsed <- newSTRef u
    buildingRangeTable16 <- arr 4 (dxRangeTable16 d) (usedRangeTable16 u) >>= newSTRef
    buildingRangeTable32 <- arr 8 (dxRangeTable32 d) (usedRangeTable32 u) >>= newSTRef
    buildingRangeTable64Starts <- arr 8 (dxRangeTable64Starts d) (usedRangeTable64 u) >>= newSTRef
    buildingRangeTable64Values <- arr 4 (dxRangeTable64Values d) (usedRangeTable64 u) >>= newSTRef
    buildingRangeTable128Starts <- arr 8 (dxRangeTable128Starts d) (2 * usedRangeTable128 u) >>= newSTRef
    buildingRangeTable128Values <- arr 4 (dxRangeTable128Values d) (usedRangeTable128 u) >>= newSTRef
    buildingLargeChunks <- arr 8 (dxLargeChunks d) (usedLargeChunks u) >>= newSTRef
    buildingSecondLevelTables <- arr 4 (dxSecondLevelTables d) (usedSecondLevelTables u) >>= newSTRef
    return Building{..}
  where
    u = dxUsed d

-- The array of ref with room for n elements of sz bytes.
room :: Int -> STRef s (STUArray s Int e) -> Int -> ST s (STUArray s Int e)
room sz ref n = do
    a@(STUArray _ _ cap _) <- readSTRef ref
    if n <= cap
        then return a
        else do
            a' <- growM sz a cap (n + n `div` 2 + 64)
            writeSTRef ref a'
            return a'

-- The array of ref, frozen; shrunk to n elements of sz bytes if exact.
frozen :: Bool -> Int -> STRef s (STUArray s Int e) -> Int -> ST s (UArray Int e)
frozen exact sz ref n = do
    a <- readSTRef ref
    a' <- if exact then shrinkM sz a n else return a
    unsafeFreezeSTUArray a'

-- Reserves a second-level table, returning its offset.
reserveTable :: Building s -> ST s Int
reserveTable b = do
    u <- readSTRef (buildingUsed b)
    let off = usedSecondLevelTables u
    when (off `shiftR` secondLevelBits >= bit 28) tooLarge
    _ <- room 4 (buildingSecondLevelTables b) (off + bit secondLevelBits)
    writeSTRef (buildingUsed b) u{usedSecondLevelTables = off + bit secondLevelBits}
    return off

-- Writes an entry of a second-level table; the array may have grown.
writeSecondLevel :: Building s -> Int -> Word32 -> ST s ()
writeSecondLevel b i e = do
    a <- readSTRef (buildingSecondLevelTables b)
    unsafeWrite a i e

-- The entry of a chunk at depth dep: a leaf, its ranges, or a
-- second-level table when it has more than th ranges.
entry :: Building s -> Int -> Int -> Int -> Chunk -> ST s Word32
entry _ _ _ _ (Leaf v) = return (leafFlag .|. v)
entry b th nvals dep (Ranges rs@((lo, cur) : rest))
    | n > th && dep + secondLevelBits <= 56 = do
        off <- reserveTable b
        let subs = chunksIn lo (128 - dep - secondLevelBits) (bit secondLevelBits) cur rest
        forM_ (zip [0 ..] subs) $ \(j, c) ->
            entry b th nvals (dep + secondLevelBits) c >>= writeSecondLevel b (off + j)
        return (4 `shiftL` 28 .|. fromIntegral (off `shiftR` secondLevelBits))
    | otherwise = do
        u <- readSTRef (buildingUsed b)
        let base = case f of
                0 -> usedRangeTable16 u
                1 -> usedRangeTable32 u
                2 -> usedRangeTable64 u
                _ -> usedRangeTable128 u
            end = base + n
            at = zip [base ..] rs
        case f of
            0 -> do
                a <- room 4 (buildingRangeTable16 b) end
                forM_ at $ \(i, (p, v)) -> unsafeWrite a i (fromIntegral (start 16 p) `shiftL` 16 .|. v)
                writeSTRef (buildingUsed b) u{usedRangeTable16 = end}
            1 -> do
                a <- room 8 (buildingRangeTable32 b) end
                forM_ at $ \(i, (p, v)) -> unsafeWrite a i (start 32 p `shiftL` 32 .|. fromIntegral v)
                writeSTRef (buildingUsed b) u{usedRangeTable32 = end}
            2 -> do
                ss <- room 8 (buildingRangeTable64Starts b) end
                vs <- room 4 (buildingRangeTable64Values b) end
                forM_ at $ \(i, (p, v)) -> unsafeWrite ss i (start 64 p) >> unsafeWrite vs i v
                writeSTRef (buildingUsed b) u{usedRangeTable64 = end}
            _ -> do
                ss <- room 8 (buildingRangeTable128Starts b) (2 * end)
                vs <- room 4 (buildingRangeTable128Values b) end
                forM_ at $ \(i, (Key h l, v)) -> do
                    unsafeWrite ss (2 * i) h
                    unsafeWrite ss (2 * i + 1) l
                    unsafeWrite vs i v
                writeSTRef (buildingUsed b) u{usedRangeTable128 = end}
        if n <= 128 && base < bit 21
            then return (fromIntegral f `shiftL` 28 .|. fromIntegral (n - 1) `shiftL` 21 .|. fromIntegral base)
            else
                if fromIntegral end > (bit 32 :: Word64)
                    then tooLarge
                    else largeChunk b (fromIntegral f `shiftL` 61 .|. fromIntegral n `shiftL` 32 .|. fromIntegral base)
  where
    n = length rs
    f = formatOf dep nvals rs
    sh = 128 - dep
    start w p = bitsAt p (sh - w) w
entry _ _ _ _ (Ranges []) = error "Data.IP.FIB.entry"

largeChunk :: Building s -> Word64 -> ST s Word32
largeChunk b w = do
    u <- readSTRef (buildingUsed b)
    let i = usedLargeChunks u
    when (i >= bit 28) tooLarge
    a <- room 8 (buildingLargeChunks b) (i + 1)
    unsafeWrite a i w
    writeSTRef (buildingUsed b) u{usedLargeChunks = i + 1}
    return (5 `shiftL` 28 .|. fromIntegral i)

-- | Building a t'FIB' from a list.
fromList :: (FIBKey k, Ord a) => [(AddrRange k, a)] -> FIB k a
fromList = fromRIB . RT.fromList

-- | Building a t'FIB' from a t'RIB'.
--   'Ord' is used to share equal values.
fromRIB :: (FIBKey k, Ord a) => RIB k a -> FIB k a
fromRIB = fromRIBWith defaultThreshold

-- | 'fromRIB' with the given threshold for second-level tables.
fromRIBWith :: (FIBKey k, Ord a) => Int -> RIB k a -> FIB k a
fromRIBWith th rt
    | fromIntegral nvals >= (fromIntegral leafFlag :: Word64) = tooLarge
    | otherwise = runST $ do
        b <- newBuilding
        dir <- newU 4 (bit directTableBits)
        forM_ (zip [0 ..] cs) $ \(c, ch) -> entry b th nvals directTableBits ch >>= unsafeWrite dir c
        dxUsed <- readSTRef (buildingUsed b)
        let u = dxUsed
        dxDirectTable <- unsafeFreezeSTUArray dir
        dxRangeTable16 <- frozen True 4 (buildingRangeTable16 b) (usedRangeTable16 u)
        dxRangeTable32 <- frozen True 8 (buildingRangeTable32 b) (usedRangeTable32 u)
        dxRangeTable64Starts <- frozen True 8 (buildingRangeTable64Starts b) (usedRangeTable64 u)
        dxRangeTable64Values <- frozen True 4 (buildingRangeTable64Values b) (usedRangeTable64 u)
        dxRangeTable128Starts <- frozen True 8 (buildingRangeTable128Starts b) (2 * usedRangeTable128 u)
        dxRangeTable128Values <- frozen True 4 (buildingRangeTable128Values b) (usedRangeTable128 u)
        dxLargeChunks <- frozen True 8 (buildingLargeChunks b) (usedLargeChunks u)
        dxSecondLevelTables <- frozen True 4 (buildingSecondLevelTables b) (usedSecondLevelTables u)
        dxTip <- unsafeIOToST (newIORef u)
        dxValuesTip <- unsafeIOToST (newIORef nvals)
        let dxValues = listArray (0, nvals - 1) vs
            dxValueIndices = ids
            dxLiveSize = total u
            dxLiveValues = nvals
            dxThreshold = th
        return FIB{..}
  where
    ents = RT.toList rt
    vs = S.toAscList (S.fromList (map snd ents))
    nvals = length vs
    ids = M.fromDistinctAscList (zip vs [1 ..])
    routes = [(start, setLow start (128 - mlen r), ids M.! v) | (r, v) <- ents, let start = keyOf (addr r)]
    cs = chunksIn (Key 0 0) (128 - directTableBits) (bit directTableBits) 0 (changePoints routes)

keyOf :: FIBKey k => k -> Key
keyOf a = Key (keyHi a) (keyLo a)

----------------------------------------------------------------
-- Updates

-- | A low-level update, on which t'Data.IP.FIB.WithRIB' is built.  Use
--   'Data.IP.FIB.insert', 'Data.IP.FIB.delete' and
--   'Data.IP.FIB.applyChanges' instead, unless you keep the t'RIB' yourself.
--
--   Given the t'RIB' after a change, every prefix that the change touched,
--   and the t'FIB' of the t'RIB' before it, this rebuilds the parts of the
--   t'FIB' that the prefixes cover, all in one new version.  Nothing checks
--   these: a prefix left out, or another t'RIB', silently gives a wrong
--   t'FIB'.  The type of this function may change with the implementation.
--
--   Older versions stay valid, sharing the arrays with the new one.
--   Updating the newest version appends to the shared arrays in place;
--   updating an older one copies them.  Each call also copies the direct
--   table, and the values when new ones appear, so a batch of changes is
--   cheaper in one call than in many.
--
--   Updates leave unused entries and values behind.  When they outgrow the
--   live ones by about a million entries, or the unused values pile up, an
--   update first copies only the live part of the t'FIB'.  This takes
--   about 15 ms for a million IPv4 routes, once in some 30,000 changed
--   routes, and about 6 ms for 270,000 IPv6 routes, once in some 2,500.
update :: (FIBKey k, Ord a) => RIB k a -> [AddrRange k] -> FIB k a -> FIB k a
update rt ps d0 = runST $ do
    -- Appends in place when d is the newest version; the others copy.
    owned <- unsafeIOToST $ atomicModifyIORef' (dxTip d) $ \cur ->
        if cur == old then (claimed, True) else (cur, False)
    b <- buildingFrom owned d
    dir <- grow 4 (dxDirectTable d) (bit directTableBits) (bit directTableBits)
    forM_ cps $ \(c, qs) ->
        go b directTableBits (unsafeAt (dxDirectTable d) c) (shiftLKey (Key 0 (fromIntegral c)) sh0) qs >>= unsafeWrite dir c
    dxUsed <- readSTRef (buildingUsed b)
    let u = dxUsed
    dxDirectTable <- unsafeFreezeSTUArray dir
    dxRangeTable16 <- frozen False 4 (buildingRangeTable16 b) (usedRangeTable16 u)
    dxRangeTable32 <- frozen False 8 (buildingRangeTable32 b) (usedRangeTable32 u)
    dxRangeTable64Starts <- frozen False 8 (buildingRangeTable64Starts b) (usedRangeTable64 u)
    dxRangeTable64Values <- frozen False 4 (buildingRangeTable64Values b) (usedRangeTable64 u)
    dxRangeTable128Starts <- frozen False 8 (buildingRangeTable128Starts b) (2 * usedRangeTable128 u)
    dxRangeTable128Values <- frozen False 4 (buildingRangeTable128Values b) (usedRangeTable128 u)
    dxLargeChunks <- frozen False 8 (buildingLargeChunks b) (usedLargeChunks u)
    dxSecondLevelTables <- frozen False 4 (buildingSecondLevelTables b) (usedSecondLevelTables u)
    dxTip <-
        if owned
            then unsafeIOToST (atomicWriteIORef (dxTip d) u) >> return (dxTip d)
            else unsafeIOToST (newIORef u)
    let FIB{dxValues, dxValuesTip, dxValueIndices, dxLiveSize, dxLiveValues, dxThreshold} = d
    return FIB{..}
  where
    old = dxUsed d
    -- No version has this, so others copy while d is being updated.
    claimed = Used (-1) 0 0 0 0 0
    d1 = if needCompact d0 then compact d0 else d0
    d = intern d1
    -- Values of the changed prefixes may be new; the others are known.
    intern x = case [v | p <- ps, Just v <- [RT.lookup p rt], M.notMember v (dxValueIndices x)] of
        [] -> x
        new ->
            let new' = S.toList (S.fromList new)
                n = M.size (dxValueIndices x)
                n' = n + length new'
                -- Lazy: claims the values only when they fit.
                ~(vs, vtip) = appendValues x n new'
             in if fromIntegral n' >= (fromIntegral leafFlag :: Word64)
                    then tooLarge
                    else
                        x
                            { dxValueIndices = M.union (dxValueIndices x) (M.fromDistinctAscList (zip new' [fromIntegral n + 1 ..]))
                            , dxValues = vs
                            , dxValuesTip = vtip
                            }
    th = dxThreshold d
    ids = dxValueIndices d
    nvals = M.size ids
    sh0 = 128 - directTableBits
    -- Each prefix as its first key, last key and length.
    span' q = let k = keyOf (addr q) in (k, setLow k (128 - mlen q), mlen q)
    -- The chunks of the direct table, each with the prefixes in it.
    cps =
        M.toAscList $
            M.fromListWith
                (++)
                [ (c, [q])
                | q <- map span' ps
                , let (s, e, _) = q
                , c <- [fromIntegral (bitsAt s sh0 directTableBits) .. fromIntegral (bitsAt e sh0 directTableBits)]
                ]
    -- Descends into a second-level table while every prefix fits in one of
    -- its subchunks, copying the table; otherwise rebuilds the chunk.
    go b dep en lo qs
        | en `shiftR` 28 == 4 && all (\(_, _, m) -> m >= dep + secondLevelBits) qs = do
            let off0 = fromIntegral (en .&. 0x0fffffff) `shiftL` secondLevelBits
                shd = 128 - dep - secondLevelBits
                sub (s, _, _) = fromIntegral (bitsAt s shd secondLevelBits) :: Int
                groups = M.fromListWith (++) [(sub q, [q]) | q <- qs]
            off <- reserveTable b
            forM_ [0 .. bit secondLevelBits - 1] $ \j -> do
                let en0 = unsafeAt (dxSecondLevelTables d) (off0 + j)
                en' <- case M.lookup j groups of
                    Nothing -> return en0
                    Just gs -> go b (dep + secondLevelBits) en0 (orKey lo (shiftLKey (Key 0 (fromIntegral j)) shd)) gs
                writeSecondLevel b (off + j) en'
            return (4 `shiftL` 28 .|. fromIntegral (off `shiftR` secondLevelBits))
        | otherwise = entry b th nvals dep (rebuild dep lo)
    -- The chunk of dep bits at lo, from the table.
    rebuild dep lo =
        let q = case lo of Key h l -> makeAddrRange (fromKey h l) dep
            sh = 128 - dep
            cover = [(lo, setLow lo sh, ids M.! v) | Just v <- [RT.lookup q rt]]
            ins =
                [ (k, setLow k (128 - mlen r), ids M.! v)
                | (r, v) <- RT.within q rt
                , mlen r > dep
                , let k = keyOf (addr r)
                ]
            pts = dropWhile ((< lo) . fst) (changePoints (cover ++ ins))
            pts' = case pts of
                (x, _) : _ | x == lo -> pts
                _ -> (lo, 0) : pts
         in case chunksIn lo sh 1 0 pts' of
                [c] -> c
                _ -> error "Data.IP.FIB.rebuild"

-- Appends values after the n of d, in place when d is the newest version
-- and they fit, like commit; otherwise copies them with room.
appendValues :: FIB k a -> Int -> [a] -> (Array Int a, IORef Int)
appendValues d n new = runST $ do
    let old = dxValues d
        n' = n + length new
        cap = numElements old
    owned <- unsafeIOToST $ atomicModifyIORef' (dxValuesTip d) $ \cur ->
        if cur == n && n' <= cap then (n', True) else (cur, False)
    if owned
        then do
            ma <- thawV old
            zipWithM_ (A.unsafeWrite ma) [n ..] new
            vs <- unsafeFreeze ma
            return (vs, dxValuesTip d)
        else do
            let cap' = n' + n' `div` 2 + 64
            ma <- newV cap'
            forM_ [0 .. n - 1] $ \i -> A.unsafeWrite ma i (unsafeAt old i)
            zipWithM_ (A.unsafeWrite ma) [n ..] new
            vs <- unsafeFreeze ma
            tip <- unsafeIOToST (newIORef n')
            return (vs, tip)

thawV :: Array Int a -> ST s (STArray s Int a)
thawV = unsafeThaw

newV :: Int -> ST s (STArray s Int a)
newV n = newArray (0, n - 1) (error "Data.IP.FIB: no value")

----------------------------------------------------------------
-- Compaction

-- Compacts when garbage outgrows live data and a fixed allowance of
-- about a million entries, so that small tables do not compact often.
needCompact :: FIB k a -> Bool
needCompact d =
    total (dxUsed d) > 2 * dxLiveSize d + bit 20
        || M.size (dxValueIndices d) > 2 * dxLiveValues d + 1024
        || usedLargeChunks (dxUsed d) >= bit 27
        || usedSecondLevelTables (dxUsed d) `shiftR` secondLevelBits >= bit 27

-- | Copies only the entries reachable from the direct table, and drops
--   unused values.  Value indices keep their order, so the 16-bit format
--   still fits.
compact :: Ord a => FIB k a -> FIB k a
compact d@FIB{dxThreshold} = runST $ do
    let nvals = M.size (dxValueIndices d)
    -- Marks the used values, then numbers them in order.
    marks <- newWord32s nvals
    forM_ [0 .. bit directTableBits - 1] $ \i -> walk d (\v -> when (v /= 0) (unsafeWrite marks (fromIntegral v) 1)) (unsafeAt (dxDirectTable d) i)
    let number i c
            | i > nvals = return c
            | otherwise = do
                m <- unsafeRead marks i
                if m == 0 then number (i + 1) c else unsafeWrite marks i (c + 1) >> number (i + 1) (c + 1)
    nvals' <- fromIntegral <$> number 1 0
    let renum v = if v == 0 then return 0 else unsafeRead marks (fromIntegral v)
    m16 <- newU 4 (usedRangeTable16 old)
    m32 <- newU 8 (usedRangeTable32 old)
    ms64 <- newU 8 (usedRangeTable64 old)
    mv64 <- newU 4 (usedRangeTable64 old)
    ms128 <- newU 8 (2 * usedRangeTable128 old)
    mv128 <- newU 4 (usedRangeTable128 old)
    mBig <- newU 8 (usedLargeChunks old)
    mL2 <- newU 4 (usedSecondLevelTables old)
    cnt <- newInts 5
    let c = unsafeRead cnt
        bump i k = do
            x <- unsafeRead cnt i
            unsafeWrite cnt i (x + k)
            return x
        bigE w = do
            j <- bump 4 1
            unsafeWrite mBig j w
            return (5 `shiftL` 28 .|. fromIntegral j)
        ranges f n base = do
            nb <- bump f n
            forM_ [0 .. n - 1] $ \i -> case f of
                0 -> do
                    let r = unsafeAt (dxRangeTable16 d) (base + i)
                    v <- renum (r .&. 0xffff)
                    unsafeWrite m16 (nb + i) (r .&. 0xffff0000 .|. v)
                1 -> do
                    let r = unsafeAt (dxRangeTable32 d) (base + i)
                    v <- renum (fromIntegral r :: Word32)
                    unsafeWrite m32 (nb + i) (r .&. 0xffffffff00000000 .|. fromIntegral v)
                2 -> do
                    unsafeWrite ms64 (nb + i) (unsafeAt (dxRangeTable64Starts d) (base + i))
                    renum (unsafeAt (dxRangeTable64Values d) (base + i)) >>= unsafeWrite mv64 (nb + i)
                _ -> do
                    unsafeWrite ms128 (2 * (nb + i)) (unsafeAt (dxRangeTable128Starts d) (2 * (base + i)))
                    unsafeWrite ms128 (2 * (nb + i) + 1) (unsafeAt (dxRangeTable128Starts d) (2 * (base + i) + 1))
                    renum (unsafeAt (dxRangeTable128Values d) (base + i)) >>= unsafeWrite mv128 (nb + i)
            if n <= 128 && nb < bit 21
                then return (fromIntegral f `shiftL` 28 .|. fromIntegral (n - 1) `shiftL` 21 .|. fromIntegral nb)
                else bigE (fromIntegral f `shiftL` 61 .|. fromIntegral n `shiftL` 32 .|. fromIntegral nb)
        cp e = case decode d e of
            DLeaf v -> (leafFlag .|.) <$> renum v
            DRanges f n base -> ranges f n base
            DTable off -> do
                noff <- bump 5 (bit secondLevelBits)
                forM_ [0 .. bit secondLevelBits - 1] $ \j ->
                    cp (unsafeAt (dxSecondLevelTables d) (off + j)) >>= unsafeWrite mL2 (noff + j)
                return (4 `shiftL` 28 .|. fromIntegral (noff `shiftR` secondLevelBits))
    mDir <- newU 4 (bit directTableBits)
    forM_ [0 .. bit directTableBits - 1] $ \i -> cp (unsafeAt (dxDirectTable d) i) >>= unsafeWrite mDir i
    dxUsed <- Used <$> c 0 <*> c 1 <*> c 2 <*> c 3 <*> c 4 <*> c 5
    dxTip <- unsafeIOToST (newIORef dxUsed)
    dxValuesTip <- unsafeIOToST (newIORef nvals')
    usedVals <- filterM (\i -> (/= 0) <$> unsafeRead marks i) [1 .. nvals]
    let vals = [dxValues d ! (i - 1) | i <- usedVals]
    dxDirectTable <- unsafeFreezeSTUArray mDir
    dxSecondLevelTables <- unsafeFreezeSTUArray mL2
    dxLargeChunks <- unsafeFreezeSTUArray mBig
    dxRangeTable16 <- unsafeFreezeSTUArray m16
    dxRangeTable32 <- unsafeFreezeSTUArray m32
    dxRangeTable64Starts <- unsafeFreezeSTUArray ms64
    dxRangeTable64Values <- unsafeFreezeSTUArray mv64
    dxRangeTable128Starts <- unsafeFreezeSTUArray ms128
    dxRangeTable128Values <- unsafeFreezeSTUArray mv128
    let dxValues = listArray (0, nvals' - 1) vals
        dxValueIndices = M.fromList (zip vals [1 ..])
        dxLiveSize = total dxUsed
        dxLiveValues = nvals'
    return FIB{..}
  where
    old = dxUsed d

-- | An entry, decoded.
data Decoded
    = DLeaf Word32
    | -- | Format, count and base.
      DRanges Int Int Int
    | -- | Offset in 'dxSecondLevelTables'.
      DTable Int

decode :: FIB k a -> Word32 -> Decoded
decode d e
    | e .&. leafFlag /= 0 = DLeaf (e .&. complement leafFlag)
    | kind == 4 = DTable (fromIntegral (e .&. 0x0fffffff) `shiftL` secondLevelBits)
    | kind == 5 =
        let b = unsafeAt (dxLargeChunks d) (fromIntegral (e .&. 0x0fffffff))
         in DRanges (fromIntegral (b `shiftR` 61)) (fromIntegral ((b `shiftR` 32) .&. 0x1fffffff)) (fromIntegral (b .&. 0xffffffff))
    | otherwise = DRanges kind (fromIntegral ((e `shiftR` 21) .&. 0x7f) + 1) (fromIntegral (e .&. 0x1fffff))
  where
    kind = fromIntegral (e `shiftR` 28) :: Int

-- Visits the value indices under an entry.
walk :: Monad m => FIB k a -> (Word32 -> m ()) -> Word32 -> m ()
walk d f e = case decode d e of
    DLeaf v -> f v
    DTable off -> forM_ [0 .. bit secondLevelBits - 1] $ \j -> walk d f (unsafeAt (dxSecondLevelTables d) (off + j))
    DRanges fmt n base -> forM_ [base .. base + n - 1] $ \i -> f (valueAt d fmt i)

-- The value index of the i-th range of a format.
valueAt :: FIB k a -> Int -> Int -> Word32
valueAt d fmt i = case fmt of
    0 -> unsafeAt (dxRangeTable16 d) i .&. 0xffff
    1 -> fromIntegral (unsafeAt (dxRangeTable32 d) i)
    2 -> unsafeAt (dxRangeTable64Values d) i
    _ -> unsafeAt (dxRangeTable128Values d) i

----------------------------------------------------------------
-- Arrays

-- Zeros from 0 to n.
newWord32s :: Int -> ST s (STUArray s Int Word32)
newWord32s n = newArray (0, n) 0

newInts :: Int -> ST s (STUArray s Int Int)
newInts n = newArray (0, n) 0
