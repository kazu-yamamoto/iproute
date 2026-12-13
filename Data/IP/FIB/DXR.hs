{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}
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
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Word
import GHC.Exts (ByteArray#, Int (..), copyByteArray#, newByteArray#, (*#))
import GHC.ST (ST (..))
import Prelude hiding (lookup)

import Data.IP.Addr
import Data.IP.Op (makeAddrRange)
import Data.IP.Range
import Data.IP.RIB (RIB)
import Data.IP.RouteTable.Internal (Routable)
import qualified Data.IP.RouteTable.Internal as RT

----------------------------------------------------------------

-- | Addresses that a t'FIB' can be keyed by: t'IPv4' and t'IPv6'.
class Routable k => FIBKey k where
    -- The key as 128 bits, left-aligned.
    keyHi :: k -> Word64
    keyLo :: k -> Word64

    -- The address of the 128 bits.
    fromKey :: Word64 -> Word64 -> k

instance FIBKey IPv4 where
    keyHi (IP4 w) = fromIntegral w `unsafeShiftL` 32
    keyLo _ = 0
    fromKey h _ = IP4 (fromIntegral (h `unsafeShiftR` 32))
    {-# INLINE keyHi #-}
    {-# INLINE keyLo #-}

instance FIBKey IPv6 where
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

-- The search below a direct table entry; see cbits/iproute_dxr.c.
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

-- | Longest-prefix match: the value of the most specific route that
--   contains the address.
lookup :: FIBKey k => k -> FIB k a -> Maybe a
lookup k d
    | e .&. leafFlag /= 0 = value (e .&. complement leafFlag)
    | otherwise = case (dxSecondLevelTables d, dxLargeChunks d, dxRangeTable16 d, dxRangeTable32 d) of
        (UArray _ _ _ l2, UArray _ _ _ big, UArray _ _ _ r16, UArray _ _ _ r32) ->
            case (dxRangeTable64Starts d, dxRangeTable64Values d, dxRangeTable128Starts d, dxRangeTable128Values d) of
                (UArray _ _ _ s64, UArray _ _ _ v64, UArray _ _ _ s128, UArray _ _ _ v128) ->
                    value (c_walk l2 big r16 r32 s64 v64 s128 v128 e hi (keyLo k))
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
changePoints :: [(Integer, Integer, Word32)] -> [(Integer, Word32)]
changePoints = normalize . go [(top, 0)] [(0, 0)]
  where
    top = bit 128 - 1
    go st acc [] = reverse (popAll st acc)
    go st acc rs@((s, e, v) : rest) = case st of
        (t, _) : st'@((_, w) : _) | t < s -> go st' ((t + 1, w) : acc) rs
        _ -> go ((e, v) : st) ((s, v) : acc) rest
    popAll ((t, _) : st@((_, w) : _)) acc = popAll st ((t + 1, w) : acc)
    popAll _ acc = acc
    -- The last value at a point wins; equal neighbours merge.
    normalize ps = dedup (map last (L.groupBy (\x y -> fst x == fst y) ps))
    dedup (x@(_, a) : y@(_, b) : r)
        | a == b = dedup (x : r)
        | otherwise = x : dedup (y : r)
    dedup r = r

-- | A chunk: one value, or the ranges from its start.
data Chunk = Leaf Word32 | Ranges [(Integer, Word32)]

-- The n chunks of sh bits from lo0, with the value cur before them.
chunksIn :: Integer -> Int -> Int -> Word32 -> [(Integer, Word32)] -> [Chunk]
chunksIn lo0 sh n = go 0
  where
    go c cur pts
        | c == n = []
        | otherwise =
            let lo = lo0 + toInteger c `shiftL` sh
                hi = lo + bit sh
                (here, rest) = span ((< hi) . fst) pts
                (atStart, inner) = span ((== lo) . fst) here
                cur' = if null atStart then cur else snd (last atStart)
             in if null inner
                    then Leaf cur' : go (c + 1) cur' rest
                    else Ranges ((lo, cur') : inner) : go (c + 1) (snd (last inner)) rest

-- The narrowest format for the ranges of a chunk at depth dep.
formatOf :: Int -> Int -> [(Integer, Word32)] -> Int
formatOf dep nvals rs
    | aligned 16 && nvals < 0x10000 = 0
    | aligned 32 = 1
    | aligned 64 = 2
    | otherwise = 3
  where
    aligned w = all (\(p, _) -> p .&. (bit (128 - dep - w) - 1) == 0) rs

----------------------------------------------------------------
-- Construction

-- New entries of the arrays, in reverse, after the used ones.
data B = B
    { bUsed :: Used
    , b16 :: [Word32]
    , b32 :: [Word64]
    , b64 :: [Word64]
    , bv64 :: [Word32]
    , b128 :: [Word64]
    , bv128 :: [Word32]
    , bBig :: [Word64]
    , bL2 :: [Word32]
    }

emptyB :: Used -> B
emptyB u = B u [] [] [] [] [] [] [] []

-- The entry of a chunk at depth dep: a leaf, its ranges, or a
-- second-level table when it has more than th ranges.
entry :: Int -> Int -> Int -> Chunk -> B -> (Word32, B)
entry _ _ _ (Leaf v) bd = (leafFlag .|. v, bd)
entry th nvals dep (Ranges rs@((lo, cur) : rest)) bd
    | n > th && dep + secondLevelBits <= 56 =
        let subs = chunksIn lo (128 - dep - secondLevelBits) (bit secondLevelBits) cur rest
            step (acc, x) c = let (e, x') = entry th nvals (dep + secondLevelBits) c x in (e : acc, x')
            (es, bd1) = L.foldl' step ([], bd) subs
            u = bUsed bd1
            blk = usedSecondLevelTables u `shiftR` secondLevelBits
         in if blk >= bit 28
                then tooLarge
                else
                    ( 4 `shiftL` 28 .|. fromIntegral blk
                    , bd1{bL2 = es ++ bL2 bd1, bUsed = u{usedSecondLevelTables = usedSecondLevelTables u + bit secondLevelBits}}
                    )
    | n <= 128 && base < bit 21 =
        (fromIntegral f `shiftL` 28 .|. fromIntegral (n - 1) `shiftL` 21 .|. fromIntegral base, bd')
    | toInteger (base + n) > bit 32 = tooLarge
    | otherwise = bigEntry (fromIntegral f `shiftL` 61 .|. fromIntegral n `shiftL` 32 .|. fromIntegral base) bd'
  where
    n = length rs
    f = formatOf dep nvals rs
    u0 = bUsed bd
    base = case f of
        0 -> usedRangeTable16 u0
        1 -> usedRangeTable32 u0
        2 -> usedRangeTable64 u0
        _ -> usedRangeTable128 u0
    sh = 128 - dep
    start w p = (p `shiftR` (sh - w)) .&. (bit w - 1)
    m64 = bit 64 - 1
    -- Lazy: not needed for a second-level table.
    ~bd' = case f of
        0 ->
            bd
                { bUsed = u0{usedRangeTable16 = base + n}
                , b16 = reverse [fromInteger (start 16 p) `shiftL` 16 .|. v | (p, v) <- rs] ++ b16 bd
                }
        1 ->
            bd
                { bUsed = u0{usedRangeTable32 = base + n}
                , b32 = reverse [fromInteger (start 32 p) `shiftL` 32 .|. fromIntegral v | (p, v) <- rs] ++ b32 bd
                }
        2 ->
            bd
                { bUsed = u0{usedRangeTable64 = base + n}
                , b64 = reverse [fromInteger (start 64 p) | (p, _) <- rs] ++ b64 bd
                , bv64 = reverse (map snd rs) ++ bv64 bd
                }
        _ ->
            bd
                { bUsed = u0{usedRangeTable128 = base + n}
                , b128 = reverse (concat [[fromInteger (p `shiftR` 64), fromInteger (p .&. m64)] | (p, _) <- rs]) ++ b128 bd
                , bv128 = reverse (map snd rs) ++ bv128 bd
                }
entry _ _ _ (Ranges []) _ = error "Data.IP.FIB.entry"

bigEntry :: Word64 -> B -> (Word32, B)
bigEntry w bd
    | i >= bit 28 = tooLarge
    | otherwise = (5 `shiftL` 28 .|. fromIntegral i, bd{bBig = w : bBig bd, bUsed = u{usedLargeChunks = i + 1}})
  where
    u = bUsed bd
    i = usedLargeChunks u

-- | Building a t'FIB' from a list.
fromList :: (FIBKey k, Ord a) => [(AddrRange k, a)] -> FIB k a
fromList = fromIPRTable . RT.fromList

-- | Building a t'FIB' from a t'RIB'.
--   'Ord' is used to share equal values.
fromIPRTable :: (FIBKey k, Ord a) => RIB k a -> FIB k a
fromIPRTable = fromIPRTableWith defaultThreshold

-- | 'fromIPRTable' with the given threshold for second-level tables.
fromIPRTableWith :: (FIBKey k, Ord a) => Int -> RIB k a -> FIB k a
fromIPRTableWith th rt
    | toInteger nvals >= toInteger leafFlag = tooLarge
    | otherwise = runST $ do
        tip <- unsafeIOToST (newIORef used)
        vtip <- unsafeIOToST (newIORef nvals)
        return
            FIB
                { dxDirectTable = fromRev (bit directTableBits) dirR
                , dxSecondLevelTables = fromRev (usedSecondLevelTables used) (bL2 bd)
                , dxLargeChunks = fromRev (usedLargeChunks used) (bBig bd)
                , dxRangeTable16 = fromRev (usedRangeTable16 used) (b16 bd)
                , dxRangeTable32 = fromRev (usedRangeTable32 used) (b32 bd)
                , dxRangeTable64Starts = fromRev (usedRangeTable64 used) (b64 bd)
                , dxRangeTable64Values = fromRev (usedRangeTable64 used) (bv64 bd)
                , dxRangeTable128Starts = fromRev (2 * usedRangeTable128 used) (b128 bd)
                , dxRangeTable128Values = fromRev (usedRangeTable128 used) (bv128 bd)
                , dxUsed = used
                , dxTip = tip
                , dxValues = listArray (0, nvals - 1) vs
                , dxValuesTip = vtip
                , dxValueIndices = ids
                , dxLiveSize = total used
                , dxLiveValues = nvals
                , dxThreshold = th
                }
  where
    ents = RT.toList rt
    vs = S.toAscList (S.fromList (map snd ents))
    nvals = length vs
    ids = M.fromDistinctAscList (zip vs [1 ..])
    routes = [(start, start + bit (128 - mlen r) - 1, ids M.! v) | (r, v) <- ents, let start = keyOf (addr r)]
    cs = chunksIn 0 (128 - directTableBits) (bit directTableBits) 0 (changePoints routes)
    step (acc, x) c = let (e, x') = entry th nvals directTableBits c x in (e : acc, x')
    (dirR, bd) = L.foldl' step ([], emptyB (Used 0 0 0 0 0 0)) cs
    used = bUsed bd

keyOf :: FIBKey k => k -> Integer
keyOf a = toInteger (keyHi a) `shiftL` 64 .|. toInteger (keyLo a)

-- An array of the n elements in reverse.
fromRev :: A.IArray UArray e => Int -> [e] -> UArray Int e
fromRev n xs = A.listArray (0, n - 1) (reverse xs)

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
update :: (FIBKey k, Ord a) => RIB k a -> [AddrRange k] -> FIB k a -> FIB k a
update rt ps d0 = commit d bd (zip (map fst cps) es)
  where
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
             in if toInteger n' >= toInteger leafFlag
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
    span' q = let k = keyOf (addr q) in (k, k + bit (128 - mlen q) - 1, mlen q)
    -- The chunks of the direct table, each with the prefixes in it.
    cps =
        M.toAscList $
            M.fromListWith
                (++)
                [ (c, [q])
                | q <- map span' ps
                , let (s, e, _) = q
                , c <- [fromInteger (s `shiftR` sh0) .. fromInteger (e `shiftR` sh0)]
                ]
    step (acc, x) (c, qs) =
        let (en, x') = go directTableBits (unsafeAt (dxDirectTable d) c) (toInteger c `shiftL` sh0) qs x
         in (en : acc, x')
    (esR, bd) = L.foldl' step ([], emptyB (dxUsed d)) cps
    es = reverse esR
    -- Descends into a second-level table while every prefix fits in one of
    -- its subchunks, copying the table; otherwise rebuilds the chunk.
    go dep en lo qs bd1
        | en `shiftR` 28 == 4 && all (\(_, _, m) -> m >= dep + secondLevelBits) qs =
            let off = fromIntegral (en .&. 0x0fffffff) `shiftL` secondLevelBits
                shd = 128 - dep - secondLevelBits
                sub (s, _, _) = fromInteger ((s `shiftR` shd) .&. (bit secondLevelBits - 1)) :: Int
                groups = M.fromListWith (++) [(sub q, [q]) | q <- qs]
                child (acc, x) (i, gs) =
                    let (en', x') = go (dep + secondLevelBits) (unsafeAt (dxSecondLevelTables d) (off + i)) (lo + toInteger i `shiftL` shd) gs x
                     in (M.insert i en' acc, x')
                (subs, bd2) = L.foldl' child (M.empty, bd1) (M.toAscList groups)
                blk = [M.findWithDefault (unsafeAt (dxSecondLevelTables d) (off + j)) j subs | j <- [0 .. bit secondLevelBits - 1]]
                u = bUsed bd2
                nblk = usedSecondLevelTables u `shiftR` secondLevelBits
             in if nblk >= bit 28
                    then tooLarge
                    else
                        ( 4 `shiftL` 28 .|. fromIntegral nblk
                        , bd2{bL2 = reverse blk ++ bL2 bd2, bUsed = u{usedSecondLevelTables = usedSecondLevelTables u + bit secondLevelBits}}
                        )
        | otherwise = entry th nvals dep (rebuild dep lo) bd1
    -- The chunk of dep bits at lo, from the table.
    rebuild dep lo =
        let q = makeAddrRange (fromKey (fromInteger (lo `shiftR` 64)) (fromInteger lo)) dep
            sh = 128 - dep
            cover = [(lo, lo + bit sh - 1, ids M.! v) | Just v <- [RT.lookup q rt]]
            ins =
                [ (k, k + bit (128 - mlen r) - 1, ids M.! v)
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

-- Appends the new entries in place when d is the newest version and they
-- fit; otherwise copies the arrays with room.  The direct table is always
-- copied, since older versions keep theirs.
commit :: FIB k a -> B -> [(Int, Word32)] -> FIB k a
commit d bd dirs = runST $ do
    owned <- unsafeIOToST $ atomicModifyIORef' (dxTip d) $ \cur ->
        if cur == old && fits then (new, True) else (cur, False)
    tip <- if owned then return (dxTip d) else unsafeIOToST (newIORef new)
    let put sz a m m' xs
            | owned && null xs = return a
            | otherwise = do
                ma <- if owned then unsafeThawSTUArray a else grow sz a m (m' + m' `div` 2 + 64)
                zipWithM_ (unsafeWrite ma) [m ..] (reverse xs)
                unsafeFreezeSTUArray ma
    r16 <- put 4 (dxRangeTable16 d) (usedRangeTable16 old) (usedRangeTable16 new) (b16 bd)
    r32 <- put 8 (dxRangeTable32 d) (usedRangeTable32 old) (usedRangeTable32 new) (b32 bd)
    s64 <- put 8 (dxRangeTable64Starts d) (usedRangeTable64 old) (usedRangeTable64 new) (b64 bd)
    v64 <- put 4 (dxRangeTable64Values d) (usedRangeTable64 old) (usedRangeTable64 new) (bv64 bd)
    s128 <- put 8 (dxRangeTable128Starts d) (2 * usedRangeTable128 old) (2 * usedRangeTable128 new) (b128 bd)
    v128 <- put 4 (dxRangeTable128Values d) (usedRangeTable128 old) (usedRangeTable128 new) (bv128 bd)
    big <- put 8 (dxLargeChunks d) (usedLargeChunks old) (usedLargeChunks new) (bBig bd)
    l2 <- put 4 (dxSecondLevelTables d) (usedSecondLevelTables old) (usedSecondLevelTables new) (bL2 bd)
    dir <- grow 4 (dxDirectTable d) (bit directTableBits) (bit directTableBits)
    mapM_ (uncurry (unsafeWrite dir)) dirs
    dir' <- unsafeFreezeSTUArray dir
    return
        d
            { dxDirectTable = dir'
            , dxSecondLevelTables = l2
            , dxLargeChunks = big
            , dxRangeTable16 = r16
            , dxRangeTable32 = r32
            , dxRangeTable64Starts = s64
            , dxRangeTable64Values = v64
            , dxRangeTable128Starts = s128
            , dxRangeTable128Values = v128
            , dxUsed = new
            , dxTip = tip
            }
  where
    old = dxUsed d
    new = bUsed bd
    fits =
        and
            [ usedRangeTable16 new <= numElements (dxRangeTable16 d)
            , usedRangeTable32 new <= numElements (dxRangeTable32 d)
            , usedRangeTable64 new <= min (numElements (dxRangeTable64Starts d)) (numElements (dxRangeTable64Values d))
            , usedRangeTable128 new <= min (numElements (dxRangeTable128Starts d) `div` 2) (numElements (dxRangeTable128Values d))
            , usedLargeChunks new <= numElements (dxLargeChunks d)
            , usedSecondLevelTables new <= numElements (dxSecondLevelTables d)
            ]

----------------------------------------------------------------
-- Compaction

-- Compacts when garbage outgrows live data.
needCompact :: FIB k a -> Bool
needCompact d =
    total (dxUsed d) > 2 * dxLiveSize d + 4096
        || M.size (dxValueIndices d) > 2 * dxLiveValues d + 1024
        || usedLargeChunks (dxUsed d) >= bit 27
        || usedSecondLevelTables (dxUsed d) `shiftR` secondLevelBits >= bit 27

-- | Copies only the entries reachable from the direct table, and drops
--   unused values.  Value indices keep their order, so the 16-bit format
--   still fits.
compact :: Ord a => FIB k a -> FIB k a
compact d = runST $ do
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
    used <- Used <$> c 0 <*> c 1 <*> c 2 <*> c 3 <*> c 4 <*> c 5
    tip <- unsafeIOToST (newIORef used)
    vtip <- unsafeIOToST (newIORef nvals')
    usedVals <- filterM (\i -> (/= 0) <$> unsafeRead marks i) [1 .. nvals]
    let vals = [dxValues d ! (i - 1) | i <- usedVals]
    dir <- unsafeFreezeSTUArray mDir
    l2 <- unsafeFreezeSTUArray mL2
    big <- unsafeFreezeSTUArray mBig
    r16 <- unsafeFreezeSTUArray m16
    r32 <- unsafeFreezeSTUArray m32
    s64 <- unsafeFreezeSTUArray ms64
    v64 <- unsafeFreezeSTUArray mv64
    s128 <- unsafeFreezeSTUArray ms128
    v128 <- unsafeFreezeSTUArray mv128
    return
        d
            { dxDirectTable = dir
            , dxSecondLevelTables = l2
            , dxLargeChunks = big
            , dxRangeTable16 = r16
            , dxRangeTable32 = r32
            , dxRangeTable64Starts = s64
            , dxRangeTable64Values = v64
            , dxRangeTable128Starts = s128
            , dxRangeTable128Values = v128
            , dxUsed = used
            , dxTip = tip
            , dxValues = listArray (0, nvals' - 1) vals
            , dxValuesTip = vtip
            , dxValueIndices = M.fromList (zip vals [1 ..])
            , dxLiveSize = total used
            , dxLiveValues = nvals'
            }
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

-- An uninitialized array of n elements of sz bytes.
newU :: Int -> Int -> ST s (STUArray s Int e)
newU (I# sz) n@(I# n#) = ST $ \s0 -> case newByteArray# (sz *# n#) s0 of
    (# s1, mba #) -> (# s1, STUArray 0 (n - 1) n mba #)

-- A new array of n elements of sz bytes, starting with a copy of the
-- first m of a.
grow :: Int -> UArray Int e -> Int -> Int -> ST s (STUArray s Int e)
grow sz@(I# sz#) (UArray _ _ _ ba) (I# m) n = do
    STUArray l u k mba <- newU sz n
    ST $ \s0 -> case copyByteArray# ba 0# mba 0# (sz# *# m) s0 of
        s1 -> (# s1, STUArray l u k mba #)
