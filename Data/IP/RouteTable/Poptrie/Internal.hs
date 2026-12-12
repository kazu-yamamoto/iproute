{-# LANGUAGE MagicHash #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- | Internals of "Data.IP.RouteTable.Poptrie": the layout, the C walk,
--   construction and updates with explicit limits, and compaction.
module Data.IP.RouteTable.Poptrie.Internal where

import Control.Monad (forM_, when, zipWithM_)
import Control.Monad.ST (ST, runST)
import Control.Monad.ST.Unsafe (unsafeIOToST)
import Data.Array (Array, elems, listArray)
import Data.Array.Base (
    STUArray (..),
    UArray (..),
    numElements,
    unsafeAt,
    unsafeFreeze,
    unsafeRead,
    unsafeThawSTUArray,
    unsafeWrite,
 )
import Data.Array.ST (newArray, runSTUArray)
import Data.Bits
import Data.Either (partitionEithers)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (partition, sortOn)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Data.STRef
import qualified Data.Set as S
import Data.Word
import GHC.Exts (ByteArray#, Int (..), copyByteArray#, newByteArray#, (*#))
import GHC.ST (ST (..))
import Prelude hiding (lookup)

import Data.IP.Addr
import Data.IP.Op
import Data.IP.Range
import Data.IP.RouteTable.Internal (IPRTable, Routable)
import qualified Data.IP.RouteTable.Internal as RT

----------------------------------------------------------------

-- | Addresses that a t'Poptrie' can be keyed by: 'IPv4' and 'IPv6'.
class Routable k => PoptrieKey k where
    -- The key as 128 bits, left-aligned.
    keyHi :: k -> Word64
    keyLo :: k -> Word64

    -- The address of the 128 bits.
    fromKey :: Word64 -> Word64 -> k

instance PoptrieKey IPv4 where
    keyHi (IP4 w) = fromIntegral w `unsafeShiftL` 32
    keyLo _ = 0
    fromKey h _ = IP4 (fromIntegral (h `unsafeShiftR` 32))
    {-# INLINE keyHi #-}
    {-# INLINE keyLo #-}

instance PoptrieKey IPv6 where
    keyHi (IP6W h _) = h
    keyLo (IP6W _ l) = l
    fromKey = IP6W
    {-# INLINE keyHi #-}
    {-# INLINE keyLo #-}

-- | A routing table for fast lookups, keyed by @k@ ('IPv4' or 'IPv6').
data Poptrie k a = Poptrie
    { ptDir :: UArray Int Word32
    -- ^ Direct table for the top 'dpBits' bits: a leaf (flagged) or a node
    , ptNodes :: UArray Int Word64
    -- ^ Three words per node: child bitmap, leaf bitmap, leaf base .|. child base << 32
    , ptLeaves :: UArray Int Word32
    -- ^ Leaves: value index + 1, or 0 for no route
    , ptNodeCount :: Int
    -- ^ Nodes in use; the rest of 'ptNodes' is room for appending
    , ptLeafCount :: Int
    -- ^ Leaves in use
    , ptTip :: IORef (Int, Int)
    -- ^ The counts of the newest t'Poptrie' sharing the arrays: only it
    --   may append to them, since the others do not look beyond their counts
    , ptValues :: Array Int a
    -- ^ Distinct values
    , ptIds :: M.Map a Word32
    -- ^ Value to its index + 1
    , ptLiveNodes :: Int
    -- ^ Nodes reachable from the direct table; the others are garbage
    , ptLiveLeaves :: Int
    -- ^ Leaves of the live nodes
    , ptBaseValues :: Int
    -- ^ Values at the last compaction
    }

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
lookup k pt
    | d .&. leafFlag /= 0 = value (d .&. complement leafFlag)
    | otherwise = case (ptNodes pt, ptLeaves pt) of
        (UArray _ _ _ nodes, UArray _ _ _ leaves) ->
            value (c_walk nodes leaves hi (keyLo k) (fromIntegral d))
  where
    hi = keyHi k
    d = unsafeAt (ptDir pt) (fromIntegral (hi `unsafeShiftR` (64 - dpBits)))
    value 0 = Nothing
    value i = Just (unsafeAt (ptValues pt) (fromIntegral i - 1))
{-# INLINE lookup #-}

----------------------------------------------------------------
-- Limits

-- | Why a t'Poptrie' cannot be built: the table is too large for its
--   32-bit indices.
data PoptrieError
    = -- | More than 2^31 - 1 distinct values (2^28 - 1 on 32-bit platforms).
      TooManyValues
    | -- | More than 2^32 - 1 nodes (89,478,485 on 32-bit platforms).
      TooManyNodes
    | -- | More than 2^32 - 1 leaves (2^29 - 1 on 32-bit platforms).
      TooManyLeaves
    deriving (Eq, Show)

-- | The largest numbers of values, nodes and leaves.
data Limits = Limits
    { limitValues :: Integer
    , limitNodes :: Integer
    , limitLeaves :: Integer
    }

-- | The limits of the layout on this platform.
defaultLimits :: Limits
defaultLimits = limitsFor (finiteBitSize (0 :: Int))

-- | The limits of the layout with an 'Int' of the bits: the 32-bit indices,
--   and the sizes of the arrays in bytes within 'Int'.
limitsFor :: Int -> Limits
limitsFor bits =
    Limits
        { limitValues = min (toInteger leafFlag - 1) (maxInt `div` 8)
        , limitNodes = min 0xffffffff (maxInt `div` 24)
        , limitLeaves = min 0xffffffff (maxInt `div` 4)
        }
  where
    maxInt = 2 ^ (bits - 1) - 1

checkLimits :: Limits -> Int -> Int -> Int -> Maybe PoptrieError
checkLimits lim nvals nnodes nleaves
    | toInteger nvals > limitValues lim = Just TooManyValues
    | toInteger nnodes > limitNodes lim = Just TooManyNodes
    | toInteger nleaves > limitLeaves lim = Just TooManyLeaves
    | otherwise = Nothing

----------------------------------------------------------------
-- Construction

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
fromIPRTableWith lim rt = case checkLimits lim nvals nNodes nLeaves of
    Just e -> Left e
    Nothing -> Right (runST (layout dirDefs tops nNodes nLeaves vals ids))
  where
    ents = RT.toList rt
    vs = S.toAscList (S.fromList (map snd ents))
    nvals = length vs
    vals = listArray (0, nvals - 1) vs
    ids = M.fromDistinctAscList (zip vs [1 ..])
    routes = [toRoute r (ids M.! v) | (r, v) <- ents]
    (shallow, deep) = partition (\(Route _ _ l _) -> l <= dpBits) routes
    dirDefs = paintRange 0 (1 `unsafeShiftL` dpBits) 0 shallow
    groups = M.fromListWith (++) [(topIndex r, [r]) | r <- deep]
    tops = [(i, build dpBits (unsafeAt dirDefs i) g) | (i, g) <- M.toAscList groups]
    nNodes = sum (map (countN . snd) tops)
    nLeaves = sum (map (countL . snd) tops)

-- A route: key, mask length and leaf.
data Route = Route Word64 Word64 Int Word32

toRoute :: PoptrieKey k => AddrRange k -> Word32 -> Route
toRoute r = Route (keyHi a) (keyLo a) (mlen r)
  where
    a = addr r

topIndex :: Route -> Int
topIndex (Route h _ _ _) = fromIntegral (h `unsafeShiftR` (64 - dpBits))

-- A node before layout: child bitmap, leaf bitmap, leaves and children.
data PNode = PNode Word64 Word64 [Word32] [PNode]

countN :: PNode -> Int
countN (PNode _ _ _ ks) = 1 + sum (map countN ks)

countL :: PNode -> Int
countL (PNode _ _ ls ks) = length ls + sum (map countL ks)

-- The 6 bits of a key at bit d.
chunk :: Word64 -> Word64 -> Int -> Int
chunk hi lo d
    | d + stride <= 64 = fromIntegral ((hi `unsafeShiftL` d) `unsafeShiftR` 58)
    | d >= 64 = fromIntegral ((lo `unsafeShiftL` (d - 64)) `unsafeShiftR` 58)
    | otherwise =
        fromIntegral
            (((hi `unsafeShiftL` d) `unsafeShiftR` 58) .|. (lo `unsafeShiftR` (122 - d)))

-- Values of the n direct-table slots from s0: def, then the routes,
-- shorter ones first so that longer ones win.
paintRange :: Int -> Int -> Word32 -> [Route] -> UArray Int Word32
paintRange s0 n def rs = runSTUArray $ do
    m <- newArray (0, n - 1) def
    forM_ (sortOn (\(Route _ _ l _) -> l) rs) $ \r@(Route _ _ l v) -> do
        let start = topIndex r - s0
            end = start + (1 `unsafeShiftL` (dpBits - l)) - 1
        forM_ [start .. end] $ \i -> unsafeWrite m i v
    return m

-- Builds the node at depth whose slots default to def.
build :: Int -> Word32 -> [Route] -> PNode
build depth def rs = PNode vec leafvec (reverse leavesRev) kids
  where
    (shallow, deep) = partition (\(Route _ _ l _) -> l <= depth + stride) rs
    defs = runSTUArray $ do
        m <- newArray (0, 63 :: Int) def
        forM_ (sortOn (\(Route _ _ l _) -> l) shallow) $ \(Route h o l v) -> do
            let start = chunk h o depth
                end = start + (1 `unsafeShiftL` (depth + stride - l)) - 1
            forM_ [start .. end] $ \i -> unsafeWrite m i v
        return m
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
    -> M.Map a Word32
    -> ST s (Poptrie k a)
layout dirDefs tops nNodes nLeaves vals ids = do
    dirA <- newU 4 dirSize
    nodesA <- newU 8 (3 * nNodes)
    leavesA <- newU 4 nLeaves
    forM_ [0 .. dirSize - 1] $ \i ->
        unsafeWrite dirA i (leafFlag .|. unsafeAt dirDefs i)
    nextN <- newSTRef (length tops)
    nextL <- newSTRef 0
    forM_ (zip [0 ..] tops) $ \(s, (i, n)) -> do
        unsafeWrite dirA i (fromIntegral s)
        place nodesA leavesA nextN nextL s n
    dir' <- unsafeFreeze dirA
    nodes' <- unsafeFreeze nodesA
    leaves' <- unsafeFreeze leavesA
    tip <- unsafeIOToST (newIORef (nNodes, nLeaves))
    return
        Poptrie
            { ptDir = dir'
            , ptNodes = nodes'
            , ptLeaves = leaves'
            , ptNodeCount = nNodes
            , ptLeafCount = nLeaves
            , ptTip = tip
            , ptValues = vals
            , ptIds = ids
            , ptLiveNodes = nNodes
            , ptLiveLeaves = nLeaves
            , ptBaseValues = M.size ids
            }
  where
    dirSize = 1 `unsafeShiftL` dpBits

-- Writes node n at index s; its children go to the next free indices.
place
    :: STUArray s Int Word64
    -> STUArray s Int Word32
    -> STRef s Int
    -> STRef s Int
    -> Int
    -> PNode
    -> ST s ()
place nodesA leavesA nextN nextL = go
  where
    go s (PNode vec lv ls ks) = do
        b1 <- readSTRef nextN
        writeSTRef nextN (b1 + length ks)
        b0 <- readSTRef nextL
        writeSTRef nextL (b0 + length ls)
        zipWithM_ (unsafeWrite leavesA) [b0 ..] ls
        writeNode nodesA s vec lv b0 b1
        zipWithM_ go [b1 ..] ks

writeNode :: STUArray s Int Word64 -> Int -> Word64 -> Word64 -> Int -> Int -> ST s ()
writeNode nodesA s vec lv b0 b1 = do
    unsafeWrite nodesA (3 * s) vec
    unsafeWrite nodesA (3 * s + 1) lv
    unsafeWrite nodesA (3 * s + 2) (fromIntegral b0 .|. (fromIntegral b1 `unsafeShiftL` 32))

----------------------------------------------------------------
-- Updates

-- New content of a direct-table slot.
data Slot = SLeaf Word32 | SNode PNode

-- | Updating a t'Poptrie' after its 'IPRTable' has changed at the given
--   prefixes; it must be the table the t'Poptrie' was built from with only
--   those prefixes inserted or deleted.
update
    :: (PoptrieKey k, Ord a)
    => IPRTable k a -> [AddrRange k] -> Poptrie k a -> Either PoptrieError (Poptrie k a)
update = updateWith defaultLimits

-- | 'update' with the given limits.
updateWith
    :: (PoptrieKey k, Ord a)
    => Limits
    -> IPRTable k a
    -> [AddrRange k]
    -> Poptrie k a
    -> Either PoptrieError (Poptrie k a)
updateWith lim rt ps pt = case checkLimits lim (M.size ids') totalN totalL of
    -- Garbage may be what overflows: start over from the table.
    Just _ -> fromIPRTableWith lim rt
    Nothing ->
        Right (compactIfNeeded (runST (append lim pt slots rebuilt newN addL ids' newVals)))
  where
    (qs, targets) = partitionEithers (map (classify rt pt) ps)
    (slots, ids1, nv1) = L.foldl' (rebuildSlots rt) (M.empty, ptIds pt, []) qs
    -- A rebuilt slot already covers the nodes under it.
    targets' = [t | t@(s, _, _, _) <- mergeTargets targets, not (M.member s slots)]
    (rebuilt, ids', newVals) = L.foldl' (rebuildNode rt) ([], ids1, nv1) targets'
    subtrees = [t | SNode t <- M.elems slots]
    newN = sum (map countN subtrees) + sum [countN t | Rebuilt _ _ _ _ t <- rebuilt]
    -- The nodes above a rebuilt node are copied with their siblings.
    copied = sum [sum (map children (init l)) | Rebuilt _ _ _ l _ <- rebuilt]
    children n = popCount (unsafeAt (ptNodes pt) (3 * n))
    addL = sum (map countL subtrees) + sum [countL t | Rebuilt _ _ _ _ t <- rebuilt]
    totalN = ptNodeCount pt + newN + copied
    totalL = ptLeafCount pt + addL

-- What a changed prefix rebuilds: the direct-table slots it covers, or
-- the deepest node above it that remains a node, as its slot, its path
-- from the slot and an address in it.
classify
    :: PoptrieKey k
    => IPRTable k a -> Poptrie k a -> AddrRange k -> Either (AddrRange k) (Int, [Int], k)
classify rt pt p
    | m <= dpBits = Left p
    | d .&. leafFlag /= 0 = Left q
    -- From the bottom, so that the large regions above are rarely visited.
    | otherwise = case dropWhile (not . hasDeep . snd) (reverse paths) of
        [] -> Left q
        (kept, _) : _ -> Right (s, kept, a)
  where
    m = mlen p
    a = addr p
    q = makeAddrRange a dpBits
    hi = keyHi a
    lo = keyLo a
    s = fromIntegral (hi `unsafeShiftR` (64 - dpBits))
    d = unsafeAt (ptDir pt) s
    nodes = ptNodes pt
    ~path = descend (fromIntegral d) dpBits
    -- The paths to the nodes on the way, with their depths.
    ~paths = zip (drop 1 (L.inits path)) [dpBits, dpBits + stride ..]
    descend n dep
        | m > dep + stride && testBit vec c =
            n : descend (b1 + popCount (vec .&. (bit c - 1))) (dep + stride)
        | otherwise = [n]
      where
        vec = unsafeAt nodes (3 * n)
        c = chunk hi lo dep
        b1 = fromIntegral (unsafeAt nodes (3 * n + 2) `unsafeShiftR` 32)
    -- A node at dep is needed only for routes longer than dep.
    hasDeep dep = any (\(r, _) -> mlen r > dep) (RT.within (makeAddrRange a dep) rt)

-- Drops the targets under another one, as their slot, path, depth and an
-- address in them; the others are disjoint subtrees.
mergeTargets :: [(Int, [Int], k)] -> [(Int, [Int], Int, k)]
mergeTargets ts =
    [ (s, l, dpBits + stride * (length l - 1), a)
    | (s, l, a) <- outer (sortOn (\(s, l, _) -> (s, l)) ts)
    ]
  where
    -- Sorted, a path comes right before the paths under it.
    outer (t@(s, l, _) : rest) = t : outer (dropWhile (under s l) rest)
    outer [] = []
    under s l (s', l', _) = s == s' && l `L.isPrefixOf` l'

-- A node rebuilt: its slot, an address in it, its old path and the node.
data Rebuilt = Rebuilt Int Word64 Word64 [Int] PNode

-- Rebuilds from the table the node at depth dep that contains a.
rebuildNode
    :: (PoptrieKey k, Ord a)
    => IPRTable k a
    -> ([Rebuilt], M.Map a Word32, [a])
    -> (Int, [Int], Int, k)
    -> ([Rebuilt], M.Map a Word32, [a])
rebuildNode rt (acc, ids, nv) (s, l, dep, a) =
    (Rebuilt s (keyHi a) (keyLo a) l (build dep def deep) : acc, ids1, nv1)
  where
    r = makeAddrRange a dep
    cover = RT.lookup r rt
    ins = [e | e@(k, _) <- RT.within r rt, mlen k > dep]
    (ids1, nv1) = L.foldl' intern (ids, nv) (maybe id (:) cover (map snd ins))
    def = maybe 0 (ids1 M.!) cover
    deep = [toRoute k (ids1 M.! v) | (k, v) <- ins]

-- Recomputes from the table the direct-table slots that a prefix covers.
rebuildSlots
    :: (PoptrieKey k, Ord a)
    => IPRTable k a
    -> (M.Map Int Slot, M.Map a Word32, [a])
    -> AddrRange k
    -> (M.Map Int Slot, M.Map a Word32, [a])
rebuildSlots rt (acc, ids, nv) p = (M.union new acc, ids1, nv1)
  where
    -- A prefix longer than the direct table touches one slot.
    q = makeAddrRange (addr p) (min (mlen p) dpBits)
    cover = RT.lookup q rt
    ins = RT.within q rt
    (ids1, nv1) = L.foldl' intern (ids, nv) (maybe id (:) cover (map snd ins))
    idOf v = ids1 M.! v
    routes = [toRoute r (idOf v) | (r, v) <- ins]
    (shallow, deep) = partition (\(Route _ _ l _) -> l <= dpBits) routes
    s0 = fromIntegral (keyHi (addr q) `unsafeShiftR` (64 - dpBits))
    n = 1 `unsafeShiftL` (dpBits - mlen q)
    defs = paintRange s0 n (maybe 0 idOf cover) shallow
    groups = M.fromListWith (++) [(topIndex r, [r]) | r <- deep]
    new =
        M.fromDistinctAscList
            [ (s, maybe (SLeaf d) (SNode . build dpBits d) (M.lookup s groups))
            | i <- [0 .. n - 1]
            , let s = s0 + i
                  d = unsafeAt defs i
            ]

intern :: Ord a => (M.Map a Word32, [a]) -> a -> (M.Map a Word32, [a])
intern (ids, nv) v
    | M.member v ids = (ids, nv)
    | otherwise = (M.insert v (fromIntegral (M.size ids + 1)) ids, v : nv)

-- Copies the direct table, rewrites the slots and appends the new nodes:
-- the subtrees replaced become garbage.  The nodes and leaves are appended
-- in place if this is the newest t'Poptrie' on them and they have room.
append
    :: Limits
    -> Poptrie k a
    -> M.Map Int Slot
    -> [Rebuilt]
    -> Int
    -> Int
    -> M.Map a Word32
    -> [a]
    -> ST s (Poptrie k a)
append lim pt slots rebuilt newN addL ids' newVals = do
    let oldN = ptNodeCount pt
        oldL = ptLeafCount pt
        dir = ptDir pt
        garbage =
            [ subtreeSize (ptNodes pt) (fromIntegral d)
            | s <- M.keys slots
            , let d = unsafeAt dir s
            , d .&. leafFlag == 0
            ]
                ++ [subtreeSize (ptNodes pt) (last l) | Rebuilt _ _ _ l _ <- rebuilt]
    owned <- claim pt (needN oldN) (oldL + addL)
    (nodesA, leavesA, tip) <-
        if owned
            then
                (,,)
                    <$> unsafeThawSTUArray (ptNodes pt)
                    <*> unsafeThawSTUArray (ptLeaves pt)
                    <*> pure (ptTip pt)
            else
                (,,)
                    <$> grow 8 (ptNodes pt) (3 * oldN) (3 * room (limitNodes lim) (needN oldN))
                    <*> grow 4 (ptLeaves pt) oldL (room (limitLeaves lim) (oldL + addL))
                    <*> unsafeIOToST (newIORef (needN oldN, oldL + addL))
    dirA <- grow 4 dir (numElements dir) (numElements dir)
    nextN <- newSTRef oldN
    nextL <- newSTRef oldL
    let alloc k = do
            r <- readSTRef nextN
            writeSTRef nextN (r + k)
            return r
    forM_ (M.toList slots) $ \(s, c) -> case c of
        SLeaf v -> unsafeWrite dirA s (leafFlag .|. v)
        SNode t -> do
            r <- alloc 1
            unsafeWrite dirA s (fromIntegral r)
            place nodesA leavesA nextN nextL r t
    -- Copies the path to a rebuilt node, since the old one stays in use.
    forM_ rebuilt $ \(Rebuilt s hi lo l t) -> do
        let copyPath n dep k dest
                | k == 0 = place nodesA leavesA nextN nextL dest t
                | otherwise = do
                    vec <- unsafeRead nodesA (3 * n)
                    lv <- unsafeRead nodesA (3 * n + 1)
                    bs <- unsafeRead nodesA (3 * n + 2)
                    let ob1 = fromIntegral (bs `unsafeShiftR` 32)
                        nk = popCount vec
                        i = popCount (vec .&. (bit (chunk hi lo dep) - 1))
                    nb <- alloc nk
                    forM_ [0 .. 3 * nk - 1] $ \j ->
                        unsafeRead nodesA (3 * ob1 + j) >>= unsafeWrite nodesA (3 * nb + j)
                    copyPath (ob1 + i) (dep + stride) (k - 1 :: Int) (nb + i)
                    writeNode nodesA dest vec lv (fromIntegral (bs .&. 0xffffffff)) nb
        top <- unsafeRead dirA s
        r <- alloc 1
        unsafeWrite dirA s (fromIntegral r)
        copyPath (fromIntegral top) dpBits (length l - 1) r
    n <- readSTRef nextN
    when (n /= needN oldN) $
        error "Data.IP.RouteTable.Poptrie.append: node counts disagree"
    dir' <- unsafeFreeze dirA
    nodes' <- unsafeFreeze nodesA
    leaves' <- unsafeFreeze leavesA
    let vals
            | null newVals = ptValues pt
            | otherwise =
                let vs = elems (ptValues pt) ++ reverse newVals
                 in listArray (0, M.size ids' - 1) vs
    return
        pt
            { ptDir = dir'
            , ptNodes = nodes'
            , ptLeaves = leaves'
            , ptNodeCount = n
            , ptLeafCount = oldL + addL
            , ptTip = tip
            , ptValues = vals
            , ptIds = ids'
            , ptLiveNodes = ptLiveNodes pt - sum (map fst garbage) + newN
            , ptLiveLeaves = ptLiveLeaves pt - sum (map snd garbage) + addL
            }
  where
    copied = sum [sum (map children (init l)) | Rebuilt _ _ _ l _ <- rebuilt]
    children n = popCount (unsafeAt (ptNodes pt) (3 * n))
    needN oldN = oldN + newN + copied

-- Takes the room after the counts if no newer t'Poptrie' has.
claim :: Poptrie k a -> Int -> Int -> ST s Bool
claim pt n l = unsafeIOToST $ atomicModifyIORef' (ptTip pt) $ \cur ->
    if cur == (ptNodeCount pt, ptLeafCount pt) && n <= capN && l <= capL
        then ((n, l), True)
        else (cur, False)
  where
    capN = numElements (ptNodes pt) `div` 3
    capL = numElements (ptLeaves pt)

-- Room for n with half as much again, within the limit.
room :: Integer -> Int -> Int
room lim n = fromInteger (max (toInteger n) (min lim (toInteger n * 3 `div` 2 + 64)))

-- Nodes and leaves of the subtree at node n.
subtreeSize :: UArray Int Word64 -> Int -> (Int, Int)
subtreeSize nodes = go
  where
    go n =
        let vec = unsafeAt nodes (3 * n)
            lv = unsafeAt nodes (3 * n + 1)
            b1 = fromIntegral (unsafeAt nodes (3 * n + 2) `unsafeShiftR` 32)
            kids = [go c | c <- [b1 .. b1 + popCount vec - 1]]
         in (1 + sum (map fst kids), popCount lv + sum (map snd kids))

----------------------------------------------------------------
-- Compaction

-- Compacts when garbage outgrows live data.
compactIfNeeded :: Ord a => Poptrie k a -> Poptrie k a
compactIfNeeded pt
    | totalN - ptLiveNodes pt > max 1024 (ptLiveNodes pt) = compact pt
    | totalL - ptLiveLeaves pt > max 4096 (ptLiveLeaves pt) = compact pt
    | M.size (ptIds pt) > max 1024 (2 * ptBaseValues pt) = compact pt
    | otherwise = pt
  where
    totalN = ptNodeCount pt
    totalL = ptLeafCount pt

-- | Copies the live nodes and leaves into new arrays and drops the values
--   no longer used.
compact :: Ord a => Poptrie k a -> Poptrie k a
compact pt = runST $ do
    let dir = ptDir pt
        old = ptNodes pt
        oldLv = ptLeaves pt
        ndir = numElements dir
        tops = [s | s <- [0 .. ndir - 1], unsafeAt dir s .&. leafFlag == 0]
        nvals = M.size (ptIds pt)
    dirA <- grow 4 dir ndir ndir
    nodesA <- newU 8 (3 * ptLiveNodes pt)
    leavesA <- newU 4 (ptLiveLeaves pt)
    nextN <- newSTRef (length tops)
    nextL <- newSTRef 0
    let copy s o = do
            let vec = unsafeAt old (3 * o)
                lv = unsafeAt old (3 * o + 1)
                bs = unsafeAt old (3 * o + 2)
                ob0 = fromIntegral (bs .&. 0xffffffff)
                ob1 = fromIntegral (bs `unsafeShiftR` 32)
                nk = popCount vec
                nl = popCount lv
            b1 <- readSTRef nextN
            writeSTRef nextN (b1 + nk)
            b0 <- readSTRef nextL
            writeSTRef nextL (b0 + nl)
            forM_ [0 .. nl - 1] $ \i -> unsafeWrite leavesA (b0 + i) (unsafeAt oldLv (ob0 + i))
            writeNode nodesA s vec lv b0 b1
            forM_ [0 .. nk - 1] $ \i -> copy (b1 + i) (ob1 + i)
    forM_ (zip [0 ..] tops) $ \(s, slot) -> do
        unsafeWrite dirA slot (fromIntegral s)
        copy s (fromIntegral (unsafeAt dir slot))
    n <- readSTRef nextN
    l <- readSTRef nextL
    when (n /= ptLiveNodes pt || l /= ptLiveLeaves pt) $
        error "Data.IP.RouteTable.Poptrie.compact: live counts disagree"
    -- Renumbers the values still used by a leaf.
    used <- newU 4 (nvals + 1)
    forM_ [0 .. nvals] $ \i -> unsafeWrite used i 0
    forM_ [0 .. l - 1] $ \i -> unsafeRead leavesA i >>= markUsed used
    forM_ [0 .. ndir - 1] $ \i -> do
        d <- unsafeRead dirA i
        when (d .&. leafFlag /= 0) $ markUsed used (d .&. complement leafFlag)
    next <- newSTRef (1 :: Word32)
    forM_ [1 .. nvals] $ \i -> do
        u <- unsafeRead used i
        when (u /= 0) $ do
            j <- readSTRef next
            writeSTRef next (j + 1)
            unsafeWrite used i j
    forM_ [0 .. l - 1] $ \i ->
        unsafeRead leavesA i >>= renumber used >>= unsafeWrite leavesA i
    forM_ [0 .. ndir - 1] $ \i -> do
        d <- unsafeRead dirA i
        when (d .&. leafFlag /= 0) $
            renumber used (d .&. complement leafFlag) >>= unsafeWrite dirA i . (leafFlag .|.)
    usedF <- freeze32 used
    let vs = [v | (i, v) <- zip [1 ..] (elems (ptValues pt)), unsafeAt usedF i /= 0]
        nv = length vs
    dir' <- unsafeFreeze dirA
    nodes' <- unsafeFreeze nodesA
    leaves' <- unsafeFreeze leavesA
    tip <- unsafeIOToST (newIORef (n, l))
    return
        Poptrie
            { ptDir = dir'
            , ptNodes = nodes'
            , ptLeaves = leaves'
            , ptNodeCount = n
            , ptLeafCount = l
            , ptTip = tip
            , ptValues = listArray (0, nv - 1) vs
            , ptIds = M.fromList (zip vs [1 ..])
            , ptLiveNodes = n
            , ptLiveLeaves = l
            , ptBaseValues = nv
            }

----------------------------------------------------------------
-- A RIB with its FIB

-- | An 'IPRTable' (the RIB) together with a t'Poptrie' built from it (the
--   FIB), updated together.
data Table k a = Table
    { rib :: IPRTable k a
    -- ^ The routes.
    , fib :: Poptrie k a
    -- ^ The table for lookups.
    }

-- | Building a t'Table' from an 'IPRTable'.
fromRIB :: (PoptrieKey k, Ord a) => IPRTable k a -> Either PoptrieError (Table k a)
fromRIB r = Table r <$> fromIPRTable r

-- | Inserting a route, updating only the part of the t'Poptrie' it affects.
insert
    :: (PoptrieKey k, Ord a)
    => AddrRange k -> a -> Table k a -> Either PoptrieError (Table k a)
insert k v (Table r f) = Table r' <$> update r' [k] f
  where
    r' = RT.insert k v r

-- | Deleting a route, updating only the part of the t'Poptrie' it affects.
delete
    :: (PoptrieKey k, Ord a)
    => AddrRange k -> Table k a -> Either PoptrieError (Table k a)
delete k (Table r f) = Table r' <$> update r' [k] f
  where
    r' = RT.delete k r

-- | A change to a t'Table'.
data Change k a
    = -- | Inserting a route, replacing the value of the same prefix.
      Insert (AddrRange k) a
    | -- | Deleting a route.
      Delete (AddrRange k)
    deriving (Eq, Show)

-- | Applying changes in order, updating the t'Poptrie' once: much faster
--   than one by one when there are many.
applyChanges
    :: (PoptrieKey k, Ord a)
    => [Change k a] -> Table k a -> Either PoptrieError (Table k a)
applyChanges cs (Table r f) = Table r' <$> update r' (map key cs) f
  where
    r' = L.foldl' apply r cs
    apply t (Insert k v) = RT.insert k v t
    apply t (Delete k) = RT.delete k t
    key (Insert k _) = k
    key (Delete k) = k

----------------------------------------------------------------
-- Display

-- | The structure of a t'Poptrie' as text, for debugging: the runs of equal
--   leaves in the direct table, and the nodes with their leaves and
--   children.  Garbage is not shown but counted on the first line.
--
-- >>> :set -XOverloadedStrings
-- >>> import Data.IP
-- >>> let pt = fromList [("10.0.0.0/8", 'a'), ("10.1.0.0/16", 'b'), ("10.1.2.0/24", 'c'), ("10.1.3.4/32", 'd')] :: Either PoptrieError (Poptrie IPv4 Char)
-- >>> either print (putStr . showPoptrie) pt
-- nodes 3 (live 3), leaves 6 (live 6), values 4
-- 0.0.0.0 - 9.255.255.255    -
-- 10.0.0.0 - 10.0.255.255    'a'
-- node 10.1.0.0/18 #0 (children 1, leaves 3)
--   10.1.0.0 - 10.1.1.255    'b'
--   10.1.2.0 - 10.1.2.255    'c'
--   node 10.1.3.0/24 #1 (children 1, leaves 1)
--     10.1.3.0 - 10.1.3.3    'b'
--     node 10.1.3.4/30 #2 (children 0, leaves 2)
--       10.1.3.4 - 10.1.3.4  'd'
--       10.1.3.5 - 10.1.3.7  'b'
--     10.1.3.8 - 10.1.3.255  'b'
--   10.1.4.0 - 10.1.63.255   'b'
-- 10.1.64.0 - 10.1.255.255   'b'
-- 10.2.0.0 - 10.255.255.255  'a'
-- 11.0.0.0 - 255.255.255.255 -
showPoptrie :: forall k a. (PoptrieKey k, Show k, Show a) => Poptrie k a -> String
showPoptrie pt = unlines (header : map fmt body)
  where
    header =
        "nodes " ++ show (ptNodeCount pt)
            ++ " (live " ++ show (ptLiveNodes pt)
            ++ "), leaves " ++ show (ptLeafCount pt)
            ++ " (live " ++ show (ptLiveLeaves pt)
            ++ "), values " ++ show (M.size (ptIds pt))
    dir = ptDir pt
    nodes = ptNodes pt
    leaves = ptLeaves pt
    nslots = numElements dir
    body = top 0
    -- Values in one column after the widest range.
    width = maximum (0 : [length t | (t, Just _) <- body])
    fmt (t, Nothing) = t
    fmt (t, Just v) = t ++ replicate (width - length t + 1) ' ' ++ v
    val :: Word32 -> String
    val 0 = "-"
    val i = show (unsafeAt (ptValues pt) (fromIntegral i - 1))
    -- Keys are wider than 128 bits, since the deepest IPv6 nodes go beyond.
    wide = 128 + stride
    addrOf :: Integer -> String
    addrOf x = show (fromKey (fromInteger (y `shiftR` 64)) (fromInteger y) :: k)
      where
        y = x `shiftR` stride
    -- The first and the last address of a block of len bits at key.
    rangeLine ind a b len v =
        (replicate ind ' ' ++ addrOf a ++ " - " ++ addrOf (b .|. (bit (wide - len) - 1)), Just (val v))
    slotKey t = toInteger t `shiftL` (wide - dpBits)
    top t
        | t >= nslots = []
        | d .&. leafFlag == 0 = node 0 (slotKey t) dpBits (fromIntegral d) ++ top (t + 1)
        | otherwise =
            let e = runFrom (t + 1)
                runFrom u
                    | u < nslots && unsafeAt dir u == d = runFrom (u + 1)
                    | otherwise = u
             in rangeLine 0 (slotKey t) (slotKey (e - 1)) dpBits (d .&. complement leafFlag) : top e
      where
        d = unsafeAt dir t
    node ind key dep n = (title, Nothing) : go 0
      where
        vec = unsafeAt nodes (3 * n)
        lv = unsafeAt nodes (3 * n + 1)
        bs = unsafeAt nodes (3 * n + 2)
        b0 = fromIntegral (bs .&. 0xffffffff)
        b1 = fromIntegral (bs `unsafeShiftR` 32)
        title =
            replicate ind ' ' ++ "node " ++ addrOf key ++ "/" ++ show dep
                ++ " #" ++ show n
                ++ " (children " ++ show (popCount vec)
                ++ ", leaves " ++ show (popCount lv) ++ ")"
        sub c = key .|. (toInteger (c :: Int) `shiftL` (wide - dep - stride))
        leafAt c = unsafeAt leaves (b0 + popCount (lv .&. (bit (c + 1) - 1)) - 1)
        go c
            | c >= 64 = []
            | testBit vec c =
                node (ind + 2) (sub c) (dep + stride) (b1 + popCount (vec .&. (bit c - 1)))
                    ++ go (c + 1)
            | otherwise =
                let v = leafAt c
                    e = runFrom (c + 1)
                    runFrom u
                        | u < 64 && not (testBit vec u) && leafAt u == v = runFrom (u + 1)
                        | otherwise = u
                 in rangeLine (ind + 2) (sub c) (sub (e - 1)) (dep + stride) v : go e

----------------------------------------------------------------
-- Arrays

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

freeze32 :: STUArray s Int Word32 -> ST s (UArray Int Word32)
freeze32 = unsafeFreeze

markUsed :: STUArray s Int Word32 -> Word32 -> ST s ()
markUsed used v = when (v /= 0) $ unsafeWrite used (fromIntegral v) 1

renumber :: STUArray s Int Word32 -> Word32 -> ST s Word32
renumber used v
    | v == 0 = return 0
    | otherwise = unsafeRead used (fromIntegral v)
