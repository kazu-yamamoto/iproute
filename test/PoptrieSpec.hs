{-# LANGUAGE OverloadedStrings #-}

module PoptrieSpec where

import Control.Monad
import Data.Bits
import Data.IP
import qualified Data.IP.RouteTable as RT
import Data.IP.RouteTable.Poptrie (Poptrie, PoptrieError (..))
import qualified Data.IP.RouteTable.Poptrie as PT
import Data.IP.RouteTable.Poptrie.Internal (
    Limits (..),
    compact,
    defaultLimits,
    fromIPRTableWith,
    limitsFor,
    ptLiveLeaves,
    ptValues,
    showPoptrie,
    updateWith,
 )
import Data.Foldable (toList)
import Data.List (nub)
import Data.Word
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck hiding ((.&.))
import qualified Test.QuickCheck as Q

----------------------------------------------------------------
-- Generators: routes are clustered around a few bases so that they nest
-- and the trie gets deep.

genBits :: Int -> [Integer] -> Gen Integer
genBits width bases = do
    b <- elements bases
    r <- chooseInteger (0, bit width - 1)
    -- Keep a random number of the top bits of the base.
    k <- choose (0, width)
    let keep = complement (bit (width - k) - 1) .&. (bit width - 1)
    return ((b .&. keep) .|. (r .&. complement keep))

genTable :: RT.Routable a => Int -> (Integer -> a) -> Gen [(AddrRange a, Int)]
genTable width toAddr = do
    bases <- vectorOf 3 (chooseInteger (0, bit width - 1))
    n <- choose (0, 300)
    nv <- elements [1, 3, 1000]
    replicateM n $ do
        a <- genBits width bases
        l <- frequency [(1, choose (0, width)), (3, choose (width `div` 4, width))]
        v <- choose (1, nv)
        return (makeAddrRange (toAddr a) l, v)

-- Addresses to look up: route edges, their neighbours and random ones.
probes
    :: Int -> (Integer -> a) -> (a -> Integer) -> [(AddrRange a, Int)] -> Gen [a]
probes width toAddr fromAddr rs = do
    rnd <- vectorOf 200 (chooseInteger (0, bit width - 1))
    let edges =
            concat
                [ [lo, hi, lo - 1, hi + 1]
                | (r, _) <- rs
                , let lo = fromAddr (addr r)
                      hi = lo .|. (bit (width - mlen r) - 1)
                ]
        ok x = x >= 0 && x < bit width
    return (map toAddr (filter ok (edges ++ rnd)))

v4 :: Integer -> IPv4
v4 = toIPv4w . fromIntegral

v6 :: Integer -> IPv6
v6 x = toIPv6w (w 96, w 64, w 32, w 0)
  where
    w :: Int -> Word32
    w s = fromIntegral (x `shiftR` s)

fromV6 :: IPv6 -> Integer
fromV6 a =
    let (w1, w2, w3, w4) = fromIPv6w a
     in foldl (\acc w -> acc `shiftL` 32 .|. fromIntegral w) 0 [w1, w2, w3, w4]

sameAsRIB
    :: (PT.PoptrieKey k, Show k)
    => Int -> [(AddrRange k, Int)] -> [k] -> Property
sameAsRIB width rs qs =
    conjoin
        [ counterexample
            (show q)
            (PT.lookup q fib === RT.lookup (makeAddrRange q width) rib)
        | q <- qs
        ]
  where
    rib = RT.fromList rs
    fib = build (PT.fromIPRTable rib)

build :: Either PoptrieError b -> b
build = either (error . show) id

-- Builds with the given limits, and reports only success or the error.
withLimits :: Limits -> [(AddrRange IPv4, Int)] -> Either PoptrieError ()
withLimits lim rs = () <$ fromIPRTableWith lim (RT.fromList rs)

-- A change to a table.
data Op k = Ins (AddrRange k) Int | Del (AddrRange k)
    deriving (Show)

opKey :: Op k -> AddrRange k
opKey (Ins k _) = k
opKey (Del k) = k

-- Changes near the routes of the table, with values old and new.
genOps :: RT.Routable a => Int -> (Integer -> a) -> [(AddrRange a, Int)] -> Gen [Op a]
genOps width toAddr rs = do
    fresh <- genTable width toAddr
    let pool = map fst (rs ++ fresh)
    replicateM 40 $
        if null pool
            then return (Del (makeAddrRange (toAddr 0) 0))
            else do
                k <- elements pool
                v <- choose (1, 2000)
                elements [Ins k v, Del k]

-- Applying the changes one by one to a Table agrees with the RIB at each
-- step, and with a fresh build at the end.
tableAgrees
    :: (PT.PoptrieKey k, Show k)
    => Int
    -> (Integer -> k)
    -> (k -> Integer)
    -> [(AddrRange k, Int)]
    -> [Op k]
    -> Property
tableAgrees width toAddr fromAddr rs ops = go t0 ops
  where
    t0 = build (PT.fromRIB (RT.fromList rs))
    near k = map toAddr (filter ok [lo, hi, lo - 1, hi + 1])
      where
        lo = fromAddr (addr k)
        hi = lo .|. (bit (width - mlen k) - 1)
    ok x = x >= 0 && x < bit width
    agree t qs =
        conjoin
            [ counterexample (show q) (PT.lookup q (PT.fib t) === RT.lookup (makeAddrRange q width) (PT.rib t))
            | q <- qs
            ]
    go t [] =
        let fresh = build (PT.fromIPRTable (PT.rib t))
            qs = concatMap (near . fst) (RT.toList (PT.rib t) ++ rs) ++ map (toAddr . (* 7919)) [0 .. 200]
            -- Compaction also checks the counts of live nodes and leaves.
            packed = compact (PT.fib t)
         in conjoin
                [ counterexample (show q) (PT.lookup q (PT.fib t) === PT.lookup q fresh)
                    Q..&&. PT.lookup q packed === PT.lookup q fresh
                | q <- filter (ok . fromAddr) qs
                ]
    go t (o : os) =
        let t' = build (apply o t)
         in counterexample (show o) (agree t' (near (opKey o))) Q..&&. go t' os
    apply (Ins k v) = PT.insert k v
    apply (Del k) = PT.delete k

----------------------------------------------------------------

spec :: Spec
spec = do
    describe "lookup" $ modifyMaxSuccess (const 300) $ do
        prop "agrees with IPRTable for IPv4" $
            forAll (genTable 32 v4) $ \rs ->
                forAll (probes 32 v4 (fromIntegral . fromIPv4w) rs) $ sameAsRIB 32 rs
        prop "agrees with IPRTable for IPv6" $
            forAll (genTable 128 v6) $ \rs ->
                forAll (probes 128 v6 fromV6 rs) $ sameAsRIB 128 rs
    describe "lookup (examples)" $ do
        it "finds nothing in an empty table" $ do
            PT.lookup ("192.0.2.1" :: IPv4) (build (PT.fromList []) :: Poptrie IPv4 Int)
                `shouldBe` Nothing
            PT.lookup ("2001:db8::1" :: IPv6) (build (PT.fromList []) :: Poptrie IPv6 Int)
                `shouldBe` Nothing
        it "uses the default route" $ do
            let pt = build (PT.fromList [("0.0.0.0/0", 1), ("10.0.0.0/8", 2)]) :: Poptrie IPv4 Int
            PT.lookup "10.1.1.1" pt `shouldBe` Just 2
            PT.lookup "192.0.2.1" pt `shouldBe` Just 1
        it "matches host routes" $ do
            let pt4 =
                    build (PT.fromList [("10.0.0.0/8", 1), ("10.1.2.3/32", 2)]) :: Poptrie IPv4 Int
            PT.lookup "10.1.2.3" pt4 `shouldBe` Just 2
            PT.lookup "10.1.2.4" pt4 `shouldBe` Just 1
            let pt6 =
                    build (PT.fromList [("2001:db8::/32", 1), ("2001:db8::1/128", 2)])
                        :: Poptrie IPv6 Int
            PT.lookup "2001:db8::1" pt6 `shouldBe` Just 2
            PT.lookup "2001:db8::2" pt6 `shouldBe` Just 1
        it "holds more distinct values than 16 bits" $ do
            let rs =
                    [ (makeAddrRange (toIPv4w (0x0a000000 + fromIntegral i * 256)) 24, i)
                    | i <- [0 .. 70000 :: Int]
                    ]
                pt = build (PT.fromList rs) :: Poptrie IPv4 Int
            PT.lookup (toIPv4w (0x0a000000 + 69999 * 256 + 7)) pt `shouldBe` Just 69999
    describe "fromIPRTable" $ do
        -- One node at depth 18 with four leaves: 1, 2, 3 and 1 again.
        let rs = [("10.0.0.0/8", 1), ("10.1.2.0/24", 2), ("10.1.3.0/24", 3)]
            lim = defaultLimits
        it "succeeds within the limits" $
            withLimits lim{limitValues = 3, limitNodes = 1, limitLeaves = 4} rs
                `shouldBe` Right ()
        it "reports too many values" $
            withLimits lim{limitValues = 2} rs `shouldBe` Left TooManyValues
        it "reports too many nodes" $
            withLimits lim{limitNodes = 0} rs `shouldBe` Left TooManyNodes
        it "reports too many leaves" $
            withLimits lim{limitLeaves = 3} rs `shouldBe` Left TooManyLeaves
    describe "Table" $ modifyMaxSuccess (const 100) $ do
        prop "stays consistent through inserts and deletes (IPv4)" $
            forAll (genTable 32 v4) $ \rs ->
                forAll (genOps 32 v4 rs) $ tableAgrees 32 v4 (fromIntegral . fromIPv4w) rs
        prop "stays consistent through inserts and deletes (IPv6)" $
            forAll (genTable 128 v6) $ \rs ->
                forAll (genOps 128 v6 rs) $ tableAgrees 128 v6 fromV6 rs
        prop "keeps older versions intact when they are updated again" $
            forAll (genTable 32 v4) $ \rs ->
                forAll (genOps 32 v4 rs) $ \ops ->
                    let step t (Ins k v) = build (PT.insert k v t)
                        step t (Del k) = build (PT.delete k t)
                        chain = scanl step (build (PT.fromRIB (RT.fromList rs))) ops
                        -- Each branch starts from a version that is no longer the newest.
                        branches = zipWith step chain (reverse ops)
                        qs = [v4 (x * 104729) | x <- [0 .. 300]] ++ [addr (opKey o) | o <- ops]
                        agree t =
                            conjoin
                                [ counterexample (show q) (PT.lookup q (PT.fib t) === RT.lookup (makeAddrRange q 32) (PT.rib t))
                                | q <- qs
                                ]
                     in foldr seq () chain `seq` foldr seq () branches `seq` conjoin (map agree (chain ++ branches))
    describe "limitsFor" $ do
        let triple l = (limitValues l, limitNodes l, limitLeaves l)
        it "keeps the 32-bit indices on 64-bit platforms" $
            triple (limitsFor 64) `shouldBe` (2 ^ (31 :: Int) - 1, 2 ^ (32 :: Int) - 1, 2 ^ (32 :: Int) - 1)
        it "keeps the sizes of the arrays within Int on 32-bit platforms" $
            triple (limitsFor 32) `shouldBe` ((2 ^ (31 :: Int) - 1) `div` 8, (2 ^ (31 :: Int) - 1) `div` 24, (2 ^ (31 :: Int) - 1) `div` 4)
    describe "update" $ do
        prop "applies a batch of changes at once" $
            forAll (genTable 32 v4) $ \rs ->
                forAll (genOps 32 v4 rs) $ \ops ->
                    let rt0 = RT.fromList rs
                        rt1 = foldl (\t o -> case o of Ins k v -> RT.insert k v t; Del k -> RT.delete k t) rt0 ops
                        pt' = build (PT.update rt1 (map opKey ops) (build (PT.fromIPRTable rt0)))
                        qs = [v4 (x * 104729) | x <- [0 .. 2000]] ++ [addr k | o <- ops, let k = opKey o]
                     in conjoin [counterexample (show q) (PT.lookup q pt' === RT.lookup (makeAddrRange q 32) rt1) | q <- qs]
        it "reports overflowing limits" $ do
            let rt0 = RT.fromList [("10.0.0.0/8", 1 :: Int)] :: RT.IPRTable IPv4 Int
                rt1 = RT.insert "10.1.2.0/24" 2 rt0
                pt0 = build (PT.fromIPRTable rt0)
            () <$ updateWith defaultLimits{limitNodes = 0} rt1 ["10.1.2.0/24"] pt0
                `shouldBe` Left TooManyNodes
            () <$ updateWith defaultLimits{limitValues = 1} rt1 ["10.1.2.0/24"] pt0
                `shouldBe` Left TooManyValues
            () <$ updateWith defaultLimits{limitLeaves = 0} rt1 ["10.1.2.0/24"] pt0
                `shouldBe` Left TooManyLeaves
        it "rebuilds from the table when garbage overflows the limits" $ do
            let rt0 =
                    RT.fromList
                        [("10.0.0.0/8", 1 :: Int), ("10.1.0.0/16", 2), ("10.1.2.0/24", 3)]
                        :: RT.IPRTable IPv4 Int
                rt1 = RT.insert "10.1.2.128/25" 4 rt0
                pt0 = build (PT.fromIPRTable rt0)
                fresh = build (PT.fromIPRTable rt1)
                header = takeWhile (/= '\n') . showPoptrie
                lim = defaultLimits{limitLeaves = toInteger (ptLiveLeaves fresh)}
                upd l = build (updateWith l rt1 ["10.1.2.128/25"] pt0)
            -- Without the limit, the update leaves garbage behind.
            header (upd defaultLimits) `shouldNotBe` header fresh
            header (upd lim) `shouldBe` header fresh
            PT.lookup "10.1.2.200" (upd lim) `shouldBe` Just 4
    describe "showPoptrie" $ do
        it "shows the deepest IPv6 nodes" $ do
            let pt = build (PT.fromList [("2001:db8::/32", 'a'), ("2001:db8::1/128", 'b')]) :: Poptrie IPv6 Char
                ls = map words (lines (showPoptrie pt))
            ls `shouldContain` [["2001:db8::1", "-", "2001:db8::1", "'b'"]]
            ls `shouldContain` [["2001:db8::2", "-", "2001:db8::3", "'a'"]]
    describe "compact" $ do
        it "drops unused values and keeps lookups" $ do
            let rs = [(makeAddrRange (v4 (0x0a000000 + i * 256)) 24, fromIntegral i :: Int) | i <- [0 .. 99]]
                rt0 = RT.fromList rs
                rt1 = RT.fromList [(k, v + 1000) | (k, v) <- rs]
                pt1 = build (PT.update rt1 (map fst rs) (build (PT.fromIPRTable rt0)))
                pt2 = compact pt1
                qs = [v4 (0x0a000000 + i * 256 + 1) | i <- [0 .. 99]]
            length (nub (toList (ptValues pt2))) `shouldBe` 100
            length (toList (ptValues pt2)) `shouldBe` 100
            map (`PT.lookup` pt2) qs `shouldBe` map (`PT.lookup` pt1) qs
            map (`PT.lookup` pt2) qs `shouldBe` map Just [1000 .. 1099]
    describe "applyChanges" $ modifyMaxSuccess (const 100) $ do
        prop "agrees with the changes one by one" $
            forAll (genTable 32 v4) $ \rs ->
                forAll (genOps 32 v4 rs) $ \ops ->
                    let t0 = build (PT.fromRIB (RT.fromList rs))
                        cs = [case o of Ins k v -> PT.Insert k v; Del k -> PT.Delete k | o <- ops]
                        t1 = build (PT.applyChanges cs t0)
                        t2 = build (foldM (\t o -> case o of Ins k v -> PT.insert k v t; Del k -> PT.delete k t) t0 ops)
                        qs = [v4 (x * 104729) | x <- [0 .. 2000]] ++ map (addr . opKey) ops
                     in RT.toList (PT.rib t1) === RT.toList (PT.rib t2)
                            Q..&&. map (`PT.lookup` PT.fib t1) qs === map (`PT.lookup` PT.fib t2) qs
