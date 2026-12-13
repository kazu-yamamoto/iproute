{-# LANGUAGE OverloadedStrings #-}

module FIBSpec where

import Control.Exception (evaluate)
import Control.Monad
import Data.Bits
import Data.Foldable (toList)
import Data.IP
import qualified Data.IP.RouteTable as RT
import Data.IP.FIB (FIB)
import qualified Data.IP.FIB as FIB
import qualified Data.Map.Strict as M
import Data.IP.FIB.DXR (
    compact,
    dxDirectTable,
    Used (..),
    dxUsed,
    dxValueIndices,
    fromRIBWith,
 )
import Data.Array.Unboxed ((!))
import Data.Word
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck hiding ((.&.))
import qualified Test.QuickCheck as Q

----------------------------------------------------------------
-- Generators: routes are clustered around a few bases so that they nest
-- and chunks get dense.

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
    random <- vectorOf 3 (chooseInteger (0, bit width - 1))
    -- Sometimes the ends of the address space too.
    ends <- elements [[], [0], [bit width - 1], [0, bit width - 1]]
    let bases = random ++ ends
    n <- choose (0, 300)
    nv <- elements [1, 3, 1000]
    replicateM n $ do
        a <- genBits width bases
        l <- frequency [(1, choose (0, width)), (3, choose (width `div` 4, width))]
        v <- choose (1, nv)
        return (makeAddrRange (toAddr a) l, v)

-- Thresholds for second-level tables: everywhere, the default, never.
genThreshold :: Gen Int
genThreshold = elements [2, 128, maxBound]

-- Addresses to look up: route edges, their neighbours and random ones.
probes
    :: Int -> (Integer -> a) -> (a -> Integer) -> [(AddrRange a, Int)] -> Gen [a]
probes width toAddr fromAddr rs = do
    rnd <- vectorOf 200 (chooseInteger (0, bit width - 1))
    return (map toAddr (filter (inWidth width) (concatMap (edges width fromAddr . fst) rs ++ rnd)))

edges :: Int -> (a -> Integer) -> AddrRange a -> [Integer]
edges width fromAddr r = [lo, hi, lo - 1, hi + 1]
  where
    lo = fromAddr (addr r)
    hi = lo .|. (bit (width - mlen r) - 1)

inWidth :: Int -> Integer -> Bool
inWidth width x = x >= 0 && x < bit width

v4 :: Integer -> IPv4
v4 = toIPv4w . fromIntegral

fromV4 :: IPv4 -> Integer
fromV4 = fromIntegral . fromIPv4w

v6 :: Integer -> IPv6
v6 x = toIPv6w (w 96, w 64, w 32, w 0)
  where
    w :: Int -> Word32
    w s = fromIntegral (x `shiftR` s)

fromV6 :: IPv6 -> Integer
fromV6 a =
    let (w1, w2, w3, w4) = fromIPv6w a
     in foldl (\acc w -> acc `shiftL` 32 .|. fromIntegral w) 0 [w1, w2, w3, w4]

agrees :: (FIB.FIBKey k, Show k) => Int -> RT.IPRTable k Int -> FIB k Int -> [k] -> Property
agrees width rt d qs =
    conjoin
        [ counterexample (show q) (FIB.lookup q d === RT.lookup (makeAddrRange q width) rt)
        | q <- qs
        ]

-- A change to a table.
data Op k = Ins (AddrRange k) Int | Del (AddrRange k)
    deriving (Show)

opKey :: Op k -> AddrRange k
opKey (Ins k _) = k
opKey (Del k) = k

applyOp :: RT.Routable k => RT.IPRTable k Int -> Op k -> RT.IPRTable k Int
applyOp t (Ins k v) = RT.insert k v t
applyOp t (Del k) = RT.delete k t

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

-- Updating with the changes one by one agrees with the table at each
-- step, and with a fresh build (and its compaction) at the end.
updatesAgree
    :: (FIB.FIBKey k, Show k)
    => Int
    -> (Integer -> k)
    -> (k -> Integer)
    -> Int
    -> [(AddrRange k, Int)]
    -> [Op k]
    -> Property
updatesAgree width toAddr fromAddr th rs ops = go rt0 (fromRIBWith th rt0) ops
  where
    rt0 = RT.fromList rs
    near k = map toAddr (filter (inWidth width) (edges width fromAddr k))
    go rt d [] =
        let fresh = fromRIBWith th rt
            packed = compact d
            qs =
                map toAddr (filter (inWidth width) (concatMap (edges width fromAddr . fst) (RT.toList rt ++ rs)))
                    ++ map (toAddr . (* 7919)) [0 .. 200]
         in conjoin
                [ counterexample (show q) (FIB.lookup q d === FIB.lookup q fresh Q..&&. FIB.lookup q packed === FIB.lookup q fresh)
                | q <- qs
                ]
    go rt d (o : os) =
        let rt' = applyOp rt o
            d' = FIB.update rt' [opKey o] d
         in counterexample (show o) (agrees width rt' d' (near (opKey o))) Q..&&. go rt' d' os

----------------------------------------------------------------

spec :: Spec
spec = do
    describe "lookup" $ modifyMaxSuccess (const 300) $ do
        prop "agrees with IPRTable for IPv4" $
            forAll genThreshold $ \th ->
                forAll (genTable 32 v4) $ \rs ->
                    let rt = RT.fromList rs
                     in forAll (probes 32 v4 fromV4 rs) $ agrees 32 rt (fromRIBWith th rt)
        prop "agrees with IPRTable for IPv6" $
            forAll genThreshold $ \th ->
                forAll (genTable 128 v6) $ \rs ->
                    let rt = RT.fromList rs
                     in forAll (probes 128 v6 fromV6 rs) $ agrees 128 rt (fromRIBWith th rt)
    describe "lookup (examples)" $ do
        it "finds nothing in an empty table" $ do
            FIB.lookup ("192.0.2.1" :: IPv4) (FIB.fromList [] :: FIB IPv4 Int) `shouldBe` Nothing
            FIB.lookup ("2001:db8::1" :: IPv6) (FIB.fromList [] :: FIB IPv6 Int) `shouldBe` Nothing
        it "uses the default route" $ do
            let d = FIB.fromList [("0.0.0.0/0", 1), ("10.0.0.0/8", 2)] :: FIB IPv4 Int
            FIB.lookup "10.1.1.1" d `shouldBe` Just 2
            FIB.lookup "192.0.2.1" d `shouldBe` Just 1
        it "covers the ends of the address space" $ do
            let rt4 = RT.fromList [("0.0.0.0/0", 1), ("255.255.255.255/32", 2), ("0.0.0.0/32", 3), ("255.255.0.0/16", 4)] :: RT.IPRTable IPv4 Int
                qs4 = ["0.0.0.0", "0.0.0.1", "255.254.255.255", "255.255.0.0", "255.255.255.254", "255.255.255.255"]
            forM_ [2, maxBound] $ \th ->
                map (`FIB.lookup` fromRIBWith th rt4) qs4 `shouldBe` [Just 3, Just 1, Just 1, Just 4, Just 4, Just 2]
            let rt6 = RT.fromList [("::/0", 1), ("ffff:ffff:ffff:ffff:ffff:ffff:ffff:ffff/128", 2), ("::/128", 3), ("ffff::/16", 4)] :: RT.IPRTable IPv6 Int
                qs6 = ["::", "::1", "fffe:ffff:ffff:ffff:ffff:ffff:ffff:ffff", "ffff::", "ffff:ffff:ffff:ffff:ffff:ffff:ffff:fffe", "ffff:ffff:ffff:ffff:ffff:ffff:ffff:ffff"]
            forM_ [2, maxBound] $ \th ->
                map (`FIB.lookup` fromRIBWith th rt6) qs6 `shouldBe` [Just 3, Just 1, Just 1, Just 4, Just 4, Just 2]
            -- Updates at the ends too.
            let rt4' = RT.delete "255.255.255.255/32" (RT.insert "255.255.255.0/24" 5 rt4)
                d4 = FIB.update rt4' ["255.255.255.255/32", "255.255.255.0/24"] (fromRIBWith 2 rt4)
            map (`FIB.lookup` d4) qs4 `shouldBe` [Just 3, Just 1, Just 1, Just 4, Just 5, Just 5]
            let rt6' = RT.delete "::/0" rt6
                d6 = FIB.update rt6' ["::/0"] (fromRIBWith 2 rt6)
            map (`FIB.lookup` d6) qs6 `shouldBe` [Just 3, Nothing, Nothing, Just 4, Just 4, Just 2]
        it "matches host routes" $ do
            let d4 = FIB.fromList [("10.0.0.0/8", 1), ("10.1.2.3/32", 2)] :: FIB IPv4 Int
            FIB.lookup "10.1.2.3" d4 `shouldBe` Just 2
            FIB.lookup "10.1.2.4" d4 `shouldBe` Just 1
            let d6 = FIB.fromList [("2001:db8::/32", 1), ("2001:db8::1/128", 2)] :: FIB IPv6 Int
            FIB.lookup "2001:db8::1" d6 `shouldBe` Just 2
            FIB.lookup "2001:db8::2" d6 `shouldBe` Just 1
        it "searches bits beyond 64 under second-level tables" $ do
            let rt =
                    RT.fromList
                        [ ("2001:db8::/32", 1)
                        , ("2001:db8:0:1:8000::/65", 2)
                        , ("2001:db8:0:1::/80", 3)
                        , ("2001:db8:0:1:ffff:ffff::/96", 4)
                        ]
                        :: RT.IPRTable IPv6 Int
                d = fromRIBWith 2 rt
                qs = ["2001:db8:0:1::1", "2001:db8:0:1:1::", "2001:db8:0:1:8000::1", "2001:db8:0:1:ffff:ffff::5", "2001:db8:0:2::"]
            map (`FIB.lookup` d) qs `shouldBe` map (\q -> RT.lookup (makeAddrRange q 128) rt) qs
            map (`FIB.lookup` d) qs `shouldBe` [Just 3, Just 1, Just 2, Just 4, Just 1]
        it "holds more ranges in a chunk than an entry" $ do
            let rs = [(makeAddrRange (v4 (0x0a000000 + i * 256)) 24, fromIntegral (i `mod` 3) :: Int) | i <- [0, 2 .. 254]]
                rt = RT.fromList (("10.0.0.0/16", 7) : rs)
                d = fromRIBWith maxBound rt
                qs = [v4 (0x0a000000 + i * 128) | i <- [0 .. 511]]
            map (`FIB.lookup` d) qs `shouldBe` map (\q -> RT.lookup (makeAddrRange q 32) rt) qs
        it "holds more distinct values than 16 bits" $ do
            let rs = [(makeAddrRange (v4 (0x0a000000 + i * 256)) 24, fromIntegral i) | i <- [0 .. 70000]]
                d = FIB.fromList rs :: FIB IPv4 Int
            FIB.lookup (v4 (0x0a000000 + 69999 * 256 + 7)) d `shouldBe` Just 69999
    describe "update" $ modifyMaxSuccess (const 100) $ do
        prop "stays consistent through inserts and deletes (IPv4)" $
            forAll genThreshold $ \th ->
                forAll (genTable 32 v4) $ \rs ->
                    forAll (genOps 32 v4 rs) $ updatesAgree 32 v4 fromV4 th rs
        prop "stays consistent through inserts and deletes (IPv6)" $
            forAll genThreshold $ \th ->
                forAll (genTable 128 v6) $ \rs ->
                    forAll (genOps 128 v6 rs) $ updatesAgree 128 v6 fromV6 th rs
        prop "applies a batch of changes at once" $
            forAll genThreshold $ \th ->
                forAll (genTable 32 v4) $ \rs ->
                    forAll (genOps 32 v4 rs) $ \ops ->
                        let rt0 = RT.fromList rs
                            rt1 = foldl applyOp rt0 ops
                            d = FIB.update rt1 (map opKey ops) (fromRIBWith th rt0)
                            qs = [v4 (x * 104729) | x <- [0 .. 2000]] ++ map (addr . opKey) ops
                         in agrees 32 rt1 d qs
        prop "keeps older versions intact when they are updated again" $
            forAll (genTable 32 v4) $ \rs ->
                forAll (genOps 32 v4 rs) $ \ops ->
                    let step (rt, d) o = let rt' = applyOp rt o in (rt', FIB.update rt' [opKey o] d)
                        rt0 = RT.fromList rs
                        chain = scanl step (rt0, FIB.fromRIB rt0) ops
                        -- Each branch starts from a version that is no longer the newest.
                        branches = zipWith step chain (reverse ops)
                        qs = [v4 (x * 104729) | x <- [0 .. 300]] ++ map (addr . opKey) ops
                     in foldr (seq . snd) () chain `seq`
                            foldr (seq . snd) () branches `seq`
                                conjoin [agrees 32 rt d qs | (rt, d) <- chain ++ branches]
        it "copies second-level tables on the way" $ do
            let rt0 = RT.fromList [("2001:db8::/32", 1), ("2001:db8:1::/48", 2)] :: RT.IPRTable IPv6 Int
                rt1 = RT.insert "2001:db8:1:2::/64" 3 rt0
                d0 = fromRIBWith 2 rt0
                d1 = FIB.update rt1 ["2001:db8:1:2::/64"] d0
                qs = ["2001:db8::1", "2001:db8:1::1", "2001:db8:1:2::1", "2001:db8:1:3::1"]
            map (`FIB.lookup` d0) qs `shouldBe` [Just 1, Just 2, Just 2, Just 2]
            map (`FIB.lookup` d1) qs `shouldBe` [Just 1, Just 2, Just 3, Just 2]
            -- The old version keeps its own table.
            dxDirectTable d0 ! 0x2001 `shouldNotBe` dxDirectTable d1 ! 0x2001
            usedSecondLevelTables (dxUsed d0) `shouldSatisfy` (> 0)
        it "updates several parts of one second-level table at once" $ do
            let rt0 = RT.fromList [("2001:db8::/32", 1), ("2001:db8:1::/48", 2), ("2001:db8:2::/48", 3)] :: RT.IPRTable IPv6 Int
                ks = ["2001:db8:1:2::/64", "2001:db8:2:3::/64", "2001:db8:1:2::/64"]
                rt1 = RT.insert "2001:db8:2:3::/64" 5 (RT.insert "2001:db8:1:2::/64" 4 rt0)
                d1 = FIB.update rt1 ks (fromRIBWith 2 rt0)
                qs = ["2001:db8::1", "2001:db8:1::1", "2001:db8:1:2::1", "2001:db8:2::1", "2001:db8:2:3::1"]
            map (`FIB.lookup` d1) qs `shouldBe` [Just 1, Just 2, Just 4, Just 3, Just 5]
        it "appends new values without disturbing other versions" $ do
            let rt0 = RT.fromList [("10.0.0.0/8", 1), ("10.1.0.0/16", 2)] :: RT.IPRTable IPv4 Int
                rt1 = RT.insert "10.4.0.0/16" 5 rt0
                rt2 = RT.insert "10.2.0.0/16" 3 rt1
                rt3 = RT.insert "10.3.0.0/16" 4 rt1
                -- d1 has room for values; d2 appends in place, d3 copies.
                d1 = FIB.update rt1 ["10.4.0.0/16"] (FIB.fromRIB rt0)
                d2 = FIB.update rt2 ["10.2.0.0/16"] d1
                d3 = FIB.update rt3 ["10.3.0.0/16"] d1
                qs = ["10.0.0.1", "10.1.0.1", "10.2.0.1", "10.3.0.1", "10.4.0.1"]
            -- All are built before any is looked up.
            mapM_ evaluate [d1, d2, d3]
            map (`FIB.lookup` d1) qs `shouldBe` [Just 1, Just 2, Just 1, Just 1, Just 5]
            map (`FIB.lookup` d2) qs `shouldBe` [Just 1, Just 2, Just 3, Just 1, Just 5]
            map (`FIB.lookup` d3) qs `shouldBe` [Just 1, Just 2, Just 1, Just 4, Just 5]
    describe "compact" $ do
        it "drops unused values and keeps lookups" $ do
            let rs = [(makeAddrRange (v4 (0x0a000000 + i * 256)) 24, fromIntegral i :: Int) | i <- [0 .. 99]]
                rt0 = RT.fromList rs
                rt1 = RT.fromList [(k, v + 1000) | (k, v) <- rs]
                d1 = FIB.update rt1 (map fst rs) (FIB.fromRIB rt0)
                d2 = compact d1
                qs = [v4 (0x0a000000 + i * 256 + 1) | i <- [0 .. 99]]
            M.size (dxValueIndices d1) `shouldBe` 200
            M.size (dxValueIndices d2) `shouldBe` 100
            map (`FIB.lookup` d2) qs `shouldBe` map Just [1000 .. 1099]
        it "compacts during updates when unused values pile up" $ do
            let t0 = FIB.withRIB (RT.fromList [("10.0.0.0/8", 0), ("10.1.0.0/16", 1)]) :: FIB.WithRIB IPv4 Int
                ts = scanl (\t v -> FIB.insert "10.1.0.0/16" v t) t0 [2 .. 3000]
                sizes = map (M.size . dxValueIndices . FIB.fib) ts
                t = last ts
            -- The values are renumbered at times instead of piling up.
            maximum sizes `shouldSatisfy` (< 1100)
            M.size (dxValueIndices (FIB.fib t)) `shouldSatisfy` (< 1100)
            map (`FIB.lookup` FIB.fib t) ["10.0.0.1", "10.1.0.1"] `shouldBe` [Just 0, Just 3000]
    describe "WithRIB" $ modifyMaxSuccess (const 100) $ do
        prop "applyChanges agrees with the changes one by one" $
            forAll (genTable 32 v4) $ \rs ->
                forAll (genOps 32 v4 rs) $ \ops ->
                    let t0 = FIB.withRIB (RT.fromList rs)
                        cs = [case o of Ins k v -> FIB.Insert k v; Del k -> FIB.Delete k | o <- ops]
                        t1 = FIB.applyChanges cs t0
                        t2 = foldl (\t o -> case o of Ins k v -> FIB.insert k v t; Del k -> FIB.delete k t) t0 ops
                        qs = [v4 (x * 104729) | x <- [0 .. 2000]] ++ map (addr . opKey) ops
                     in RT.toList (FIB.rib t1) === RT.toList (FIB.rib t2)
                            Q..&&. map (`FIB.lookup` FIB.fib t1) qs === map (`FIB.lookup` FIB.fib t2) qs
