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
    defaultLimits,
    fromIPRTableWith,
 )
import Data.Word
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck hiding ((.&.))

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

build :: Either PoptrieError (Poptrie k a) -> Poptrie k a
build = either (error . show) id

-- Builds with the given limits, and reports only success or the error.
withLimits :: Limits -> [(AddrRange IPv4, Int)] -> Either PoptrieError ()
withLimits lim rs = () <$ fromIPRTableWith lim (RT.fromList rs)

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
