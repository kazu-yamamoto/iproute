module Data.IP.Op where

import Data.IP.Addr
import Data.IP.Mask
import Data.IP.Range

----------------------------------------------------------------

-- |
--
-- >>> toIPv4 [127,0,2,1] `masked` intToMask 7
-- 126.0.0.0
class Eq a => Addr a where
    -- |
    --       The 'masked' function takes an 'Addr' and a contiguous
    --       mask and returns a masked 'Addr'.
    masked :: a -> a -> a

    -- |
    --
    --       The 'intToMask' function takes an 'Int' representing the number of bits to
    --       be set in the returned contiguous mask. When this integer is positive the
    --       bits will be starting from the MSB and from the LSB otherwise.
    --
    --       >>> intToMask 16 :: IPv4
    --       255.255.0.0
    --
    --       >>> intToMask (-16) :: IPv4
    --       0.0.255.255
    --
    --       >>> intToMask 16 :: IPv6
    --       ffff::
    --
    --       >>> intToMask (-16) :: IPv6
    --       ::ffff
    intToMask :: Int -> a

    -- | The number of bits of the address. The argument is not evaluated.
    addrBits :: a -> Int

instance Addr IPv4 where
    masked = maskedIPv4
    intToMask = maskIPv4
    addrBits _ = 32

instance Addr IPv6 where
    masked = maskedIPv6
    intToMask = maskIPv6
    addrBits _ = 128

----------------------------------------------------------------

-- |
--   The >:> operator takes two t'AddrRange'. It returns 'True' if
--   the first t'AddrRange' contains the second t'AddrRange'. Otherwise,
--   it returns 'False'.
--
-- >>> makeAddrRange ("127.0.2.1" :: IPv4) 8 >:> makeAddrRange "127.0.2.1" 24
-- True
-- >>> makeAddrRange ("127.0.2.1" :: IPv4) 24 >:> makeAddrRange "127.0.2.1" 8
-- False
-- >>> makeAddrRange ("2001:DB8::1" :: IPv6) 16 >:> makeAddrRange "2001:DB8::1" 32
-- True
-- >>> makeAddrRange ("2001:DB8::1" :: IPv6) 32 >:> makeAddrRange "2001:DB8::1" 16
-- False
(>:>) :: Addr a => AddrRange a -> AddrRange a -> Bool
{-# SPECIALIZE (>:>) :: AddrRange IPv4 -> AddrRange IPv4 -> Bool #-}
{-# SPECIALIZE (>:>) :: AddrRange IPv6 -> AddrRange IPv6 -> Bool #-}
a >:> b = mlen a <= mlen b && (addr b `masked` mask a) == addr a

-- |
--   The 'mask' function returns a contiguous mask from t'AddrRange'.
--   It is computed from 'mlen'.
--
-- >>> mask ("192.0.2.0/24" :: AddrRange IPv4)
-- 255.255.255.0
-- >>> mask ("2001:db8::/32" :: AddrRange IPv6)
-- ffff:ffff::
mask :: Addr a => AddrRange a -> a
mask = intToMask . mlen
{-# INLINE mask #-}

-- |
--   The 'isMatchedTo' function takes an 'Addr' address and an t'AddrRange',
--   and returns 'True' if the range contains the address.
--
-- >>> ("127.0.2.0" :: IPv4) `isMatchedTo` makeAddrRange "127.0.2.1" 24
-- True
-- >>> ("127.0.2.0" :: IPv4) `isMatchedTo` makeAddrRange "127.0.2.1" 32
-- False
-- >>> ("2001:DB8::1" :: IPv6) `isMatchedTo` makeAddrRange "2001:DB8::1" 32
-- True
-- >>> ("2001:DB8::" :: IPv6) `isMatchedTo` makeAddrRange "2001:DB8::1" 128
-- False
isMatchedTo :: Addr a => a -> AddrRange a -> Bool
{-# SPECIALIZE isMatchedTo :: IPv4 -> AddrRange IPv4 -> Bool #-}
{-# SPECIALIZE isMatchedTo :: IPv6 -> AddrRange IPv6 -> Bool #-}
isMatchedTo a r = a `masked` mask r == addr r

-- |
--   The 'makeAddrRange' function takes an 'Addr' address and a mask
--   length. It creates a bit mask from the mask length and masks
--   the 'Addr' address, then returns t'AddrRange' made of them.
--   A mask length out of range is clamped to it: a negative length
--   gives the whole address space.  Use 'addrRange' for a mask length
--   that may be out of range, such as one taken from untrusted input.
--
-- >>> makeAddrRange (toIPv4 [127,0,2,1]) 8
-- 127.0.0.0/8
-- >>> makeAddrRange (toIPv6 [0x2001,0xDB8,0,0,0,0,0,1]) 8
-- 2000::/8
-- >>> makeAddrRange (toIPv4 [127,0,2,1]) 40
-- 127.0.2.1/32
-- >>> makeAddrRange (toIPv4 [127,0,2,1]) (-1)
-- 0.0.0.0/0
makeAddrRange :: Addr a => a -> Int -> AddrRange a
{-# SPECIALIZE makeAddrRange :: IPv4 -> Int -> AddrRange IPv4 #-}
{-# SPECIALIZE makeAddrRange :: IPv6 -> Int -> AddrRange IPv6 #-}
makeAddrRange ad len0 = AddrRange adr len
  where
    len = max 0 $ min (addrBits ad) len0
    msk = intToMask len
    adr = ad `masked` msk

-- |
--   Like 'makeAddrRange', but returns 'Nothing' if the mask length is
--   out of range instead of clamping it.
--
-- >>> addrRange (toIPv4 [192,0,2,1]) 24
-- Just 192.0.2.0/24
-- >>> addrRange (toIPv4 [192,0,2,1]) 33
-- Nothing
-- >>> addrRange (toIPv4 [192,0,2,1]) (-1)
-- Nothing
-- >>> addrRange (toIPv6 [0x2001,0xDB8,0,0,0,0,0,1]) 128
-- Just 2001:db8::1/128
--
-- @since 1.8.2
addrRange :: Addr a => a -> Int -> Maybe (AddrRange a)
addrRange ad len
    | len < 0 || len > addrBits ad = Nothing
    | otherwise = Just $ makeAddrRange ad len
{-# INLINE addrRange #-}

-- | Convert an IPv4 range to the IPv4-mapped IPv6 range.
ipv4RangeToIPv6 :: AddrRange IPv4 -> AddrRange IPv6
ipv4RangeToIPv6 range =
    makeAddrRange (ipv4ToIPv6 ip) (masklen + 96)
  where
    (ip, masklen) = addrRangePair range

-- |
--   The 'addrRangePair' function takes an t'AddrRange' and
--   returns the network address and the mask length.
--
-- >>> addrRangePair ("127.0.0.0/8" :: AddrRange IPv4)
-- (127.0.0.0,8)
-- >>> addrRangePair ("2000::/8" :: AddrRange IPv6)
-- (2000::,8)
addrRangePair :: AddrRange a -> (a, Int)
addrRangePair (AddrRange adr len) = (adr, len)
