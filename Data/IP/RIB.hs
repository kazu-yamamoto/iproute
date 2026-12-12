-- |
--   The same as "Data.IP.RouteTable", named to pair with "Data.IP.FIB":
--   a routing table (RIB) to update, from which a FIB is built for fast
--   lookups.
module Data.IP.RIB (
    RIB,
    module Data.IP.RouteTable,
) where

import Data.IP.RouteTable

-- | Another name for 'IPRTable', to pair with t'Data.IP.FIB.FIB'.
type RIB = IPRTable
