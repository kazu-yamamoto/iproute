-- |
-- Poptrie (Asai and Ohara, SIGCOMM 2015): a read-only routing table for
-- fast longest-prefix match, built from an 'IPRTable'.
--
-- Use 'IPRTable' as the RIB, which is updated, and build a t'Poptrie' from
-- it as the FIB, which is looked up.  A t'Poptrie' cannot be updated: build
-- it again when the 'IPRTable' changes.  Compared with 'IPRTable', lookups
-- are much faster and the table is much smaller, and it puts little load
-- on the garbage collector since it is made of a few unboxed arrays.
--
-- >>> :set -XOverloadedStrings
-- >>> let pt = fromList [("10.0.0.0/8", 'a'), ("10.1.0.0/16", 'b')] :: Either PoptrieError (Poptrie IPv4 Char)
-- >>> lookup "10.1.2.3" <$> pt
-- Right (Just 'b')
-- >>> lookup "10.2.3.4" <$> pt
-- Right (Just 'a')
-- >>> lookup "192.0.2.1" <$> pt
-- Right Nothing
--
-- Equal values are shared in the table, so the fewer distinct values there
-- are (say, next hops), the smaller and faster it gets.  Building fails
-- with 'PoptrieError' only when the table outgrows the 32-bit indices of
-- the layout, which takes tens of millions of routes at the very least.
module Data.IP.RouteTable.Poptrie (
    Poptrie,
    PoptrieKey,
    PoptrieError (..),
    fromIPRTable,
    fromList,
    lookup,
) where

import Data.IP.RouteTable.Poptrie.Internal
import Prelude ()

-- $setup
-- >>> import Data.IP
-- >>> import Prelude hiding (lookup)
