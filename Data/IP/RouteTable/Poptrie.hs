-- |
-- Poptrie (Asai and Ohara, SIGCOMM 2015): a read-only routing table for
-- fast longest-prefix match, built from an 'IPRTable'.
--
-- Use 'IPRTable' as the RIB, which is updated, and a t'Poptrie' built from
-- it as the FIB, which is looked up.  Compared with 'IPRTable', lookups are
-- much faster and the table is much smaller, and it puts little load on the
-- garbage collector since it is made of a few unboxed arrays.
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
--
-- When routes change, a t'Table' keeps the RIB and the FIB together and
-- rebuilds only the part of the FIB that the change affects:
--
-- >>> let t0 = fromRIB (RT.fromList [("10.0.0.0/8", 'a')]) :: Either PoptrieError (Table IPv4 Char)
-- >>> let t1 = t0 >>= insert "10.1.0.0/16" 'b'
-- >>> lookup "10.1.2.3" . fib <$> t1
-- Right (Just 'b')
-- >>> lookup "10.1.2.3" . fib <$> (t1 >>= delete "10.1.0.0/16")
-- Right (Just 'a')
-- >>> let t2 = t0 >>= applyChanges [Insert "10.1.0.0/16" 'b', Insert "10.2.0.0/16" 'c', Delete "10.0.0.0/8"]
-- >>> (\t -> map (`lookup` fib t) ["10.1.2.3", "10.2.3.4", "10.3.4.5"]) <$> t2
-- Right [Just 'b',Just 'c',Nothing]
--
-- Older versions stay valid.  Updating the newest one is cheaper, since it
-- appends to the arrays it shares with them, while an older one copies them.
module Data.IP.RouteTable.Poptrie (
    -- * Poptrie
    Poptrie,
    PoptrieKey,
    PoptrieError (..),
    fromIPRTable,
    fromList,
    lookup,

    -- * RIB and FIB
    Table,
    fromRIB,
    rib,
    fib,
    insert,
    delete,
    Change (..),
    applyChanges,

    -- * Updating a Poptrie directly
    update,
) where

import Data.IP.RouteTable.Poptrie.Internal
import Prelude ()

-- $setup
-- >>> import Data.IP
-- >>> import qualified Data.IP.RouteTable as RT
-- >>> import Prelude hiding (lookup)
