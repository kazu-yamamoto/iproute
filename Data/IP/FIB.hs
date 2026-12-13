-- |
-- A forwarding table (FIB): a read-only routing table for fast
-- longest-prefix match, built from a t'RIB' ("Data.IP.RIB").
--
-- Use a t'RIB' as the routing table, which is updated, and a t'FIB' built
-- from it for lookups.  Compared with the t'RIB', lookups are
-- much faster and the table is much smaller, and it puts little load on
-- the garbage collector since it is made of a few unboxed arrays.
-- It has a fixed cost, though: a direct table of 64K entries (256 KB),
-- however few the routes are.  For a few routes, an access list for
-- instance, a t'RIB' is much smaller and fast enough.
--
-- The current implementation is
-- <https://doi.org/10.1145/2378956.2378961 DXR> (Zec, Rizzo and Mikuc,
-- 2012): the top 16 bits of an address index a direct table, and below an
-- entry the address ranges of the routes are found by binary search, with
-- second-level tables of 8 bits for dense chunks.  The implementation may
-- change; the API stays.
--
-- >>> :set -XOverloadedStrings
-- >>> let f = fromList [("10.0.0.0/8", 'a'), ("10.1.0.0/16", 'b')] :: FIB IPv4 Char
-- >>> lookup "10.1.2.3" f
-- Just 'b'
-- >>> lookup "10.2.3.4" f
-- Just 'a'
-- >>> lookup "192.0.2.1" f
-- Nothing
--
-- Equal values are shared in the table, so the fewer distinct values there
-- are (say, next hops), the smaller it gets.
--
-- When routes change, a t'WithRIB' keeps the RIB and the FIB together and
-- rebuilds only the part of the FIB that the change affects:
--
-- >>> let t0 = withRIB (RT.fromList [("10.0.0.0/8", 'a')]) :: WithRIB IPv4 Char
-- >>> let t1 = insert "10.1.0.0/16" 'b' t0
-- >>> lookup "10.1.2.3" (fib t1)
-- Just 'b'
-- >>> lookup "10.1.2.3" (fib (delete "10.1.0.0/16" t1))
-- Just 'a'
-- >>> let t2 = applyChanges [Insert "10.1.0.0/16" 'b', Insert "10.2.0.0/16" 'c', Delete "10.0.0.0/8"] t0
-- >>> map (`lookup` fib t2) ["10.1.2.3", "10.2.3.4", "10.3.4.5"]
-- [Just 'b',Just 'c',Nothing]
--
-- Older versions stay valid.  Updating the newest one is cheaper, since it
-- appends to the arrays it shares with them, while an older one copies them.
module Data.IP.FIB (
    -- * FIB
    FIB,
    FIBKey,
    fromRIB,
    fromList,
    lookup,

    -- * Pairing RIB and FIB
    WithRIB,
    withRIB,
    rib,
    fib,
    insert,
    delete,
    Change (..),
    applyChanges,

    -- * Low-level update
    update,
) where

import qualified Data.List as L
import Prelude hiding (lookup)

import Data.IP.Range
import Data.IP.FIB.DXR
import Data.IP.RIB (RIB)
import qualified Data.IP.RouteTable.Internal as RT

-- $setup
-- >>> import Data.IP
-- >>> import qualified Data.IP.RouteTable as RT
-- >>> import Prelude hiding (lookup)

-- | A t'RIB' together with a t'FIB' built from it.
--
--   Updating a t'FIB' needs the new t'RIB' and every prefix that changed
--   ('update'), and a mistake there silently gives a wrong t'FIB'.  A
--   t'WithRIB' keeps the two in step instead: change it only with 'insert',
--   'delete' and 'applyChanges', and look up in 'fib'.  Its API does not
--   depend on how the t'FIB' is implemented.
data WithRIB k a = WithRIB
    { rib :: RIB k a
    -- ^ The routes.
    , fib :: FIB k a
    -- ^ The table for lookups.
    }

-- | Pairing a t'RIB' with a t'FIB' built from it.
withRIB :: (FIBKey k, Ord a) => RIB k a -> WithRIB k a
withRIB r = WithRIB r (fromRIB r)

-- | Inserting a route, updating only the part of the t'FIB' it affects.
insert :: (FIBKey k, Ord a) => AddrRange k -> a -> WithRIB k a -> WithRIB k a
insert k v (WithRIB r f) = WithRIB r' (update r' [k] f)
  where
    r' = RT.insert k v r

-- | Deleting a route, updating only the part of the t'FIB' it affects.
delete :: (FIBKey k, Ord a) => AddrRange k -> WithRIB k a -> WithRIB k a
delete k (WithRIB r f) = WithRIB r' (update r' [k] f)
  where
    r' = RT.delete k r

-- | A change to a t'WithRIB'.
data Change k a
    = -- | Inserting a route, replacing the value of the same prefix.
      Insert (AddrRange k) a
    | -- | Deleting a route.
      Delete (AddrRange k)
    deriving (Eq, Show)

-- | Applying changes in order, updating the t'FIB' once.
--
--   Rebuilding the t'FIB' from the t'RIB' with 'fromRIB' takes time in
--   proportion to the whole table (about 0.2 s for a million IPv4 routes),
--   while this rebuilds only the parts the changes affect (some 0.02 ms a
--   route), so it suits routes that keep changing, such as BGP updates.
--   For a change of most of the table, a full reload for instance,
--   'withRIB' is faster.  Now and then, an update also compacts the
--   t'FIB', which takes longer; see 'update'.
--
--   Compared with 'insert' and 'delete' one by one, the batch yields a
--   single new t'FIB', so lookups never see the changes half applied (a
--   route replaced by more specific ones, say), and the new values are
--   registered at once.
applyChanges :: (FIBKey k, Ord a) => [Change k a] -> WithRIB k a -> WithRIB k a
applyChanges cs (WithRIB r f) = WithRIB r' (update r' (map key cs) f)
  where
    r' = L.foldl' apply r cs
    apply t (Insert k v) = RT.insert k v t
    apply t (Delete k) = RT.delete k t
    key (Insert k _) = k
    key (Delete k) = k
