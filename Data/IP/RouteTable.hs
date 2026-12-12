-- |
--   IP routing table, a
--   <https://mew.org/~kazu/doc/paper/radish.pdf Radish> tree of 'Data.IP.AddrRange' for
--   longest-prefix match on IPv4 and IPv6.  Radish is a kind of
--   TRIE with one-way branching removed, as PATRICIA is,
--   and each node keeps the route of its prefix.
--
--   This module is kept for compatibility.  New code should import
--   "Data.IP.RIB", which provides the same API with t'Data.IP.RIB.RIB'
--   as another name for 'IPRTable', and use "Data.IP.FIB" for fast lookups.
module Data.IP.RouteTable (
    -- * Documentation

    -- ** Routable class
    Routable (..),

    -- ** Type for IP routing table
    IPRTable,

    -- ** Functions to manipulate an IP routing table
    empty,
    insert,
    delete,
    I.lookup,
    I.lookupKeyValue,
    I.lookupAll,
    findMatch,
    fromList,
    toList,
    foldlWithKey,
    foldrWithKey,
) where

import Data.IP.RouteTable.Internal as I
