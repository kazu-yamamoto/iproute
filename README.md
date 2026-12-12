![GitHub Actions status](https://github.com/kazu-yamamoto/iproute/workflows/Haskell%20CI/badge.svg)

# Haskell library for IP addresses and IP routing tables

This library handles both IPv4 and IPv6 addresses and ranges (`Data.IP`).

It provides two kinds of routing tables for longest-prefix match:

- `Data.IP.RIB` (also `Data.IP.RouteTable`): a routing table that can be
  updated, a finite map (or an associative array) based on the longest
  match. Its algorithm is described in
  "[Radish -- A Simple Routing Table Structure for CIDR](https://mew.org/~kazu/doc/paper/radish.pdf)".
- `Data.IP.FIB`: a compact, read-only forwarding table built from a RIB
  for fast lookups. It is currently based on
  [DXR](https://doi.org/10.1145/2378956.2378961), and can be updated
  incrementally along with its RIB.
