<p align="center">
  <img src="docs/images/iproute.svg" alt="iproute" height="160">
</p>

![GitHub Actions status](https://github.com/kazu-yamamoto/iproute/workflows/Haskell%20CI/badge.svg)

# Haskell library for IP addresses and IP routing tables

This library handles both IPv4 and IPv6 addresses and ranges (`Data.IP`).

It provides two kinds of routing tables for longest-prefix match:

- `Data.IP.RIB` (also `Data.IP.RouteTable`): a routing table that can be
  updated, based on Radish, a kind of PATRICIA tree.  It looks up the
  value of the longest range that contains a given address.  Its algorithm
  is described in
  "[Radish -- A Simple Routing Table Structure for CIDR](https://mew.org/~kazu/doc/paper/radish.pdf)".
- `Data.IP.FIB`: a compact, read-only forwarding table built from a RIB
  for fast lookups. It is currently based on
  [DXR](https://doi.org/10.1145/2378956.2378961), and can be updated
  incrementally along with its RIB.

## Performance

Measured on an Apple M4 with GHC 9.12.4, using the CAIDA RouteViews
prefix-to-AS data of 2026-12-08 as routes.

IPv4 (1,176,547 routes):

| | Radish (RIB) | DXR (FIB) | Poptrie |
|---|---|---|---|
| Memory | 33.6 MB | 2.28 MB | 4.86 MB |
| Build | – | 0.17 s | 0.39 s |
| Lookup (random addresses) | 276 ns | 14.2 ns | 12.0 ns |
| Lookup (addresses in routes) | 852 ns | 17.6 ns | 10.1 ns |
| Update (median) | 0.001 ms | 0.017 ms | 0.027 ms |
| Update (max) | 0.016 ms | 0.49 ms | – |

IPv6 (274,083 routes):

| | Radish (RIB) | DXR (FIB) | Poptrie |
|---|---|---|---|
| Memory | 14.5 MB | 1.40 MB | 4.39 MB |
| Build | – | 0.05 s | 0.13 s |
| Lookup (random addresses) | 29.6 ns | 3.5 ns | 3.1 ns |
| Lookup (addresses in routes) | 538 ns | 23.9 ns | 25.7 ns |
| Update (median) | 0.001 ms | 0.019 ms | 0.025 ms |
| Update (max) | 0.008 ms | 2.2 ms | – |

- Lookups are per address: the minimum of 5 runs over 2 million
  addresses (3 runs over 200,000 for Radish, including the conversion
  of an address to a range).
- Memory of Radish is the heap in use; for the others it is the size of
  their arrays.
- An update deletes a route and inserts it again; that of DXR includes
  the update of its RIB.
- Poptrie is shown for reference only: it is patented and is not
  included in this library.
