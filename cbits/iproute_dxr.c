/* The search of Data.IP.RouteTable.Dxr below a direct table entry;
   returns the value index + 1, or 0.  See Data/IP/RouteTable/Dxr/Internal.hs
   for the layout. */

#include <stddef.h>
#include <stdint.h>

#define DIRECT_TABLE_BITS 16
#define SECOND_LEVEL_BITS 8

/* The last range whose start is at most the key; the first start is the
   start of the chunk, so there is one. */

static inline uint32_t bs16(const uint32_t *r, uint32_t base, uint32_t n, uint32_t key) {
    const uint32_t *p = r + base;
    uint32_t k = (key << 16) | 0xffff;
    while (n > 1) {
        uint32_t h = n >> 1;
        p = (p[h] <= k) ? p + h : p;
        n -= h;
    }
    return *p & 0xffff;
}

static inline uint32_t bs32(const uint64_t *r, uint32_t base, uint32_t n, uint64_t key) {
    const uint64_t *p = r + base;
    uint64_t k = (key << 32) | 0xffffffff;
    while (n > 1) {
        uint32_t h = n >> 1;
        p = (p[h] <= k) ? p + h : p;
        n -= h;
    }
    return (uint32_t)*p;
}

static inline uint32_t bs64(const uint64_t *s, const uint32_t *v, uint32_t base, uint32_t n, uint64_t key) {
    const uint64_t *p = s + base;
    while (n > 1) {
        uint32_t h = n >> 1;
        p = (p[h] <= key) ? p + h : p;
        n -= h;
    }
    return v[p - s];
}

static inline uint32_t bs128(const uint64_t *s, const uint32_t *v, uint32_t base, uint32_t n, uint64_t hi, uint64_t lo) {
    size_t i = base;
    while (n > 1) {
        uint32_t h = n >> 1;
        uint64_t sh = s[2 * (i + h)], sl = s[2 * (i + h) + 1];
        i = (sh < hi || (sh == hi && sl <= lo)) ? i + h : i;
        n -= h;
    }
    return v[i];
}

uint32_t iproute_dxr_walk(const uint32_t *l2, const uint64_t *big,
                          const uint32_t *r16, const uint64_t *r32,
                          const uint64_t *s64, const uint32_t *v64,
                          const uint64_t *s128, const uint32_t *v128,
                          uint32_t e, uint64_t hi, uint64_t lo) {
    unsigned dep = DIRECT_TABLE_BITS;
    for (;;) {
        if (e & 0x80000000u) return e & 0x7fffffffu;
        /* The 64 bits after the depth, which is from 16 to 56. */
        uint64_t top = (hi << dep) | (lo >> (64 - dep));
        uint32_t kind = e >> 28, n, base;
        if (kind == 4) {
            e = l2[((size_t)(e & 0x0fffffffu) << SECOND_LEVEL_BITS) | (size_t)(top >> (64 - SECOND_LEVEL_BITS))];
            dep += SECOND_LEVEL_BITS;
            continue;
        }
        if (kind == 5) {
            uint64_t b = big[e & 0x0fffffffu];
            kind = (uint32_t)(b >> 61);
            n = (uint32_t)(b >> 32) & 0x1fffffffu;
            base = (uint32_t)b;
        } else {
            n = ((e >> 21) & 0x7f) + 1;
            base = e & 0x1fffff;
        }
        switch (kind) {
        case 0: return bs16(r16, base, n, (uint32_t)(top >> 48));
        case 1: return bs32(r32, base, n, top >> 32);
        case 2: return bs64(s64, v64, base, n, top);
        default: return bs128(s128, v128, base, n, hi, lo);
        }
    }
}
