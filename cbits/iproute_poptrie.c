/* Node walk of Data.IP.RouteTable.Poptrie; returns the leaf (value index
   + 1, or 0).  On x86-64 POPCNT is used only when the CPU has it, chosen at
   run time; never enable it with a compiler flag. */

#include <stdint.h>

#define DP_BITS 18

static inline unsigned chunk(uint64_t hi, uint64_t lo, int d) {
    if (d + 6 <= 64) return (unsigned)((hi << d) >> 58);
    if (d >= 64) return (unsigned)((lo << (d - 64)) >> 58);
    return (unsigned)(((hi << d) >> 58) | (lo >> (122 - d)));
}

#define WALK_ARGS const uint64_t *nodes, const uint32_t *leaves, \
                  uint64_t hi, uint64_t lo, uint64_t n

#define WALK_BODY                                                        \
    for (int off = DP_BITS;; off += 6) {                                 \
        unsigned i = chunk(hi, lo, off);                                 \
        const uint64_t *nd = nodes + 3 * n;                              \
        uint64_t msk = (2ULL << i) - 1, bases = nd[2];                   \
        if ((nd[0] >> i) & 1)                                            \
            n = (bases >> 32) + __builtin_popcountll(nd[0] & msk) - 1;  \
        else                                                             \
            return leaves[(bases & 0xffffffffu)                          \
                          + __builtin_popcountll(nd[1] & msk) - 1];      \
    }

#if defined(__x86_64__)

#include <cpuid.h>

/* The generic version must not use POPCNT even if the compiler's default
   target has it (e.g. x86-64-v2 on RHEL 9). */
__attribute__((target("popcnt")))
static uint32_t walk_popcnt(WALK_ARGS) { WALK_BODY }

__attribute__((target("no-popcnt")))
static uint32_t walk_generic(WALK_ARGS) { WALK_BODY }

static uint32_t walk_resolve(WALK_ARGS);
static uint32_t (*walk_impl)(WALK_ARGS) = walk_resolve;

/* Picks the version on the first call; racing threads store the same. */
static uint32_t walk_resolve(WALK_ARGS) {
    unsigned a, b, c, d;
    int has = __get_cpuid(1, &a, &b, &c, &d) && (c & bit_POPCNT);
    uint32_t (*f)(WALK_ARGS) = has ? walk_popcnt : walk_generic;
    __atomic_store_n(&walk_impl, f, __ATOMIC_RELAXED);
    return f(nodes, leaves, hi, lo, n);
}

uint32_t iproute_poptrie_walk(WALK_ARGS) {
    return __atomic_load_n(&walk_impl, __ATOMIC_RELAXED)(nodes, leaves, hi, lo, n);
}

#else

/* Elsewhere the compiler picks the best popcount for the target,
   e.g. cnt + addv on AArch64. */
uint32_t iproute_poptrie_walk(WALK_ARGS) { WALK_BODY }

#endif
