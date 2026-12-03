/* Exact bytes used by the compact region that contains closure `p`.
 *
 * compactSize# only reports whole allocated blocks, so the delta around a
 * single compactAdd is 0 or a full block. Walking the region's block chain
 * and reading each block's free pointer (the nursery's is `str->hp`) gives
 * the real allocation high-water mark, so per-entry sizes are exact.
 *
 * Safe without synchronisation only while the caller holds the arena's
 * Haskell-side lock (no concurrent compactAdd). Compact regions never move,
 * so the address stays valid across GC. Layout per GHC 9.8.4 rts/sm/CNF.{c,h}.
 */
#include "Rts.h"

StgWord hs_inmem_arena_used_bytes(StgClosure *p)
{
    p = UNTAG_CLOSURE(p);
    bdescr *bd = Bdescr((StgPtr)p);
    if (bd->blocks == 0) bd = bd->link;              /* objectGetCompactBlock */
    StgCompactNFData *str = ((StgCompactNFDataBlock *)bd->start)->owner;
    StgCompactNFDataBlock *b =                        /* compactGetFirstBlock */
        (StgCompactNFDataBlock *)((W_)str - sizeof(StgCompactNFDataBlock));
    W_ used = 0;
    for (; b != NULL; b = b->next) {
        bdescr *bdb = Bdescr((StgPtr)b);
        StgPtr end = (b == str->nursery) ? str->hp : bdb->free;
        used += (W_)end - (W_)bdb->start;
    }
    return used;
}

/* Whether the RTS runs the nonmoving collector (+RTS --nonmoving-gc).
 * Compact regions that become unreachable while other threads hold pointers
 * into them crash the nonmoving GC on GHC 9.8.4 and 9.10.3 (RTS internal
 * error "mark_closure: unimplemented/strange closure type", or SIGBUS), so
 * the cache does not use arenas under it. Not exposed by GHC.RTS.Flags. */
StgWord hs_inmem_rts_uses_nonmoving(void)
{
    return RtsFlags.GcFlags.useNonmoving ? 1 : 0;
}
