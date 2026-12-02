/*
 * %CopyrightBegin%
 *
 * SPDX-License-Identifier: Apache-2.0
 *
 * %CopyrightEnd%
 */

/*
 * Windowed old generation (MC2-style), opt-in per process.
 *
 * Included by erl_gc.c so that it can use the collector's static helpers.
 *
 * The old generation lives in one reserved address range and is bump
 * allocated by promotion exactly like the stock old heap. The minor
 * collector's "is this pointer old" test is therefore unchanged. The range
 * is divided into fixed power-of-two windows that are released as holes
 * once their live data has been evacuated.
 *
 * A cycle runs in slices piggybacked on minor collections:
 *
 *   MARK   Snapshot the roots and the young heap, then mark the part of
 *          the old generation below the snapshot (S) incrementally. Heap
 *          terms never change after promotion, so no write barrier is
 *          needed: anything in S that becomes reachable later was
 *          reachable from the snapshot.
 *   SWEEP  Release dead off-heap objects, pick mostly-dead windows and
 *          split them into evacuation groups, overwrite dead objects in
 *          the remaining windows with fillers, and record the slots that
 *          point into candidate windows. Promotion and evacuation only
 *          ever write above the snapshot, so that range is scanned
 *          instead of maintaining a barrier.
 *   EVAC   Evacuate one group per slice to the top of the old generation
 *          and release its windows.
 *
 * Every non-filler object in mapped memory only points to mapped memory,
 * so linear walkers stay safe as long as they skip released windows (see
 * erts_mc2_next_range()).
 */

#if !defined(__WIN32__)
#  include <sys/mman.h>
#  define ERTS_MC2_SUPPORTED 1
#endif

typedef struct erts_mc2 ErtsMc2;

#define MC2_ACTIVE(p) ((p)->mc2 && (p)->old_heap && (p)->old_heap == (p)->mc2->base)

#ifdef ERTS_MC2_SUPPORTED

#define MC2_FREED   (1u << 0)
#define MC2_CAND    (1u << 1)
#define MC2_COVERED (1u << 2)   /* head covered by a live object of an earlier window */

#define MC2_SB_TAG  ((UWord) 1)

typedef struct {
    Uint32 flags;
    Uint32 group;
    Uint32 live;
    Uint32 cover_owner;
    Eterm *cover_end;
    UWord *marks;
} Mc2Win;

typedef struct {
    UWord *v;
    Uint n, cap;
} Mc2Vec;

typedef enum { MC2_IDLE, MC2_MARK, MC2_SWEEP, MC2_EVAC } Mc2Phase;

#define MC2_STATS(F)                                                    \
    F(cycles) F(aborted) F(resets) F(marked_words) F(swept_words)       \
    F(released_windows) F(evacuated_windows) F(copied_words)            \
    F(remset_slots) F(groups) F(slices) F(slice_ns) F(max_slice_ns)     \
    F(max_snapshot_ns) F(max_finish_ns) F(max_evac_ns)                  \
    F(dead_offheap) F(fallback_majors)                                  \
    F(mark_ns) F(sweep_ns) F(evac_ns) F(snapshot_words)                 \
    F(evac_batches) F(evac_young_words) F(evac_s2_words) F(sweep_s2_words) \
    F(sweep_s2_ns) F(offheap_ns)

typedef struct {
#define MC2_STAT_FIELD(N) Uint64 N;
    MC2_STATS(MC2_STAT_FIELD)
#undef MC2_STAT_FIELD
} Mc2Stats;

struct erts_mc2 {
    Eterm *base, *limit;
    Uint shift, wwords;
    Mc2Win *win;
    Uint nwin;
    Uint freed;
    int collect;
    Mc2Phase phase;
    Eterm *snap;
    Uint sweep_win;
    Eterm *s2_cursor;
    Mc2Vec gray;      /* FIFO from gray_head, which matches the copy order */
    Uint gray_head;
    Mc2Vec *rs;
    struct erl_off_heap_header **oh_group;  /* live off-heap headers per group */
    Uint *glive;                            /* live words per group */
    struct erl_off_heap_header **oh_cursor;
    int oh_done;
    Uint ngroups, next_group;
    Uint trigger;
    Uint headroom;    /* growth allowed between cycles */
    Uint lazy;        /* headroom multiplier, raised while cycles reclaim little */
    Uint cyc_used, cyc_freed;
    Uint64 cyc_copied;
    Mc2Stats st;
};

static struct {
    Uint live_pct;
    Uint group_words;
    Uint work_factor;
    Uint min_work;
    Uint grow_pct;
    Uint max_work;
    Uint64 region_words;
    Uint auto_min_words;
    Uint auto_window_words;
    Uint frag_pct;    /* old-generation size bound, relative to live data */
} mc2_conf = {30, 1 << 17, 4, 1 << 14, 50, 1 << 19, (Uint64) 1 << 33, 0, 1 << 15, 200};

#define MC2_MAX_LIVE_PCT 75

typedef struct {
    ErtsMc2 *m;
    Eterm *snap;
    Uint glo, ghi;    /* groups being evacuated */
    Uint src_group;   /* sweep: group of the window being swept, 0 if none */
    int record;
    Eterm *top;       /* evacuation destination */
} Mc2Ctx;

static ERTS_INLINE Uint
mc2_widx(const ErtsMc2 *m, const Eterm *ptr)
{
    return (Uint) (ptr - m->base) >> m->shift;
}

static ERTS_INLINE Eterm *
mc2_wstart(const ErtsMc2 *m, Uint i)
{
    return m->base + (i << m->shift);
}

static ERTS_INLINE Uint
mc2_obj_words(Eterm *o)
{
    /* A cons cell starts with a term and never with a header. */
    return is_header(*o) ? gc_boxed_payload_words(o, *o) + 1 : 2;
}

static void
mc2_vec_push(Mc2Vec *v, UWord x)
{
    if (v->n == v->cap) {
        Uint cap = v->cap ? 2 * v->cap : 1024;
        if (v->v)
            v->v = erts_realloc(ERTS_ALC_T_MC2_HEAP, v->v, cap * sizeof(UWord));
        else
            v->v = erts_alloc(ERTS_ALC_T_MC2_HEAP, cap * sizeof(UWord));
        v->cap = cap;
    }
    v->v[v->n++] = x;
}

static void
mc2_vec_free(Mc2Vec *v)
{
    if (v->v)
        erts_free(ERTS_ALC_T_MC2_HEAP, v->v);
    v->v = NULL;
    v->n = v->cap = 0;
}

static void *
mc2_map(void *addr, UWord bytes, int fixed, int inaccessible)
{
    int flags = MAP_PRIVATE | MAP_ANON;
    void *res;
#ifdef MAP_NORESERVE
    flags |= MAP_NORESERVE;
#endif
    if (fixed)
        flags |= MAP_FIXED;
    res = mmap(addr, bytes, inaccessible ? PROT_NONE : PROT_READ | PROT_WRITE,
               flags, -1, 0);
    return res == MAP_FAILED ? NULL : res;
}

static Uint
mc2_used_windows(const ErtsMc2 *m, const Eterm *top)
{
    return ((Uint) (top - m->base) + m->wwords - 1) >> m->shift;
}

static void
mc2_table_cover(ErtsMc2 *m, Eterm *top)
{
    Uint need = mc2_used_windows(m, top);
    if (need > m->nwin) {
        Uint n = m->nwin ? m->nwin : 64;
        while (n < need)
            n *= 2;
        if (m->win)
            m->win = erts_realloc(ERTS_ALC_T_MC2_HEAP, m->win, n * sizeof(Mc2Win));
        else
            m->win = erts_alloc(ERTS_ALC_T_MC2_HEAP, n * sizeof(Mc2Win));
        sys_memset(&m->win[m->nwin], 0, (n - m->nwin) * sizeof(Mc2Win));
        m->nwin = n;
    }
}

static void
mc2_release_window(ErtsMc2 *m, Uint i)
{
    Mc2Win *w = &m->win[i];
    int inaccessible = 0;
#ifdef DEBUG
    inaccessible = 1;
#endif
    ASSERT(!(w->flags & MC2_FREED));
    if (!mc2_map(mc2_wstart(m, i), m->wwords * sizeof(Eterm), 1, inaccessible))
        erts_exit(ERTS_ABORT_EXIT, "mc2: failed to release an old-generation window\n");
    if (w->marks)
        erts_free(ERTS_ALC_T_MC2_HEAP, w->marks);
    sys_memset(w, 0, sizeof(*w));
    w->flags = MC2_FREED;
    m->freed += m->wwords;
    m->st.released_windows++;
}

static void
mc2_clear_cycle(ErtsMc2 *m)
{
    Uint i;
    for (i = 0; i < m->nwin; i++) {
        Mc2Win *w = &m->win[i];
        if (w->marks)
            erts_free(ERTS_ALC_T_MC2_HEAP, w->marks);
        w->marks = NULL;
        w->flags &= MC2_FREED;
        w->group = 0;
        w->live = 0;
        w->cover_end = NULL;
    }
    mc2_vec_free(&m->gray);
    m->gray_head = 0;
    if (m->rs) {
        for (i = 0; i <= m->ngroups; i++)
            mc2_vec_free(&m->rs[i]);
        erts_free(ERTS_ALC_T_MC2_HEAP, m->rs);
        m->rs = NULL;
    }
    if (m->glive) {
        erts_free(ERTS_ALC_T_MC2_HEAP, m->glive);
        m->glive = NULL;
    }
    if (m->oh_group) {
#ifdef DEBUG
        for (i = 0; i <= m->ngroups; i++)
            ASSERT(!m->oh_group[i]);
#endif
        erts_free(ERTS_ALC_T_MC2_HEAP, m->oh_group);
        m->oh_group = NULL;
    }
    m->oh_cursor = NULL;
    m->oh_done = 0;
    m->ngroups = m->next_group = 0;
    m->phase = MC2_IDLE;
}

static void
mc2_set_trigger(Process *p)
{
    ErtsMc2 *m = p->mc2;
    Uint used = erts_old_heap_used(p);
    m->headroom = MAX(used / 100 * mc2_conf.grow_pct * MAX(m->lazy, 1), 16 * m->wwords);
    m->trigger = used + m->headroom;
}

static ErtsMc2 *
mc2_create(Uint window_words)
{
    ErtsMc2 *m = erts_alloc(ERTS_ALC_T_MC2_HEAP, sizeof(*m));
    sys_memset(m, 0, sizeof(*m));
    m->wwords = window_words;
    while (((Uint) 1 << m->shift) < window_words)
        m->shift++;
    m->collect = 1;
    return m;
}

static int
mc2_attach(Process *p)
{
    ErtsMc2 *m = p->mc2;
    if (!m->base) {
        UWord bytes = (UWord) mc2_conf.region_words * sizeof(Eterm);
        Eterm *b = mc2_map(NULL, bytes, 0, 0);
        if (!b)
            return 0;
        m->base = b;
        m->limit = b + mc2_conf.region_words;
    }
    p->old_heap = p->old_htop = m->base;
    p->old_hend = m->limit;
    m->freed = 0;
    m->trigger = 0;
    if (m->win)
        sys_memset(m->win, 0, m->nwin * sizeof(Mc2Win));
    return 1;
}

/* Replaces freeing the old heap after a full sweep. */
static void
mc2_detach(Process *p)
{
    ErtsMc2 *m = p->mc2;
    Uint n = mc2_used_windows(m, p->old_htop);

    if (m->phase != MC2_IDLE)
        m->st.aborted++;
    mc2_clear_cycle(m);
    if (n && !mc2_map(m->base, (UWord) n * m->wwords * sizeof(Eterm), 1, 0))
        erts_exit(ERTS_ABORT_EXIT, "mc2: failed to reset the old generation\n");
    if (m->win)
        sys_memset(m->win, 0, m->nwin * sizeof(Mc2Win));
    m->freed = 0;
    m->st.resets++;
    p->old_heap = p->old_htop = p->old_hend = NULL;
}

/* Calls VISIT for every term slot in [hp, end), like sweep() does. Stops
 * after the object that crosses end, returning where it stopped. */
#define MC2_DEFINE_SCAN(NAME, VISIT)                                    \
    static Eterm *NAME(Mc2Ctx *c, Eterm *hp, Eterm *end)                \
    {                                                                   \
        while (hp < end) {                                              \
            Eterm v = *hp;                                              \
            switch (primary_tag(v)) {                                   \
            case TAG_PRIMARY_LIST:                                      \
            case TAG_PRIMARY_BOXED:                                     \
                VISIT(c, hp, NULL);                                     \
                hp++;                                                   \
                break;                                                  \
            case TAG_PRIMARY_HEADER:                                    \
                if (!header_is_thing(v)) {                              \
                    hp++;                                               \
                } else {                                                \
                    if (v == HEADER_SUB_BITS) {                         \
                        ErlSubBits *sb = (ErlSubBits *) hp;             \
                        VISIT(c, &sb->orig, sb);                        \
                    }                                                   \
                    hp += thing_arityval(v) + 1;                        \
                }                                                       \
                break;                                                  \
            default:                                                    \
                hp++;                                                   \
                break;                                                  \
            }                                                           \
        }                                                               \
        return hp;                                                      \
    }

#if defined(__GNUC__)
#  define MC2_PREFETCH(P) __builtin_prefetch((P))
#else
#  define MC2_PREFETCH(P) ((void) 0)
#endif
#define MC2_PREFETCH_DIST 8

static ERTS_INLINE void
mc2_gray_push(ErtsMc2 *m, Eterm t)
{
    Mc2Vec *g = &m->gray;
    if (g->n == g->cap && m->gray_head && m->gray_head >= g->n / 2) {
        g->n -= m->gray_head;
        sys_memmove(g->v, g->v + m->gray_head, g->n * sizeof(UWord));
        m->gray_head = 0;
    }
    if (g->n < g->cap)
        g->v[g->n++] = t;
    else
        mc2_vec_push(g, t);
}

static ERTS_INLINE Eterm *
mc2_target(Mc2Ctx *c, Eterm t)
{
    Eterm *ptr;
    /* Root slots may hold continuation pointers, which look like headers. */
    if (primary_tag(t) != TAG_PRIMARY_LIST && primary_tag(t) != TAG_PRIMARY_BOXED)
        return NULL;
    ptr = ptr_val(t);
    if (ptr < c->m->base || ptr >= c->snap)
        return NULL;
    return ptr;
}

static ERTS_INLINE void
mc2_mark_visit(Mc2Ctx *c, Eterm *slot, ErlSubBits *sb)
{
    Eterm t = *slot;
    Eterm *ptr = mc2_target(c, t);
    ErtsMc2 *m = c->m;
    Mc2Win *w;
    Uint i, off;
    UWord bit;

    (void) sb;
    if (!ptr)
        return;
    i = mc2_widx(m, ptr);
    w = &m->win[i];
    ASSERT(!(w->flags & MC2_FREED) && w->marks);
    off = ptr - mc2_wstart(m, i);
    bit = (UWord) 1 << (off & 63);
    if (!(w->marks[off >> 6] & bit)) {
        w->marks[off >> 6] |= bit;
        mc2_gray_push(m, t);
    }
}

static ERTS_INLINE void
mc2_record(Mc2Ctx *c, Mc2Win *w, Eterm *slot, ErlSubBits *sb)
{
    mc2_vec_push(&c->m->rs[w->group], sb ? (UWord) sb | MC2_SB_TAG : (UWord) slot);
    c->m->st.remset_slots++;
}

static ERTS_INLINE void
mc2_record_visit(Mc2Ctx *c, Eterm *slot, ErlSubBits *sb)
{
    Eterm *ptr = mc2_target(c, *slot);
    Mc2Win *w;
    if (!ptr)
        return;
    w = &c->m->win[mc2_widx(c->m, ptr)];
    /* Windows evacuated earlier have their copies rescanned when we get to
     * evacuate this one, so only record pointers into earlier groups. */
    if ((w->flags & MC2_CAND) && (!c->src_group || w->group < c->src_group))
        mc2_record(c, w, slot, sb);
}

static ERTS_INLINE void
mc2_evac_visit(Mc2Ctx *c, Eterm *slot, ErlSubBits *sb)
{
    Eterm t = *slot;
    Eterm *ptr = mc2_target(c, t);
    Mc2Win *w;
    if (!ptr)
        return;
    w = &c->m->win[mc2_widx(c->m, ptr)];
    ASSERT(!(w->flags & MC2_FREED));
    if (!(w->flags & MC2_CAND))
        return;
    ASSERT(w->group >= c->glo);
    if (w->group <= c->ghi) {
        if (is_list(t)) {
            if (IS_MOVED_CONS(*ptr))
                *slot = ptr[1];
            else
                move_cons(ptr, *ptr, &c->top, slot);
        } else {
            Eterm hdr = *ptr;
            if (IS_MOVED_BOXED(hdr))
                *slot = hdr;
            else
                move_boxed(ptr, hdr, &c->top, slot);
        }
        if (sb)
            erl_sub_bits_update_moved(sb, *slot);
    } else if (c->record) {
        mc2_record(c, w, slot, sb);
    }
}

MC2_DEFINE_SCAN(mc2_mark_scan, mc2_mark_visit)
MC2_DEFINE_SCAN(mc2_record_scan, mc2_record_visit)
MC2_DEFINE_SCAN(mc2_evac_scan, mc2_evac_visit)

static void
mc2_visit_roots(Process *p, Eterm *objv, int nobj, Mc2Ctx *c,
                void (*visit)(Mc2Ctx *, Eterm *, ErlSubBits *))
{
    Rootset rootset;
    Uint n = setup_rootset(p, objv, nobj, &rootset);
    Roots *roots = rootset.roots;
    while (n--) {
        Uint i;
        for (i = 0; i < roots->sz; i++)
            visit(c, &roots->v[i], NULL);
        roots++;
    }
    cleanup_rootset(&rootset);
}

static void
mc2_root_mark(Mc2Ctx *c, Eterm *slot, ErlSubBits *sb)
{
    mc2_mark_visit(c, slot, sb);
}

static void
mc2_root_evac(Mc2Ctx *c, Eterm *slot, ErlSubBits *sb)
{
    mc2_evac_visit(c, slot, sb);
}

static void
mc2_snapshot(Process *p, Eterm *objv, int nobj)
{
    ErtsMc2 *m = p->mc2;
    Uint i, n, bytes = (m->wwords / 64) * sizeof(UWord);
    Mc2Ctx c = {m, NULL, 0, 0, 0, 0, NULL};

    m->snap = c.snap = p->old_htop;
    m->cyc_used = erts_old_heap_used(p);
    m->cyc_freed = m->freed;
    m->cyc_copied = m->st.copied_words;
    mc2_table_cover(m, m->snap);
    n = mc2_used_windows(m, m->snap);
    for (i = 0; i < n; i++) {
        Mc2Win *w = &m->win[i];
        if (w->flags & MC2_FREED)
            continue;
        ASSERT(!w->marks && !w->flags && !w->live);
        w->marks = erts_alloc(ERTS_ALC_T_MC2_HEAP, bytes);
        sys_memset(w->marks, 0, bytes);
    }
    mc2_visit_roots(p, objv, nobj, &c, mc2_root_mark);
    mc2_mark_scan(&c, p->heap, p->htop);
    m->phase = MC2_MARK;
}

static Sint
mc2_mark_work(ErtsMc2 *m, Sint budget)
{
    Mc2Ctx c = {m, m->snap, 0, 0, 0, 0, NULL};
    while (budget > 0 && m->gray_head < m->gray.n) {
        Eterm t = (Eterm) m->gray.v[m->gray_head++];
        Eterm *o = ptr_val(t);
        Uint sz = is_list(t) ? 2 : gc_boxed_payload_words(o, *o) + 1;
        Uint i = mc2_widx(m, o), k;
        Eterm *oe = o + sz;

        if (m->gray_head + MC2_PREFETCH_DIST < m->gray.n)
            MC2_PREFETCH(ptr_val(m->gray.v[m->gray_head + MC2_PREFETCH_DIST]));
        m->win[i].live += sz;
        for (k = i + 1; mc2_wstart(m, k) < oe; k++) {
            m->win[k].flags |= MC2_COVERED;
            m->win[k].cover_end = oe;
            m->win[k].cover_owner = i;
        }
        mc2_mark_scan(&c, o, oe);
        budget -= sz;
        m->st.marked_words += sz;
    }
    if (m->gray_head == m->gray.n)
        m->gray_head = m->gray.n = 0;
    return budget;
}

static ERTS_INLINE int
mc2_is_marked(ErtsMc2 *m, Eterm *ptr)
{
    Uint i = mc2_widx(m, ptr), off = ptr - mc2_wstart(m, i);
    return (m->win[i].marks[off >> 6] >> (off & 63)) & 1;
}

static void
mc2_release_offheap(Process *p, struct erl_off_heap_header *h)
{
    Uint64 words = 0;
    switch (thing_subtag(h->thing_word)) {
    case BIN_REF_SUBTAG: {
        Binary *bin = ((BinRef *) h)->val;
        words = bin->orig_size / sizeof(Eterm);
        erts_bin_release(bin);
        break;
    }
    case REF_SUBTAG: {
        ErtsMagicBinary *mb = ((ErtsMRefThing *) h)->mb;
        ASSERT(is_magic_ref_thing(h));
        words = mb->orig_size / sizeof(Eterm);
        erts_bin_release((Binary *) mb);
        break;
    }
    default:
        ASSERT(is_external_header(h->thing_word));
        erts_deref_node_entry(((ExternalThing *) h)->node,
                              make_boxed(&h->thing_word));
        break;
    }
    p->bin_old_vheap -= MIN(words, p->bin_old_vheap);
}

static ERTS_INLINE int
mc2_in_region(const ErtsMc2 *m, const void *ptr)
{
    return (Eterm *) ptr >= m->base && (Eterm *) ptr < m->limit;
}

/* The off-heap list holds young headers first and old ones after them. */
static struct erl_off_heap_header **
mc2_old_offheap_link(Process *p)
{
    struct erl_off_heap_header **prev = &MSO(p).first;
    while (*prev && !mc2_in_region(p->mc2, *prev))
        prev = &(*prev)->next;
    return prev;
}

/* Releases dead old headers and moves live headers of candidate windows to
 * per-group lists so that evacuation only relinks its own headers. The
 * cursor only ever rests on the link of an old header that stays put for
 * the rest of the cycle. */
static Sint
mc2_offheap_work(Process *p, Sint budget)
{
    ErtsMc2 *m = p->mc2;
    struct erl_off_heap_header **prev = m->oh_cursor, *h;

    if (!prev || prev == &MSO(p).first)
        prev = mc2_old_offheap_link(p);
    while (budget > 0 && (h = *prev)) {
        Eterm *hp = (Eterm *) h;
        budget -= 4;
        ASSERT(mc2_in_region(m, hp));
        if (hp < m->snap) {
            Mc2Win *w = &m->win[mc2_widx(m, hp)];
            if (!mc2_is_marked(m, hp)) {
                Uint words = thing_arityval(h->thing_word) + 1;
                *prev = h->next;
                mc2_release_offheap(p, h);
                erts_write_heap_filler(hp, words);
                m->st.dead_offheap++;
                continue;
            }
            if (w->flags & MC2_CAND) {
                *prev = h->next;
                h->next = m->oh_group[w->group];
                m->oh_group[w->group] = h;
                continue;
            }
        }
        prev = &h->next;
    }
    m->oh_cursor = prev;
    m->oh_done = !*prev;
    return budget;
}

/* Puts headers parked in per-group lists back before a full sweep or exit. */
void
erts_mc2_merge_offheap(Process *p)
{
    ErtsMc2 *m = p->mc2;
    struct erl_off_heap_header **ins;
    Uint g;
    if (!m || !m->oh_group)
        return;
    ins = mc2_old_offheap_link(p);
    for (g = 0; g <= m->ngroups; g++) {
        struct erl_off_heap_header *h = m->oh_group[g];
        while (h) {
            struct erl_off_heap_header *next = h->next;
            h->next = *ins;
            *ins = h;
            h = next;
        }
        m->oh_group[g] = NULL;
    }
    m->oh_cursor = NULL;
}

/* Unlinks and releases unmarked off-heap headers below the snapshot. */
static void
mc2_release_dead_offheap(Process *p, struct erl_off_heap_header **prev)
{
    ErtsMc2 *m = p->mc2;
    struct erl_off_heap_header *h = *prev;
    while (h) {
        Eterm *hp = (Eterm *) h;
        if (hp >= m->base && hp < m->snap && !mc2_is_marked(m, hp)) {
            struct erl_off_heap_header *next = h->next;
            Uint words = thing_arityval(h->thing_word) + 1;
            mc2_release_offheap(p, h);
            erts_write_heap_filler(hp, words);
            m->st.dead_offheap++;
            *prev = h = next;
        } else {
            prev = &h->next;
            h = h->next;
        }
    }
}

static int
mc2_cmp_live(const void *a, const void *b)
{
    Uint32 la = ((const Mc2Win *const *) a)[0]->live;
    Uint32 lb = ((const Mc2Win *const *) b)[0]->live;
    return la < lb ? -1 : la > lb;
}

static void mc2_finish_cycle(Process *p);
static Uint mc2_sweep_window(ErtsMc2 *m, Mc2Ctx *c, Uint i, int fill, int record);

static void
mc2_mark_finish(Process *p)
{
    ErtsMc2 *m = p->mc2;
    Uint full = (Uint) (m->snap - m->base) >> m->shift;
    Uint i, n = 0, group = 0, group_live = 0;
    Uint64 used = 0, live = 0;
    Mc2Win **cands;

    /* Writable binaries can move between lists during minor collections,
     * so dead ones are released before the incremental walk starts. */
    mc2_release_dead_offheap(p, &p->wrt_bins);

    cands = erts_alloc(ERTS_ALC_T_MC2_HEAP, (full + 1) * sizeof(Mc2Win *));
    for (i = 0; i < full; i++) {
        Mc2Win *w = &m->win[i];
        if (w->flags & MC2_FREED)
            continue;
        used += m->wwords;
        live += w->live;
        if (w->flags & MC2_COVERED)
            continue;
        if ((Uint64) w->live * 100 < (Uint64) m->wwords * MAX(mc2_conf.live_pct, MC2_MAX_LIVE_PCT))
            cands[n++] = w;
    }
    qsort(cands, n, sizeof(Mc2Win *), mc2_cmp_live);
    /* Denser windows are only taken while fragmentation is above the bound,
     * which keeps windows just above live_pct from piling up. */
    for (i = 0; i < n; i++) {
        Mc2Win *w = cands[i];
        if ((Uint64) w->live * 100 >= (Uint64) m->wwords * mc2_conf.live_pct
            && (Uint64) used * 100 <= (Uint64) live * mc2_conf.frag_pct)
            break;
        used -= m->wwords - w->live;
    }
    n = i;
    for (i = 0; i < n; i++) {
        Mc2Win *w = cands[i];
        if (!group || (group_live && group_live + w->live > mc2_conf.group_words)) {
            group++;
            group_live = 0;
        }
        w->flags |= MC2_CAND;
        w->group = group;
        group_live += w->live;
    }
    erts_free(ERTS_ALC_T_MC2_HEAP, cands);

    m->ngroups = group;
    m->next_group = 1;
    m->st.groups += group;
    m->rs = erts_alloc(ERTS_ALC_T_MC2_HEAP, (group + 1) * sizeof(Mc2Vec));
    sys_memset(m->rs, 0, (group + 1) * sizeof(Mc2Vec));
    m->glive = erts_alloc(ERTS_ALC_T_MC2_HEAP, (group + 1) * sizeof(Uint));
    sys_memset(m->glive, 0, (group + 1) * sizeof(Uint));
    for (i = 0; i < full; i++)
        if (m->win[i].flags & MC2_CAND)
            m->glive[m->win[i].group] += m->win[i].live;
    m->oh_group = erts_alloc(ERTS_ALC_T_MC2_HEAP,
                             (group + 1) * sizeof(struct erl_off_heap_header *));
    sys_memset(m->oh_group, 0, (group + 1) * sizeof(struct erl_off_heap_header *));
    m->oh_cursor = NULL;
    m->oh_done = 0;
    m->sweep_win = 0;
    m->s2_cursor = m->snap;
    m->phase = MC2_SWEEP;
#ifdef DEBUG
    mc2_offheap_work(p, ERTS_SWORD_MAX);
    if (group) {
        Mc2Ctx c = {m, m->snap, 0, 0, 0, 0, NULL};
        Uint nsnap = mc2_used_windows(m, m->snap);
        for (i = 0; i < nsnap; i++)
            if (!(m->win[i].flags & MC2_FREED))
                mc2_sweep_window(m, &c, i, 1, 0);
    }
#endif
}

/* Overwrites dead objects in window i with fillers and/or records slots of
 * live objects that point into candidate windows. Returns words visited. */
static Uint
mc2_sweep_window(ErtsMc2 *m, Mc2Ctx *c, Uint i, int fill, int record)
{
    Mc2Win *w = &m->win[i];
    Eterm *ws = mc2_wstart(m, i);
    Eterm *wlim = MIN(mc2_wstart(m, i + 1), m->snap);
    Eterm *cur = (w->flags & MC2_COVERED) ? w->cover_end : ws;
    Uint off, lim, wi, words = m->wwords / 64;

    if (cur >= wlim)
        return words;
    c->src_group = (w->flags & MC2_CAND) ? w->group : 0;
    off = cur - ws;
    lim = wlim - ws;
    for (wi = off >> 6; (wi << 6) < lim; wi++) {
        UWord bits = w->marks[wi];
        if (wi == (off >> 6))
            bits &= ~(UWord) 0 << (off & 63);
        while (bits) {
            Uint b = (wi << 6) + __builtin_ctzl(bits);
            Eterm *o = ws + b;
            Uint sz;
            bits &= bits - 1;
            if (b >= lim)
                break;
            ASSERT(o >= cur);
            if (fill && o > cur)
                erts_write_heap_filler(cur, o - cur);
            sz = mc2_obj_words(o);
            if (record)
                mc2_record_scan(c, o, o + sz);
            cur = o + sz;
            words += sz;
        }
    }
    if (fill && cur < wlim)
        erts_write_heap_filler(cur, wlim - cur);
    return words;
}

static Sint
mc2_sweep_work(Process *p, Sint budget)
{
    ErtsMc2 *m = p->mc2;
    Mc2Ctx c = {m, m->snap, 0, 0, 0, 1, NULL};
    Uint n = mc2_used_windows(m, m->snap);
#ifdef DEBUG
    /* Filled eagerly at mark finish so that debug heap checks, which follow
     * pointers in dead objects, never see a half-swept old generation. */
    const int fill = 0;
#else
    const int fill = 1;
#endif

    if (!m->oh_done) {
        ErtsMonotonicTime t = erts_get_monotonic_time(NULL);
        budget = mc2_offheap_work(p, budget);
        m->st.offheap_ns += ERTS_MONOTONIC_TO_NSEC(erts_get_monotonic_time(NULL) - t);
        if (!m->oh_done)
            return budget;
    }
    if (!m->ngroups) {
        mc2_finish_cycle(p);
        return budget;
    }

    while (budget > 0 && m->sweep_win < n) {
        Uint i = m->sweep_win++;
        Mc2Win *w = &m->win[i];
        Uint words;
        if (w->flags & MC2_FREED)
            continue;
        words = mc2_sweep_window(m, &c, i, fill, 1);
        budget -= words;
        m->st.swept_words += words;
        erts_free(ERTS_ALC_T_MC2_HEAP, w->marks);
        w->marks = NULL;
    }

    if (m->sweep_win >= n) {
        Eterm *top = p->old_htop;
        ErtsMonotonicTime t = erts_get_monotonic_time(NULL);
        c.src_group = 0;
        while (budget > 0 && m->s2_cursor < top) {
            Eterm *end = MIN(m->s2_cursor + budget, top);
            Eterm *hp = mc2_record_scan(&c, m->s2_cursor, end);
            budget -= hp - m->s2_cursor;
            m->st.swept_words += hp - m->s2_cursor;
            m->st.sweep_s2_words += hp - m->s2_cursor;
            m->s2_cursor = hp;
        }
        if (m->s2_cursor >= top)
            m->phase = MC2_EVAC;
        m->st.sweep_s2_ns += ERTS_MONOTONIC_TO_NSEC(erts_get_monotonic_time(NULL) - t);
    }
    return budget;
}

static ERTS_INLINE void
mc2_node_rebook(struct erl_off_heap_header *from, struct erl_off_heap_header *to)
{
    if (is_external_header(to->thing_word)) {
        erts_node_bookkeep(((ExternalThing *) from)->node, make_boxed(&from->thing_word),
                           ERL_NODE_DEC, __FILE__, __LINE__);
        erts_node_bookkeep(((ExternalThing *) to)->node, make_boxed(&to->thing_word),
                           ERL_NODE_INC, __FILE__, __LINE__);
    }
}

static void
mc2_relink_offheap(Process *p, Uint glo, Uint ghi, struct erl_off_heap_header **prev)
{
    ErtsMc2 *m = p->mc2;
    struct erl_off_heap_header *h = *prev;
    while (h) {
        Eterm *hp = (Eterm *) h;
        Mc2Win *w = NULL;
        if (hp >= m->base && hp < m->snap)
            w = &m->win[mc2_widx(m, hp)];
        if (w && (w->flags & MC2_CAND) && w->group >= glo && w->group <= ghi) {
            if (IS_MOVED_BOXED(h->thing_word)) {
                struct erl_off_heap_header *moved =
                    (struct erl_off_heap_header *) boxed_val(h->thing_word);
                mc2_node_rebook(h, moved);
                *prev = moved;
                prev = &moved->next;
                h = moved->next;
            } else {
                /* Marked at the snapshot but unreachable now. */
                struct erl_off_heap_header *next = h->next;
                mc2_release_offheap(p, h);
                m->st.dead_offheap++;
                *prev = h = next;
            }
        } else {
            prev = &h->next;
            h = h->next;
        }
    }
}

/* Moves the evacuated headers of a group back into the old part of the
 * off-heap list and releases those that were not reached. */
static void
mc2_relink_group(Process *p, Uint g)
{
    ErtsMc2 *m = p->mc2;
    struct erl_off_heap_header *h = m->oh_group[g];
    struct erl_off_heap_header **ins = mc2_old_offheap_link(p);

    m->oh_group[g] = NULL;
    while (h) {
        /* Moving only overwrites the header word, so next is intact. */
        struct erl_off_heap_header *next = h->next;
        if (IS_MOVED_BOXED(h->thing_word)) {
            struct erl_off_heap_header *moved =
                (struct erl_off_heap_header *) boxed_val(h->thing_word);
            mc2_node_rebook(h, moved);
            moved->next = *ins;
            *ins = moved;
        } else {
            mc2_release_offheap(p, h);
            m->st.dead_offheap++;
        }
        h = next;
    }
}

/* Evacuates the next groups that fit in the budget, at least one, in a
 * single pass over the roots and the young heap. Returns the work done. */
static Uint
mc2_evacuate_groups(Process *p, Eterm *objv, int nobj, Sint budget)
{
    ErtsMc2 *m = p->mc2;
    Uint glo = m->next_group, ghi = glo, g;
    Uint full = (Uint) (m->snap - m->base) >> m->shift;
    Uint nsnap = mc2_used_windows(m, m->snap);
    Mc2Ctx c = {m, m->snap, 0, 0, 0, 0, p->old_htop};
    Eterm *dest = p->old_htop, *hp;
    Uint i, live, rs_n = 0, work;
    Sint cost = (Sint) (2 * m->glive[glo] + m->rs[glo].n);

    while (ghi < m->ngroups) {
        Sint next = (Sint) (2 * m->glive[ghi + 1] + m->rs[ghi + 1].n);
        if (cost + next > budget)
            break;
        cost += next;
        ghi++;
    }
    for (live = 0, g = glo; g <= ghi; g++)
        live += m->glive[g];
    if ((Uint) (m->limit - dest) < live + m->wwords) {
        p->flags |= F_NEED_FULLSWEEP;
        m->st.fallback_majors++;
        return 0;
    }
    c.glo = glo;
    c.ghi = ghi;

    mc2_visit_roots(p, objv, nobj, &c, mc2_root_evac);
    mc2_evac_scan(&c, p->heap, p->htop);

    c.record = 1;
    hp = mc2_evac_scan(&c, m->s2_cursor, dest);
    ASSERT(hp == dest);
    (void) hp;

    for (g = glo; g <= ghi; g++) {
        Mc2Vec *rs = &m->rs[g];
        for (i = 0; i < rs->n; i++) {
            UWord x = rs->v[i];
            if (x & MC2_SB_TAG) {
                ErlSubBits *sb = (ErlSubBits *) (x & ~MC2_SB_TAG);
                mc2_evac_visit(&c, &sb->orig, sb);
            } else {
                mc2_evac_visit(&c, (Eterm *) x, NULL);
            }
        }
        rs_n += rs->n;
        mc2_vec_free(rs);
    }

    hp = dest;
    while (hp < c.top)
        hp = mc2_evac_scan(&c, hp, c.top);
    work = (p->htop - p->heap) + (dest - m->s2_cursor) + rs_n + 2 * (c.top - dest);
    m->st.evac_batches++;
    m->st.evac_young_words += p->htop - p->heap;
    m->st.evac_s2_words += dest - m->s2_cursor;

    ASSERT(c.top <= m->limit);
    m->st.copied_words += c.top - dest;
    p->old_htop = c.top;
    m->s2_cursor = c.top;
    mc2_table_cover(m, c.top);

    for (g = glo; g <= ghi; g++)
        mc2_relink_group(p, g);
    mc2_relink_offheap(p, glo, ghi, &p->wrt_bins);

    for (i = 0; i < full; i++) {
        Mc2Win *w = &m->win[i];
        Uint k;
        if (!(w->flags & MC2_CAND) || w->group < glo || w->group > ghi)
            continue;
        if (w->live)
            m->st.evacuated_windows++;
        /* The tail of our last live object may cover later windows. */
        for (k = i + 1; k < nsnap && (m->win[k].flags & MC2_COVERED)
                 && m->win[k].cover_owner == i; k++) {
            Mc2Win *cw = &m->win[k];
            Eterm *cs = mc2_wstart(m, k);
            if (cw->cover_end >= mc2_wstart(m, k + 1)) {
                mc2_release_window(m, k);
            } else {
                erts_write_heap_filler(cs, cw->cover_end - cs);
                cw->flags &= ~MC2_COVERED;
                cw->cover_end = NULL;
            }
        }
        mc2_release_window(m, i);
    }

    m->next_group = ghi + 1;
    if (m->next_group > m->ngroups)
        mc2_finish_cycle(p);
    return work;
}

static void
mc2_finish_cycle(Process *p)
{
    ErtsMc2 *m = p->mc2;
    {
        /* A cycle that reclaims much less than the headroom it waited for
         * means garbage accumulates slowly, so wait longer for the next. */
        Uint reclaimed = m->freed - m->cyc_freed;
        Uint copied = (Uint) (m->st.copied_words - m->cyc_copied);
        reclaimed = reclaimed > copied ? reclaimed - copied : 0;
        if ((Uint64) reclaimed * 400 < (Uint64) m->cyc_used * mc2_conf.grow_pct)
            m->lazy = MIN(MAX(m->lazy, 1) * 2, 4);
        else
            m->lazy = 1;
    }
    mc2_clear_cycle(m);
    m->st.cycles++;
    mc2_set_trigger(p);
    p->bin_old_vheap_sz = next_vheap_size(p, p->bin_old_vheap, p->bin_old_vheap_sz);
}

#ifdef DEBUG
static int
mc2_dbg_valid_ptr(Process *p, ErtsMc2 *m, Eterm t)
{
    Eterm *ptr = ptr_val(t);
    if (erts_is_literal(t, ptr))
        return 1;
    if (ptr >= p->heap && ptr < p->htop)
        return 1;
    if (ptr >= m->base && ptr < p->old_htop) {
        Uint i = mc2_widx(m, ptr);
        return i >= m->nwin || !(m->win[i].flags & MC2_FREED);
    }
    return 0;
}

static void mc2_dbg_verify_range(Process *p, const char *where, Eterm *start, Eterm *end);

static void
mc2_dbg_verify(Process *p, const char *where)
{
    Eterm *start, *end;
    mc2_dbg_verify_range(p, where, p->heap, p->htop);
    for (start = erts_mc2_next_range(p, NULL, &end); start;
         start = erts_mc2_next_range(p, end, &end))
        mc2_dbg_verify_range(p, where, start, end);
}

static void
mc2_dbg_verify_range(Process *p, const char *where, Eterm *start, Eterm *end)
{
    ErtsMc2 *m = p->mc2;
    {
        Eterm *hp = start;
        while (hp < end) {
            Eterm v = *hp;
            int bad = 0;
            switch (primary_tag(v)) {
            case TAG_PRIMARY_LIST:
            case TAG_PRIMARY_BOXED:
                bad = !mc2_dbg_valid_ptr(p, m, v)
                    || (!erts_is_literal(v, ptr_val(v))
                        && (primary_tag(v) == TAG_PRIMARY_BOXED
                            ? (!is_header(*ptr_val(v)) || *ptr_val(v) == _make_header(0, _TAG_HEADER_ARITYVAL))
                            : is_header(*ptr_val(v))));
                hp++;
                break;
            case TAG_PRIMARY_HEADER:
                if (!header_is_thing(v)) {
                    hp++;
                } else {
                    bad = thing_arityval(v) > (Uint) (end - hp);
                    hp += thing_arityval(v) + 1;
                }
                break;
            default:
                hp++;
                break;
            }
            if (bad) {
                Eterm *at = hp - 1;
                int in_old = at >= m->base && at < p->old_htop;
                Uint i = in_old ? mc2_widx(m, at) : 0;
                Eterm *tgt = ptr_val(*at);
                int tin = tgt >= m->base && tgt < m->limit;
                Uint ti = tin ? mc2_widx(m, tgt) : 0;
                erts_fprintf(stderr, "mc2 verify (%s) failed at %p (%s) word %bex window %bpu "
                             "offset %bpu flags %x phase %d snap %p top %p range %p-%p "
                             "target window %bpu flags %x tword %bex\n",
                             where, at, in_old ? "old" : "young", *at, i,
                             (Uint) (at - mc2_wstart(m, i)),
                             in_old ? m->win[i].flags : 0, m->phase, m->snap, p->old_htop,
                             start, end, ti, tin && ti < m->nwin ? m->win[ti].flags : 0,
                             tin && !(ti < m->nwin && (m->win[ti].flags & MC2_FREED)) ? *tgt : 0);
                ERTS_ASSERT(!"mc2 verify");
            }
        }
    }
}
#  define MC2_VERIFY(P, W) mc2_dbg_verify((P), (W))
#else
#  define MC2_VERIFY(P, W) ((void) 0)
#endif

static ERTS_INLINE Uint64
mc2_elapsed_ns(ErtsMonotonicTime start)
{
    return ERTS_MONOTONIC_TO_NSEC(erts_get_monotonic_time(NULL) - start);
}

/* Runs one slice of the current cycle at the end of a minor collection.
 * Returns the amount of work done, in words. */
static Uint
mc2_after_minor(Process *p, Eterm *objv, int nobj, Uint promoted)
{
    ErtsMc2 *m = p->mc2;
    ErtsMonotonicTime start;
    Sint budget, initial;
    Uint used;
    Uint64 ns;

    ASSERT(!p->mbuf);
    mc2_table_cover(m, p->old_htop);
    MC2_VERIFY(p, "after minor");
    GEN_GCS(p) = 0;
    if (!m->trigger)
        mc2_set_trigger(p);
    used = erts_old_heap_used(p);

    if ((Uint) (m->limit - p->old_htop) < (Uint) (mc2_conf.region_words / 16)) {
        p->flags |= F_NEED_FULLSWEEP;
        m->st.fallback_majors++;
        return 0;
    }
    if (!m->collect) {
        if (used > m->trigger)
            p->flags |= F_NEED_FULLSWEEP;
        return 0;
    }
    if (m->phase == MC2_IDLE
        && used <= m->trigger && p->bin_old_vheap <= p->bin_old_vheap_sz)
        return 0;

    start = erts_get_monotonic_time(NULL);
    budget = MAX(mc2_conf.min_work, mc2_conf.work_factor * promoted);
    /* Respect the pause cap until the cycle falls behind, then catch up
     * rather than fall back to a full sweep. */
    if (used < m->trigger + m->headroom / 2)
        budget = MIN(budget, mc2_conf.max_work);
    else
        budget *= 2;
    initial = budget;

    if (m->phase == MC2_IDLE) {
        mc2_snapshot(p, objv, nobj);
        ns = mc2_elapsed_ns(start);
        m->st.max_snapshot_ns = MAX(m->st.max_snapshot_ns, ns);
        m->st.mark_ns += ns;
        m->st.snapshot_words += m->snap - m->base;
    }

    if (m->phase == MC2_EVAC) {
        ErtsMonotonicTime t = erts_get_monotonic_time(NULL);
        budget -= mc2_evacuate_groups(p, objv, nobj, budget);
        ns = mc2_elapsed_ns(t);
        m->st.max_evac_ns = MAX(m->st.max_evac_ns, ns);
        m->st.evac_ns += ns;
        budget = 0;
    }
    if (m->phase == MC2_MARK) {
        ErtsMonotonicTime t = erts_get_monotonic_time(NULL);
        budget = mc2_mark_work(m, budget);
        if (!m->gray.n) {
            ErtsMonotonicTime t2 = erts_get_monotonic_time(NULL);
            mc2_mark_finish(p);
            ns = mc2_elapsed_ns(t2);
            m->st.max_finish_ns = MAX(m->st.max_finish_ns, ns);
        }
        m->st.mark_ns += mc2_elapsed_ns(t);
    }
    if (m->phase == MC2_SWEEP && budget > 0) {
        ErtsMonotonicTime t = erts_get_monotonic_time(NULL);
        budget = mc2_sweep_work(p, budget);
        m->st.sweep_ns += mc2_elapsed_ns(t);
    }

    if (m->phase != MC2_IDLE && erts_old_heap_used(p) > m->trigger + 2 * m->headroom) {
        p->flags |= F_NEED_FULLSWEEP;
        m->st.fallback_majors++;
    }

    MC2_VERIFY(p, "slice");
    ns = mc2_elapsed_ns(start);
    m->st.slices++;
    m->st.slice_ns += ns;
    m->st.max_slice_ns = MAX(m->st.max_slice_ns, ns);
    return initial > budget ? (Uint) (initial - budget) : 0;
}

static void
mc2_enable(Process *p, Uint window_words)
{
    p->mc2 = mc2_create(window_words);
    /* Move to the windowed layout at the next full sweep. */
    if (p->old_heap)
        p->flags |= F_NEED_FULLSWEEP;
}

static int
mc2_valid_window_words(Uint words)
{
    return words >= 2048 && words <= (1 << 20) && !(words & (words - 1));
}

void
erts_mc2_init(void)
{
    char buf[64];
    size_t sz = sizeof(buf);
    if (erts_sys_explicit_8bit_getenv("ERL_MC2", buf, &sz) > 0) {
        unsigned long min_words = 0, window = mc2_conf.auto_window_words;
        char *rest;
        buf[MIN(sz, sizeof(buf) - 1)] = '\0';
        min_words = strtoul(buf, &rest, 10);
        if (*rest == ':')
            window = strtoul(rest + 1, NULL, 10);
        if (mc2_valid_window_words(window)) {
            mc2_conf.auto_min_words = min_words;
            mc2_conf.auto_window_words = window;
        }
    }
}

static void
mc2_maybe_auto_enable(Process *p, Uint live)
{
    if (!p->mc2 && mc2_conf.auto_min_words && live >= mc2_conf.auto_min_words)
        p->mc2 = mc2_create(mc2_conf.auto_window_words);
}

void
erts_mc2_destroy(Process *p)
{
    ErtsMc2 *m = p->mc2;
    if (!m)
        return;
    mc2_clear_cycle(m);
    if (MC2_ACTIVE(p))
        p->old_heap = p->old_htop = p->old_hend = NULL;
    if (m->base)
        munmap(m->base, (UWord) mc2_conf.region_words * sizeof(Eterm));
    if (m->win)
        erts_free(ERTS_ALC_T_MC2_HEAP, m->win);
    erts_free(ERTS_ALC_T_MC2_HEAP, m);
    p->mc2 = NULL;
}

int
erts_mc2_owns_old_heap(Process *p)
{
    return MC2_ACTIVE(p);
}

Eterm *
erts_mc2_next_range(Process *p, Eterm *from, Eterm **end)
{
    ErtsMc2 *m = p->mc2;
    Eterm *top = p->old_htop, *s, *e;

    if (!p->old_heap)
        return NULL;
    if (!MC2_ACTIVE(p)) {
        if (from || top == p->old_heap)
            return NULL;
        *end = top;
        return p->old_heap;
    }
    s = from ? from : m->base;
    while (s < top) {
        Uint i = mc2_widx(m, s);
        if (i >= m->nwin || !(m->win[i].flags & MC2_FREED))
            break;
        s = mc2_wstart(m, i + 1);
    }
    if (s >= top)
        return NULL;
    e = s;
    while (e < top) {
        Uint i = mc2_widx(m, e);
        if (i < m->nwin && (m->win[i].flags & MC2_FREED))
            break;
        e = MIN(mc2_wstart(m, i + 1), top);
    }
    *end = e;
    return s;
}

Uint
erts_old_heap_used(const Process *p)
{
    if (!p->old_heap)
        return 0;
    if (MC2_ACTIVE(p))
        return (p->old_htop - p->old_heap) - p->mc2->freed;
    return p->old_htop - p->old_heap;
}

Uint
erts_old_heap_capacity(const Process *p)
{
    if (!p->old_heap)
        return 0;
    if (MC2_ACTIVE(p)) {
        const ErtsMc2 *m = p->mc2;
        return (mc2_used_windows(m, p->old_htop) << m->shift) - m->freed;
    }
    return p->old_hend - p->old_heap;
}

/* The old-heap size that young-heap sizing should assume: stock heaps
 * fill up to their size before a full sweep, ours to the trigger. */
static Uint
mc2_old_heap_sizing(Process *p)
{
    Uint cap = erts_old_heap_capacity(p);
    return MC2_ACTIVE(p) && p->mc2->collect ? MAX(cap, p->mc2->trigger) : cap;
}

Eterm
erts_mc2_get_state(Process *p, Eterm what)
{
    ErtsMc2 *m = p->mc2;
    if (ERTS_IS_ATOM_STR("mc2_stats", what)) {
        if (!m)
            return am_undefined;
        {
        Uint64 values[] = {
#define MC2_STAT_VALUE(N) m->st.N,
            MC2_STATS(MC2_STAT_VALUE)
#undef MC2_STAT_VALUE
            m->phase, erts_old_heap_used(p), erts_old_heap_capacity(p),
            m->freed, m->trigger, MC2_ACTIVE(p)
                ? (Uint64) (p->old_htop - m->base) : 0,
            p->bin_old_vheap, p->bin_old_vheap_sz
        };
        const char *names[] = {
#define MC2_STAT_NAME(N) #N,
            MC2_STATS(MC2_STAT_NAME)
#undef MC2_STAT_NAME
            "phase", "old_used", "old_capacity", "freed_words", "trigger",
            "address_words", "bin_old_vheap", "bin_old_vheap_sz"
        };
        Uint count = sizeof(values) / sizeof(values[0]), i, size = 5 * count;
        Eterm result = NIL, *hp;
        for (i = 0; i < count; i++)
            erts_bld_uint64(NULL, &size, values[i]);
        hp = HAlloc(p, size);
        for (i = 0; i < count; i++) {
            Eterm key = erts_atom_put((byte *) names[i], sys_strlen(names[i]),
                                      ERTS_ATOM_ENC_LATIN1, 1);
            Eterm value = erts_bld_uint64(&hp, NULL, values[i]);
            result = CONS(hp + 3, TUPLE2(hp, key, value), result);
            hp += 5;
        }
        return result;
        }
    }
    return THE_NON_VALUE;
}

Eterm
erts_mc2_set_state(Process *p, Eterm what, Eterm value)
{
    if (ERTS_IS_ATOM_STR("mc2_window_words", what)) {
        Uint words;
        if (p->mc2 || !term_to_Uint(value, &words) || !mc2_valid_window_words(words))
            return am_badarg;
        mc2_enable(p, words);
        return am_true;
    }
    if (ERTS_IS_ATOM_STR("mc2_collect_windows", what)) {
        if (!p->mc2 || (value != am_true && value != am_false))
            return am_badarg;
        p->mc2->collect = value == am_true;
        return am_true;
    }
    if (ERTS_IS_ATOM_STR("mc2_config", what)) {
        Eterm *tp;
        Uint v[7], n;
        int i;
        if (!is_tuple(value))
            return am_badarg;
        tp = tuple_val(value);
        n = arityval(tp[0]);
        if (n < 5 || n > 7)
            return am_badarg;
        v[5] = mc2_conf.max_work;
        v[6] = mc2_conf.frag_pct;
        for (i = 0; i < (int) n; i++)
            if (!term_to_Uint(tp[i + 1], &v[i]))
                return am_badarg;
        if (v[0] > 100 || !v[1] || !v[3] || v[6] < 100)
            return am_badarg;
        mc2_conf.live_pct = v[0];
        mc2_conf.group_words = v[1];
        mc2_conf.work_factor = v[2];
        mc2_conf.min_work = v[3];
        mc2_conf.grow_pct = v[4];
        mc2_conf.max_work = MAX(v[5], v[3]);
        mc2_conf.frag_pct = v[6];
        return am_true;
    }
    return THE_NON_VALUE;
}

#else /* !ERTS_MC2_SUPPORTED */

static ERTS_INLINE Uint mc2_old_heap_sizing(Process *p) { return erts_old_heap_capacity(p); }
static ERTS_INLINE int mc2_attach(Process *p) { (void) p; return 0; }
static ERTS_INLINE void mc2_detach(Process *p) { (void) p; }
static ERTS_INLINE Uint mc2_after_minor(Process *p, Eterm *objv, int nobj, Uint promoted)
{ (void) p; (void) objv; (void) nobj; (void) promoted; return 0; }
static ERTS_INLINE void mc2_maybe_auto_enable(Process *p, Uint live) { (void) p; (void) live; }
void erts_mc2_init(void) {}
void erts_mc2_destroy(Process *p) { (void) p; }
void erts_mc2_merge_offheap(Process *p) { (void) p; }
int erts_mc2_owns_old_heap(Process *p) { (void) p; return 0; }
Eterm *erts_mc2_next_range(Process *p, Eterm *from, Eterm **end)
{
    if (!p->old_heap || from || p->old_htop == p->old_heap)
        return NULL;
    *end = p->old_htop;
    return p->old_heap;
}
Uint erts_old_heap_used(const Process *p)
{ return p->old_heap ? p->old_htop - p->old_heap : 0; }
Uint erts_old_heap_capacity(const Process *p)
{ return p->old_heap ? p->old_hend - p->old_heap : 0; }
Eterm erts_mc2_get_state(Process *p, Eterm what) { (void) p; (void) what; return THE_NON_VALUE; }
Eterm erts_mc2_set_state(Process *p, Eterm what, Eterm value)
{ (void) p; (void) what; (void) value; return THE_NON_VALUE; }

#endif
