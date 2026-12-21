"""Tests for the vector unit's wide elementwise fabric (``vec_lanes``):
the breakthrough plan's item 2.2.

At more than one lane the binary elementwise ops issue ``vec_lanes``
elements a cycle (one per arithmetic issue group of their class),
VEC_SMEXP's maximum fold takes ``vec_lanes`` words a cycle, and
VEC_NORM_ROWS and the direct quantizer (VEC_QUANT_ACT under the
lookahead) run two lanes. Every element's arithmetic is unchanged, so
the contract is identity -- the candidate's TMEM write streams and ACT
records equal the control's (``vec_lanes`` 1: the one-element-a-cycle
datapath of the images before the 2026-12-03 adoption, elaborated
module for module as before) byte for byte over every op class, at
every beat width, under every read and write latency -- plus the
schedule:

* lockstep against the control over the op set at the 32-, 64- and
  512-bit beats (one, two and four lanes), including the chains a
  launch runs (RoPE, the per-head norm) with result beats committed
  into TMEM, so the reads meet the writes' bank conflicts;
* the ops the fabric leaves alone -- the unary transcendentals, the
  A-only data movement, the staged quantizer, the G4 product, the
  RMS-fold quantizer, the reductions -- cycle-identical to the control
  at the deployed 16-word beat (at a two-word beat a one-word consumer
  can empty its window in the cycle a response lands, which then fills
  the window directly: a cycle the control stalled, never longer);
* the direct-ACT ops' records equal (the plain quantizer at its
  production shapes, 1,024 / 2,048 / 3,072);
* the batched per-head norms: the two-lane VEC_NORM_ROWS equals the
  per-row VEC_SCALE -> VEC_MUL chain and the model;
* a slow-TMEM harness that withholds each response a pseudorandom
  number of cycles, at both cluster counts, and the write and record
  ports held not-ready: still identical;
* the schedule at the deployed parameters: A+B 1.0 -> 0.25 cy/elem,
  the quantizer's segment period, the maximum fold's rate;
* the short tail groups of a command (every element count mod 4).
"""

import random

import pytest
from amaranth import *
from amaranth.sim import Passive, Simulator

from troom.consts import Status, VecOp
from troom.types import HasTRoomParams
from troom.vector import VectorUnit

from tests.troom.model import f32_bits, fp32_mul_bits
from tests.troom.test_full_path import PARAMS
from tests.troom.test_vector import (
    A_BASE,
    B_BASE,
    O_BASE,
    SPECIALS,
    UnitHarness,
    run_unit,
    tmem_write,
    words_to_bytes,
)
from tests.troom.test_vector_prefetch import (
    DEPLOYED,
    UNARY_OPS,
    SlowHarness,
    _run,
    chain_cases,
    op_cases,
    rand_words,
    run_preload,
)
from tests.troom.test_vector_quant import M_BASE
from tests.troom.test_vector_quant_act import model_records, run_q_act


def control(params):
    """The one-element-a-cycle datapath: ``vec_lanes`` 1, elaborated
    module for module as before the fabric."""
    return dict(params, vec_lanes=1)


def candidate(params, lanes=4):
    """The wide fabric at ``lanes`` (clamped to the beat's words)."""
    return dict(params, vec_lanes=lanes)


# The deployed vector geometry, and the suite's beats (one, two and
# four lanes).
WIDE = dict(DEPLOYED)
WIDTHS = [
    pytest.param(dict(PARAMS, data_width=32), id='beat32'),
    pytest.param(dict(PARAMS), id='beat64'),
    pytest.param(dict(PARAMS, data_width=512, n_tmem_banks=8,
                      act_max_k=2048), id='beat512'),
]
# The ops the fabric leaves on their one-lane schedule.
UNTOUCHED = UNARY_OPS | frozenset(int(op) for op in (
    VecOp.VEC_PSWAP, VecOp.VEC_F16, VecOp.VEC_QUANT, VecOp.RDC_SUM,
    VecOp.RDC_SUMSQ, VecOp.RDC_MAX))
BINARY = frozenset(int(op) for op in (
    VecOp.VEC_ADD, VecOp.VEC_SUB, VecOp.VEC_MUL, VecOp.VEC_SCALE))
WIDE_OPS = BINARY | frozenset(int(op) for op in (
    VecOp.VEC_SMEXP, VecOp.VEC_NORM_ROWS, VecOp.VEC_QUANT_ACT))


def lanes_of(params):
    return HasTRoomParams(candidate(params)).vec_lanes


# ---------------------------------------------------------------------------
# ACT records: the direct ops at the deployed shapes
# ---------------------------------------------------------------------------


def run_act(params, descs, preload, *, hold_act=0, deadline=400000):
    """Run descriptors with the record port ready (held not-ready for
    ``hold_act`` cycles per record) and result beats committed into
    TMEM; return (writes, records, per-command [(status, elements,
    cycles)]). Drives every descriptor field, the rows word included."""
    dut = UnitHarness(params, commit=True)
    bb = HasTRoomParams(params).beat_bytes
    records = []
    writes = []
    results = []
    shared = {'cycles': 0}

    def tx():
        for addr, words in preload:
            blob = words_to_bytes(words)
            for off in range(0, len(blob), bb):
                word = int.from_bytes(blob[off:off + bb], 'little')
                yield from tmem_write(dut.preload, addr + off, word)
        sink = dut.vec.sink
        for desc in descs:
            yield sink.bits.op.eq(desc['op'])
            yield sink.bits.n.eq(desc['n'])
            yield sink.bits.rows.eq(desc.get('rows', 0))
            yield sink.bits.a_base.eq(desc.get('a_base', A_BASE))
            yield sink.bits.b_base.eq(desc.get('b_base', B_BASE))
            yield sink.bits.o_base.eq(desc.get('o_base', O_BASE))
            yield sink.valid.eq(1)
            yield
            while not (yield sink.fire):
                yield
            start = shared['cycles']
            rejected = (yield dut.vec.done)
            yield sink.valid.eq(0)
            yield
            if not rejected:
                while not (yield dut.vec.done):
                    yield
            results.append((Status((yield dut.vec.status)),
                            (yield dut.vec.elements),
                            shared['cycles'] - start))
        for _ in range(8):
            yield

    def drive():
        yield Passive()
        held = 0
        while True:
            valid = (yield dut.vec.act_wr.valid)
            if valid and held < hold_act:
                held += 1
                yield dut.vec.act_wr.ready.eq(0)
            else:
                if valid:
                    held = 0
                yield dut.vec.act_wr.ready.eq(1)
            yield dut.vec.tmem_w.ready.eq(1)
            yield

    def watch():
        yield Passive()
        hp = HasTRoomParams(params)
        while True:
            shared['cycles'] += 1
            if (yield dut.vec.tmem_w.fire):
                writes.append(((yield dut.vec.tmem_w.bits.addr),
                               (yield dut.vec.tmem_w.bits.data)))
            if (yield dut.vec.act_wr.fire):
                quants = (yield dut.vec.act_wr.bits.quants)
                records.append(((yield dut.vec.act_wr.bits.seg),
                                quants.to_bytes(hp.seg_len, 'little'),
                                (yield dut.vec.act_wr.bits.s_act),
                                (yield dut.vec.act_wr.bits.sum_a)))
            yield

    def finish():
        for _ in range(deadline):
            yield
            if len(results) == len(descs):
                for _ in range(8):
                    yield
                return
        raise TimeoutError(f'vector unit did not finish descriptor '
                           f'{len(results)}: {descs[len(results)]}')

    sim = Simulator(dut)
    sim.add_clock(1e-6)
    sim.add_sync_process(tx)
    sim.add_sync_process(drive)
    sim.add_sync_process(watch)
    sim.add_sync_process(finish)
    sim.run()
    return writes, records, results


# ---------------------------------------------------------------------------
# Lockstep: the candidate equals the control
# ---------------------------------------------------------------------------


def _same(params, name, descs, preload):
    cw, creads, cres = run_preload(control(params), descs, preload)
    pw, preads, pres = run_preload(candidate(params), descs, preload)
    assert [s for s, _, _ in pres] == [Status.OK] * len(descs), name
    assert [s for s, _, _ in cres] == [Status.OK] * len(descs), name
    assert [e for _, e, _ in pres] == [e for _, e, _ in cres], name
    assert pw == cw, name
    assert len(preads) == len(creads), name
    assert sorted(preads) == sorted(creads), name
    return cw, creads, cres, pres


@pytest.mark.parametrize('params', WIDTHS)
def test_wide_lockstep_ops(params):
    """Every op class writes the control's beats, in order; the wide
    ops run shorter, the others cycle for cycle."""
    for name, descs, pre in op_cases():
        _, _, cres, pres = _same(params, name, descs, pre)
        lanes = lanes_of(params)
        deployed = params['data_width'] == 512
        for d, c, p in zip(descs, cres, pres):
            if d['op'] in UNTOUCHED:
                if deployed:
                    # the one-word stream consumers never empty the
                    # window in a response cycle at a 16-word beat:
                    # cycle for cycle the control
                    assert p[2] == c[2], (name, d['op'], d['n'], c[2], p[2])
                else:
                    # at a two-word beat the window can empty in the
                    # cycle a response lands; it fills the window
                    # directly (a cycle the control stalled): shorter
                    assert p[2] <= c[2], (name, d['op'], d['n'], c[2], p[2])
            elif lanes >= 2 and d['op'] in BINARY \
                    and d['n'] >= 4 * lanes:
                # at least a lane group's worth of elements: shorter
                assert p[2] < c[2], (name, d['op'], d['n'], c[2], p[2])
            else:
                # one lane (the 32-bit beat), or too short to lose a
                # cycle: never longer
                assert p[2] <= c[2], (name, d['op'], d['n'], c[2], p[2])


@pytest.mark.parametrize('params', WIDTHS)
def test_wide_lockstep_chains(params):
    """The launches' chains, reading committed result beats, equal the
    control's."""
    for name, descs, pre in chain_cases():
        cw, _, _, _ = _same(params, name, descs, pre)
        assert cw, name


def tail_cases(rng):
    """Every element count up to three lane groups at four lanes, and
    the beat boundaries: the last group of a command is short and the
    packer must take exactly its words."""
    out = []
    ns = list(range(1, 20)) + [31, 32, 33, 47, 48, 49, 63, 64, 65]
    for op in (VecOp.VEC_ADD, VecOp.VEC_SUB, VecOp.VEC_MUL):
        n = 64
        a = rand_words(rng, n, -3, 3)
        b = rand_words(rng, n, -3, 3)
        out.append((f'{op.name}-tails',
                    [dict(op=int(op), n=k) for k in ns],
                    [(A_BASE, a), (B_BASE, b)]))
    a = rand_words(rng, 64, -3, 3)
    out.append(('scale-tails',
                [dict(op=int(VecOp.VEC_SCALE), n=k, b_base=0x900)
                 for k in ns],
                [(A_BASE, a), (0x900, [f32_bits(-0.37)])]))
    return out


@pytest.mark.parametrize('params', WIDTHS)
def test_wide_tail_groups(params):
    """A command's short last group: its lanes issue nothing, the
    packer takes its words, the final partial beat is zero-padded --
    the control's beats."""
    for name, descs, pre in tail_cases(random.Random(3)):
        _same(params, name, descs, pre)


@pytest.mark.parametrize('params', WIDTHS)
def test_wide_smexp_max_fold(params):
    """VEC_SMEXP's wide maximum fold: the elementwise image and the
    denominator beat are the control's over regions of specials (NaNs,
    signed zeros, infinities) and random words, at every tail length."""
    rng = random.Random(12)
    pool = SPECIALS + [f32_bits(rng.uniform(-3, 3)) for _ in range(20)]
    n = 70
    a = [pool[rng.randrange(len(pool))] for _ in range(n)]
    descs = [dict(op=int(VecOp.VEC_SMEXP), n=k, b_base=0xC00)
             for k in (1, 2, 3, 4, 5, 7, 8, 9, 15, 16, 17, 33, 64, 70)]
    _same(params, 'smexp', descs, [(A_BASE, a)])


def quant_cases(rng):
    """The direct quantizer's production shapes and the lookahead's
    edges (n at and below 128, where the serial path runs)."""
    out = []
    for n in (1024, 2048, 3072, 128, 160, 96, 64, 32):
        out.append((f'q_act-{n}', dict(op=int(VecOp.VEC_QUANT_ACT), n=n),
                    rand_words(rng, n, -6, 6)))
    return out


@pytest.mark.parametrize('hold', [0, 7])
def test_wide_direct_act_records(hold):
    """The two-lane quantizer's records equal the control's and the
    model's at the production shapes, with the record port always
    ready and held not-ready; the G4 product and the RMS-fold op (one
    lane) are cycle-identical to the control."""
    g4 = dict(DEPLOYED)
    rng = random.Random(77)
    for name, desc, a in quant_cases(rng):
        _, c, cres = run_act(control(g4), [desc], [(A_BASE, a)], hold_act=hold)
        pw, p, pres = run_act(candidate(g4), [desc], [(A_BASE, a)], hold_act=hold)
        assert cres[0][0] is pres[0][0] is Status.OK, name
        assert p == c == model_records(a), name
        assert pw == [], name
        assert pres[0][1] == cres[0][1] == desc['n'], name
        if desc['n'] >= 128:
            assert pres[0][2] < cres[0][2], (name, cres[0][2], pres[0][2])
        else:
            assert pres[0][2] == cres[0][2], name
    n = 224
    a = rand_words(rng, n, -5, 5)
    b = rand_words(rng, n, 0.5, 1.5)
    gain_image = words_to_bytes(b).ljust(O_BASE - B_BASE, b'\0')
    gain_image += words_to_bytes([f32_bits(0.71)])
    for name, desc, b_bytes in (
            ('mul_q_act', dict(op=int(VecOp.VEC_MUL_QUANT_ACT), n=n,
                               b_base=B_BASE, o_base=0xffffffff),
             words_to_bytes(b)),
            ('norm_q_act', dict(op=int(VecOp.VEC_NORM_QUANT_ACT), n=n),
             gain_image)):
        c = run_q_act(control(g4), desc, words_to_bytes(a), b_bytes=b_bytes)
        p = run_q_act(candidate(g4), desc, words_to_bytes(a), b_bytes=b_bytes)
        assert p[0] == c[0], name  # ACT records
        assert p[1] == c[1] == [], name  # no TMEM beats
        assert p[2]['status'] == c[2]['status'] == Status.OK, name
        assert p[2]['elements'] == c[2]['elements'], name
        # one lane, the four-cycle chain: the control's cycles
        assert p[2]['execution_cycles'] == c[2]['execution_cycles'], name


def norm_rows_cases(rng, rows, n):
    """A block of per-row norms: (rows, n, the block's words, the gain
    repeated per row, the per-row scalars)."""
    return (rows, n, rand_words(rng, n, -0.02, 0.02),
            rand_words(rng, n, 0.5, 1.5),
            [f32_bits(rng.uniform(0.5, 1.5)) for _ in range(16)])


@pytest.mark.parametrize('rows,n', [(128, 2048), (128, 1024), (16, 64),
                                    (4, 16), (8, 32), (4, 4)])
def test_wide_norm_rows(rows, n):
    """The two-lane VEC_NORM_ROWS equals the one-lane op, the model's
    two rounded multiplies, and the per-row VEC_SCALE -> VEC_MUL chain
    on the same words, at every row count and tail."""
    rng = random.Random(21)
    _, _, x, gain, scalars = norm_rows_cases(rng, rows, n)
    # A at 0x100, the repeated gain at 0x8000, the scalars beat -- the
    # output's first -- at 0x20000; every region disjoint at every n.
    XA, XB, XO = 0x100, 0x8000, 0x20000
    T0, T1 = 0x28000, 0x30000
    desc = [dict(op=int(VecOp.VEC_NORM_ROWS), n=n, rows=rows, a_base=XA,
                 b_base=XB, o_base=XO)]
    pre = [(XA, x), (XB, gain), (XO, scalars)]
    cw, _, cres = run_act(control(DEPLOYED), desc, pre)
    pw, _, pres = run_act(candidate(DEPLOYED), desc, pre)
    assert cres[0][0] is pres[0][0] is Status.OK
    assert pw == cw
    hp = HasTRoomParams(DEPLOYED)
    blob = b''.join(d.to_bytes(hp.beat_bytes, 'little') for _, d in cw)
    got = [int.from_bytes(blob[4 * i:4 * i + 4], 'little') for i in range(n)]
    want = [fp32_mul_bits(fp32_mul_bits(x[i], scalars[i // rows]), gain[i])
            for i in range(n)]
    assert got == want
    # the per-row chain on the same words: SCALE by the row's scalar,
    # then MUL by the gain, a row a command (the backend's emission
    # before the fold), the MULs' outputs laid out as the block's
    # ``rows`` is the row length; the block holds n / rows rows. The
    # per-row chain reads each row from its own beat-aligned slot (a
    # 16-byte row is not beat-aligned inside a packed block).
    nrows = n // rows
    chain = []
    chain_pre = []
    for r in range(nrows):
        chain_pre += [(XA + 0x400 * r, x[r * rows:(r + 1) * rows]),
                      (XB + 0x400 * r, gain[r * rows:(r + 1) * rows]),
                      (XO + 0x400 * r, [scalars[r % 16]])]
        chain.append(dict(op=int(VecOp.VEC_SCALE), n=rows,
                          a_base=XA + 0x400 * r,
                          b_base=XO + 0x400 * r, o_base=T0))
        chain.append(dict(op=int(VecOp.VEC_MUL), n=rows, a_base=T0,
                          b_base=XB + 0x400 * r,
                          o_base=T1 + 0x400 * r))
    rw, _, rres = run_act(control(DEPLOYED), chain, chain_pre)
    assert [s for s, _, _ in rres] == [Status.OK] * len(chain)
    ref = []
    for r in range(nrows):
        row = [(a, d) for a, d in rw
               if T1 + 0x400 * r <= a < T1 + 0x400 * r + 4 * rows]
        rb = b''.join(d.to_bytes(hp.beat_bytes, 'little') for _, d in row)
        ref += [int.from_bytes(rb[4 * i:4 * i + 4], 'little')
                for i in range(rows)]
    assert ref == got, 'the per-row chain'
    assert pres[0][2] < cres[0][2]


@pytest.mark.parametrize('clusters', [1, 2])
@pytest.mark.parametrize('max_hold', [3, 15, 40])
def test_wide_slow_memory(clusters, max_hold):
    """Under withheld responses -- shorter than a beat's consumption,
    about one, and longer than one -- the candidate still equals the
    control's beats: the wide elementwise ops, the maximum fold and
    exp pass, and the chains that read committed results."""
    params = dict(PARAMS, data_width=512, n_tmem_banks=8, act_max_k=2048,
                  tmem_clusters=clusters)
    rng = random.Random(11)
    n = 100
    a = rand_words(rng, n)
    b = rand_words(rng, n, 0.5, 1.5)
    elem = [
        dict(op=int(VecOp.VEC_ADD), n=n),
        dict(op=int(VecOp.VEC_SUB), n=n),
        dict(op=int(VecOp.VEC_MUL), n=n),
        dict(op=int(VecOp.VEC_SCALE), n=n, b_base=0x900),
        dict(op=int(VecOp.VEC_SILU_GLU), n=n),
        dict(op=int(VecOp.VEC_QUANT), n=224, b_base=M_BASE),
    ]
    pre = [(A_BASE, rand_words(rng, 224)), (B_BASE, b),
           (0x900, [f32_bits(0.37)])]
    smp = [dict(op=int(VecOp.VEC_SMEXP), n=512, b_base=0xC00)]
    pre_sm = [(A_BASE, rand_words(rng, 512, -3, 3))]
    cases = [('elem', elem, pre), ('smexp', smp, pre_sm)] + chain_cases()
    for name, descs, preload in cases:
        cw, _, cres = run_preload(control(params), descs, preload)
        assert [s for s, _, _ in cres] == [Status.OK] * len(descs), name
        for seed in (1, 2, 3):
            pw, _, pres = _run(SlowHarness(candidate(params), commit=True,
                                           seed=seed, max_hold=max_hold),
                               descs, preload, watch_reads=True)
            assert [s for s, _, _ in pres] == [Status.OK] * len(descs), \
                (name, seed)
            assert [e for _, e, _ in pres] == [e for _, e, _ in cres], \
                (name, seed)
            assert pw == cw, (name, seed)


def run_act_slow(params, descs, preload, *, seed=1, max_hold=15,
                 deadline=400000):
    """``run_act`` on the slow-TMEM harness (every response withheld a
    pseudorandom 0..``max_hold`` cycles); returns (records, results)."""
    dut = SlowHarness(params, commit=True, seed=seed, max_hold=max_hold)
    bb = HasTRoomParams(params).beat_bytes
    records = []
    results = []
    shared = {'cycles': 0}

    def tx():
        for addr, words in preload:
            blob = words_to_bytes(words)
            for off in range(0, len(blob), bb):
                word = int.from_bytes(blob[off:off + bb], 'little')
                yield from tmem_write(dut.preload, addr + off, word)
        sink = dut.vec.sink
        for desc in descs:
            yield sink.bits.op.eq(desc['op'])
            yield sink.bits.n.eq(desc['n'])
            yield sink.bits.a_base.eq(desc.get('a_base', A_BASE))
            yield sink.bits.o_base.eq(desc.get('o_base', O_BASE))
            yield sink.valid.eq(1)
            yield
            while not (yield sink.fire):
                yield
            start = shared['cycles']
            yield sink.valid.eq(0)
            yield
            while not (yield dut.vec.done):
                yield
            results.append((Status((yield dut.vec.status)),
                            (yield dut.vec.elements),
                            shared['cycles'] - start))
        for _ in range(8):
            yield

    def drive():
        yield Passive()
        while True:
            yield dut.vec.act_wr.ready.eq(1)
            yield dut.vec.tmem_w.ready.eq(1)
            yield

    def watch():
        yield Passive()
        hp = HasTRoomParams(params)
        while True:
            shared['cycles'] += 1
            if (yield dut.vec.act_wr.fire):
                quants = (yield dut.vec.act_wr.bits.quants)
                records.append(((yield dut.vec.act_wr.bits.seg),
                                quants.to_bytes(hp.seg_len, 'little'),
                                (yield dut.vec.act_wr.bits.s_act),
                                (yield dut.vec.act_wr.bits.sum_a)))
            yield

    def finish():
        for _ in range(deadline):
            yield
            if len(results) == len(descs):
                for _ in range(8):
                    yield
                return
        raise TimeoutError(f'vector unit did not finish descriptor '
                           f'{len(results)}: {descs[len(results)]}')

    sim = Simulator(dut)
    sim.add_clock(1e-6)
    sim.add_sync_process(tx)
    sim.add_sync_process(drive)
    sim.add_sync_process(watch)
    sim.add_sync_process(finish)
    sim.run()
    return records, results


@pytest.mark.parametrize('clusters', [1, 2])
@pytest.mark.parametrize('max_hold', [3, 15, 40])
def test_wide_quantizer_slow_memory(clusters, max_hold):
    """The two-lane quantizer under withheld responses -- including
    holds longer than its scale chain (25 cycles): the pre-active scan
    runs under its own arm to the promotion, so a scan the memory delays
    past the chain still completes and the records are the control's
    and the model's. (A scan gated on the chain's active flag stopped
    short there, and the promotion waited on it forever: the 2026-12-03
    suite's first run hung the 64-bit beat without the prefetch.)"""
    params = dict(DEPLOYED, tmem_clusters=clusters)
    rng = random.Random(31)
    for n in (1024, 2048):
        a = rand_words(rng, n, -6, 6)
        c = run_act(control(params), [dict(op=int(VecOp.VEC_QUANT_ACT),
                                           n=n)], [(A_BASE, a)])
        assert c[1] == model_records(a), n
        for seed in (1, 2):
            p = run_act_slow(candidate(params),
                             [dict(op=int(VecOp.VEC_QUANT_ACT), n=n)],
                             [(A_BASE, a)], seed=seed, max_hold=max_hold)
            assert p[1][0][0] is Status.OK, (n, seed)
            assert p[1][0][1] == n, (n, seed)
            assert p[0] == c[1], (n, seed)


@pytest.mark.parametrize('params', WIDTHS)
def test_wide_under_write_stalls(params):
    """With the write port held not-ready at random and for long
    stretches, the candidate's beats still equal the control's."""
    rng = random.Random(9)
    n = 100
    a = rand_words(rng, n)
    b = rand_words(rng, n, 0.5, 1.5)
    for op in (VecOp.VEC_MUL, VecOp.VEC_ADD, VecOp.VEC_SUB, VecOp.VEC_SMEXP,
               VecOp.VEC_SILU, VecOp.VEC_SILU_GLU):
        for kw in (dict(stall_wr=True), dict(hold_writes=25,
                                             hold_after_beats=3)):
            kw2 = dict(kw, b_bytes=words_to_bytes(b))
            cw, c = run_unit(control(params), dict(op=int(op), n=n),
                             words_to_bytes(a), **kw2)
            pw, p = run_unit(candidate(params), dict(op=int(op), n=n),
                             words_to_bytes(a), **kw2)
            assert c['status'] is p['status'] is Status.OK, op
            assert c['elements'] == p['elements'], op
            assert pw == cw, (op, kw)
            assert p['write_beats'] == c['write_beats'], (op, kw)


# ---------------------------------------------------------------------------
# The schedule at the deployed parameters
# ---------------------------------------------------------------------------

RA, RB, RO, RS = 0x100, 0x8000, 0x20000, 0x40000


def _runs(make, op, ns, a, b, **desc):
    descs = [dict(op=int(op), n=k, a_base=RA, b_base=RB, o_base=RO, **desc)
             for k in ns]
    pre = [(RA, a)] + ([(RB, b)] if b else [])
    return run_preload(make(DEPLOYED), descs, pre)


@pytest.mark.parametrize('op', [VecOp.VEC_MUL, VecOp.VEC_ADD,
                                VecOp.VEC_SUB])
def test_wide_elementwise_rate(op):
    """At the deployed parameters the binary ops run at four lanes:
    9 + 0.25 n cycles against the control's 9 + 1.0 n, the read
    channel's one beat every two cycles over two operands exactly, the
    same beats read and written."""
    rng = random.Random(6)
    n = 2048
    a = rand_words(rng, n)
    b = rand_words(rng, n, -3, 3)
    ns = (1024, 2048)
    (cw, creads, cres), (pw, preads, pres) = _runs(control, op, ns, a, b), \
        _runs(candidate, op, ns, a, b)
    assert [s for s, _, _ in pres] == [Status.OK] * len(ns)
    assert pw == cw
    assert sorted(preads) == sorted(creads)
    c_rate = (cres[1][2] - cres[0][2]) / 1024
    p_rate = (pres[1][2] - pres[0][2]) / 1024
    assert c_rate == pytest.approx(1.0, abs=0.01)
    assert p_rate == pytest.approx(0.25, abs=0.01)
    assert pres[0][2] == 9 + 256
    assert pres[1][2] == 9 + 512


def test_wide_smexp_rate():
    """VEC_SMEXP's maximum fold at four lanes: the first pass's 1,024
    elements in 256 cycles; the exp pass (the contexts) unchanged, so
    the whole op shortens by the fold's saving and no more."""
    rng = random.Random(13)
    n = 1024
    a = rand_words(rng, n, -3, 3)
    (cw, _, cres), (pw, _, pres) = _runs(control, VecOp.VEC_SMEXP, (n,),
                                          a, None), \
        _runs(candidate, VecOp.VEC_SMEXP, (n,), a, None)
    assert pw == cw
    assert pres[0][2] < cres[0][2]
    # the fold: 1,024 cycles -> 256; the op is 99 + 3.34 n on the
    # control (max fold 1.0, exp pass ~2.34), so the saving is 768
    assert cres[0][2] - pres[0][2] == 768


def test_wide_norm_rows_rate():
    """VEC_NORM_ROWS at two lanes: 0.5 cy/elem against the control's
    1.0."""
    rng = random.Random(14)
    rows, n = 128, 2048
    _, _, x, gain, scalars = norm_rows_cases(rng, rows, n)
    # RA (0x100) holds 2,048 words up to 0x2100; the gain at RB, the
    # scalars/output at RO, all disjoint.
    RA2 = 0x100
    assert RA2 + 4 * n <= RB
    desc = dict(op=int(VecOp.VEC_NORM_ROWS), n=n, rows=rows, a_base=RA2,
                b_base=RB, o_base=RO)
    pre = [(RA2, x), (RB, gain), (RO, scalars)]
    (cw, _, cres) = run_act(control(DEPLOYED), [desc], pre)
    (pw, _, pres) = run_act(candidate(DEPLOYED), [desc], pre)
    assert pw == cw
    assert cres[0][0] is pres[0][0] is Status.OK
    assert pres[0][2] <= 0.6 * cres[0][2]


def test_wide_quantizer_rate():
    """The two-lane quantizer: the segment period falls from the
    quantize's 40 cycles (QUANT 24 + EMIT 1 + LOOKAHEAD 1) to 27, so
    n = 1,024 runs 1,412 -> about 870 cycles; the records are the
    control's."""
    rng = random.Random(15)
    for n, want in ((1024, None), (2048, None), (3072, None)):
        a = rand_words(rng, n, -6, 6)
        _, c, cres = run_act(control(DEPLOYED), [dict(op=int(VecOp.VEC_QUANT_ACT),
                                                      n=n)], [(A_BASE, a)])
        _, p, pres = run_act(candidate(DEPLOYED), [dict(op=int(VecOp.VEC_QUANT_ACT),
                                                        n=n)], [(A_BASE, a)])
        assert p == c == model_records(a), n
        cy_c, cy_p = cres[0][2], pres[0][2]
        segs = n // 32
        # per segment: the control 40, the candidate 27 (the chain's
        # last capture one cycle past the quantize)
        assert cy_p <= cy_c - 12 * (segs - 1), (n, cy_c, cy_p)


# ---------------------------------------------------------------------------
# The parameter
# ---------------------------------------------------------------------------


@pytest.mark.parametrize('lanes,width,eff', [
    (1, 64, 1), (2, 64, 2), (4, 64, 2), (4, 512, 4), (8, 512, 8),
    (16, 512, 16), (3, 64, None), (0, 64, None), (32, 512, None)])
def test_wide_lanes_parameter(lanes, width, eff):
    """``vec_lanes`` is a power of two among 1..16, clamped to the
    beat's word count so an entry never straddles a beat."""
    params = dict(PARAMS, data_width=width, vec_lanes=lanes)
    if eff is None:
        with pytest.raises(ValueError):
            HasTRoomParams(params)
    else:
        assert HasTRoomParams(params).vec_lanes == eff


def test_wide_elementwise_specials():
    """All ordered pairs of the special pool at four lanes, bit for
    bit against the model (the standing test's contract)."""
    params = dict(DEPLOYED, vec_lanes=4)
    n = len(SPECIALS)
    a = [SPECIALS[i % n] for i in range(n * n)]
    b = [SPECIALS[(i // n) % n] for i in range(n * n)]
    from tests.troom.model import fp32_add_bits
    for op, fn in ((VecOp.VEC_ADD, fp32_add_bits), (VecOp.VEC_MUL,
                                                    fp32_mul_bits)):
        writes, res = run_unit(params, dict(op=int(op), n=n * n),
                               words_to_bytes(a), b_bytes=words_to_bytes(b))
        assert res['status'] is Status.OK
        hp = HasTRoomParams(params)
        blob = b''.join(d.to_bytes(hp.beat_bytes, 'little') for _, d in writes)
        got = [int.from_bytes(blob[4 * i:4 * i + 4], 'little')
               for i in range(n * n)]
        assert got == [fn(x, y) for x, y in zip(a, b)], op
