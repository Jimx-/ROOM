"""Tests for the vector unit's elementwise-rate candidate: the TMEM read
prefetch (``vec_read_prefetch``) and the packer's streaming flush
(``vec_pack_stream``).

The prefetch moves each operand window's next read request earlier: a
beat is held beside the window and becomes the window as the window's
last word is consumed. The streaming flush lets the packer take the
next beat's first word in the cycle it commits a full beat. Neither
changes an element path, so the contract is identity -- the candidate's
TMEM writes and ACT records equal the control's (both parameters off:
the schedule before the 2026-12-02 adoption, which made the candidate
the default of ``room/troom``) byte for byte over every op class, at
every beat width, under every read and write latency -- plus the
schedule.

Both serve the ops that stream A (the elementwise and reduction ops,
the quantizer, ``VEC_SMEXP``'s max fold). The unary-context ops keep
the standing schedule: their issue slots go to the lowest context index
while retire is in accept order, and closing their read gaps settles
that pipeline on a slower phase (the GLU 4.33 -> 4.79 cy/elem, results
identical). So for them the candidate must be cycle-identical too.

* lockstep against the control over the op set at the 32-, 64- and
  512-bit beats, including the chains a launch runs (RoPE, the
  per-head norm) with result beats committed into TMEM, so the reads
  meet the writes' bank conflicts;
* a slow-TMEM harness that withholds each response a pseudorandom
  number of cycles, at both cluster counts, and the write port held
  not-ready: still identical;
* the schedule at the deployed parameters: the same multiset of beats
  as the control, and the rates the 2026-12-02 roofline predicted once
  both mechanisms are on (A+B 1.25 -> 1.0 cy/elem, A-only 1.125 ->
  1.0; the prefetch alone reaches 17/16, the packer's flush cycle).
"""

import random

import pytest
from amaranth import *
from amaranth.hdl.rec import Direction, Record
from amaranth.sim import Passive, Simulator

from troom.consts import Status, VecOp
from troom.tmem import TMEM
from troom.types import HasTRoomParams
from troom.vector import VectorUnit

from tests.troom.model import f32_bits
from tests.troom.test_full_path import PARAMS
from tests.troom.test_vector import (
    A_BASE,
    B_BASE,
    O_BASE,
    UnitHarness,
    run_unit,
    tmem_write,
    words_to_bytes,
)
from tests.troom.test_vector_quant import M_BASE
from tests.troom.test_vector_quant_act import run_q_act

from roomsoc.interconnect.stream import Decoupled

# The deployed vector geometry (the routed wrapper's params.json).
DEPLOYED = dict(PARAMS,
                data_width=512,
                n_tmem_banks=8,
                tmem_bytes=256 * 1024,
                act_max_k=4096,
                vec_unary_ctx=32,
                vec_result_q=32,
                vec_add_units=4,
                vec_mul_units=4)

# The transcendental ops keep the standing read schedule (the prefetch
# is gated off for them); they must stay cycle-identical to the control.
UNARY_OPS = frozenset(int(op) for op in (
    VecOp.VEC_EXP2, VecOp.VEC_RECIP, VecOp.VEC_RSQRT, VecOp.VEC_SILU,
    VecOp.VEC_SILU_GLU))


# Every arm pins the one-element-a-cycle datapath (``vec_lanes`` 1):
# this record's contract is the two mechanisms' schedule against the
# schedule before them, and its control points (the roofline's 1,285 /
# 3,845 cycles, the 1.25 and 1.125 rates) are one-lane figures. Since
# the wide elementwise fabric's adoption (2026-12-03, test_vector_wide)
# ``vec_lanes`` defaults to 4, which would otherwise turn each arm into
# a four-lane candidate and move those points (the 2026-12-03 suite run
# with the lanes forced: 517 / 1,541 cycles and a 0.5 rate). Explicit,
# so no arm can ever be the candidate twice.


def candidate(params):
    """The elementwise-rate candidate: the read prefetch and the
    packer's streaming flush (the defaults since the adoption)."""
    return dict(params, vec_read_prefetch=True, vec_pack_stream=True,
                vec_lanes=1)


def control(params):
    """The schedule before the 2026-12-02 adoption: both mechanisms
    off. Explicit, so no arm can ever be the candidate twice."""
    return dict(params, vec_read_prefetch=False, vec_pack_stream=False,
                vec_lanes=1)


def prefetch_only(params):
    return dict(params, vec_read_prefetch=True, vec_pack_stream=False,
                vec_lanes=1)


def flush_only(params):
    return dict(params, vec_read_prefetch=False, vec_pack_stream=True,
                vec_lanes=1)


WIDTHS = [
    pytest.param(dict(PARAMS, data_width=32), id='beat32'),
    pytest.param(dict(PARAMS), id='beat64'),
    pytest.param(dict(PARAMS, data_width=512, n_tmem_banks=8,
                      act_max_k=2048), id='beat512'),
]


def rand_words(rng, n, lo=-4.0, hi=4.0):
    return [f32_bits(rng.uniform(lo, hi)) for _ in range(n)]


# ---------------------------------------------------------------------------
# Op cases: (name, descs, preload regions as (addr, words))
# ---------------------------------------------------------------------------


def op_cases(seed=20261202):
    """One preload layout per case, sized for the 512-bit beat inside
    the suite's 16 KiB TMEM: A at 0x100, B at 0x800, outputs at 0x1000
    (512 bytes apart, which holds a 100-element region at every
    width)."""
    rng = random.Random(seed)
    out = []
    a100 = rand_words(rng, 100)
    b100 = rand_words(rng, 100)
    A = [(A_BASE, a100)]
    AB = [(A_BASE, a100), (B_BASE, b100)]

    def case(name, cmds, pre, b_base=B_BASE):
        descs = []
        for c in cmds:
            op, n = c[:2]
            kw = c[2] if len(c) > 2 else {}
            descs.append(dict(op=int(op), n=n, b_base=b_base, **kw))
        out.append((name, descs, pre))

    # Elementwise, both operands: full beats plus a partial (100 = 6
    # beats + 4 words at 512 bits), under one beat (5), exactly one
    # beat (16), exactly four beats (64).
    case('elem-ab', [(op, n) for op in (VecOp.VEC_ADD, VecOp.VEC_SUB,
                                        VecOp.VEC_MUL)
                     for n in (100, 5, 16, 64)], AB)
    # A-only elementwise.
    case('a-only', [(VecOp.VEC_PSWAP, n) for n in (100, 16, 64)]
         + [(VecOp.VEC_F16, n) for n in (100, 5, 64)], A)
    # VEC_SCALE: A vector against one scalar beat in B.
    case('scale', [(VecOp.VEC_SCALE, n) for n in (100, 1, 5, 64)],
         [(A_BASE, a100), (B_BASE, [f32_bits(0.73)])])
    # Reductions (B never read).
    case('reduce', [(op, n) for op in (VecOp.RDC_SUM, VecOp.RDC_SUMSQ,
                                       VecOp.RDC_MAX)
                    for n in (100, 1, 5, 64)], A)
    # Unary transcendentals.
    case('unary', [(op, 100) for op in (VecOp.VEC_EXP2, VecOp.VEC_RECIP,
                                        VecOp.VEC_RSQRT, VecOp.VEC_SILU)], A)
    # The fused GLU reads B in lockstep with A.
    case('glu', [(VecOp.VEC_SILU_GLU, n) for n in (100, 5, 64)], AB)
    # Softmax exp: pass 2 re-reads A (the cursor rewind). Its
    # denominator beat lands at b_base, which must clear A's 2 KiB.
    out.append(('smexp',
                [dict(op=int(VecOp.VEC_SMEXP), n=n, b_base=0xC00)
                 for n in (100, 512, 5, 64)],
                [(A_BASE, rand_words(rng, 512, -3, 3))]))
    # The staged quantizer: meta at b_base, B never read.
    out.append(('quant',
                [dict(op=int(VecOp.VEC_QUANT), n=n, b_base=M_BASE)
                 for n in (224, 32, 64, 96)],
                [(A_BASE, rand_words(rng, 224, -6, 6))]))
    return out


def chain_cases(seed=20261202):
    """Chains whose later commands read earlier commands' committed
    result beats: (name, descs, preload regions)."""
    rng = random.Random(seed)
    out = []
    n = 100

    # RoPE (the LLaMA-family chain): PSWAP, MUL, MUL, ADD, F16.
    x = rand_words(rng, n, -2, 2)
    c = rand_words(rng, n, -1, 1)
    t1, t2, t3, t4, t5 = (0x1000 + 0x200 * i for i in range(5))
    out.append(('rope-chain', [
        dict(op=int(VecOp.VEC_PSWAP), n=n, a_base=A_BASE, o_base=t1),
        dict(op=int(VecOp.VEC_MUL), n=n, a_base=A_BASE, b_base=B_BASE,
             o_base=t2),
        dict(op=int(VecOp.VEC_MUL), n=n, a_base=t1, b_base=B_BASE,
             o_base=t3),
        dict(op=int(VecOp.VEC_ADD), n=n, a_base=t2, b_base=t3, o_base=t4),
        dict(op=int(VecOp.VEC_F16), n=n, a_base=t4, o_base=t5),
    ], [(A_BASE, x), (B_BASE, c)]))

    # Qwen3's NEOX RoPE: six A+B ops over the half rows.
    x1 = rand_words(rng, n, -2, 2)
    s = rand_words(rng, n, -1, 1)
    X0, X1, COS, SIN, TA, TB, O0, O1 = (0x2000 + 0x200 * i
                                        for i in range(8))
    out.append(('rope-neox', [
        dict(op=int(VecOp.VEC_MUL), n=n, a_base=X0, b_base=COS, o_base=TA),
        dict(op=int(VecOp.VEC_MUL), n=n, a_base=X1, b_base=SIN, o_base=TB),
        dict(op=int(VecOp.VEC_SUB), n=n, a_base=TA, b_base=TB, o_base=O0),
        dict(op=int(VecOp.VEC_MUL), n=n, a_base=X0, b_base=SIN, o_base=TA),
        dict(op=int(VecOp.VEC_MUL), n=n, a_base=X1, b_base=COS, o_base=TB),
        dict(op=int(VecOp.VEC_ADD), n=n, a_base=TA, b_base=TB, o_base=O1),
    ], [(X0, x), (X1, x1), (COS, c), (SIN, s)]))

    # The per-head norm and gain: SUMSQ, SCALE(1), ADD(1), RSQRT(1),
    # SCALE(n), MUL(n).
    gain = rand_words(rng, n, 0.5, 1.5)
    # The scalars take a beat each; the two vector outputs a full
    # 100-element region (448 bytes at the 512-bit beat), 512 apart.
    s1, s2, s3, s4 = (0x3000 + 0x100 * i for i in range(4))
    t1, t2 = 0x3400, 0x3600
    out.append(('head-norm', [
        dict(op=int(VecOp.RDC_SUMSQ), n=n, a_base=A_BASE, o_base=s1),
        dict(op=int(VecOp.VEC_SCALE), n=1, a_base=s1, b_base=B_BASE,
             o_base=s2),
        dict(op=int(VecOp.VEC_ADD), n=1, a_base=s2, b_base=0x900,
             o_base=s3),
        dict(op=int(VecOp.VEC_RSQRT), n=1, a_base=s3, o_base=s4),
        dict(op=int(VecOp.VEC_SCALE), n=n, a_base=A_BASE, b_base=s4,
             o_base=t1),
        dict(op=int(VecOp.VEC_MUL), n=n, a_base=t1, b_base=0xA00,
             o_base=t2),
    ], [(A_BASE, x), (B_BASE, [f32_bits(1.0 / n)]),
        (0x900, [f32_bits(1e-6)]), (0xA00, gain)]))
    return out


# ---------------------------------------------------------------------------
# Runners
# ---------------------------------------------------------------------------


def _drive(sink, dut, desc, cycles):
    yield sink.bits.op.eq(desc['op'])
    yield sink.bits.n.eq(desc['n'])
    yield sink.bits.a_base.eq(desc.get('a_base', A_BASE))
    yield sink.bits.b_base.eq(desc.get('b_base', B_BASE))
    yield sink.bits.o_base.eq(desc.get('o_base', O_BASE))
    yield sink.valid.eq(1)
    yield
    while not (yield sink.fire):
        yield
    start = cycles['cycles']
    rejected = (yield dut.vec.done)
    yield sink.valid.eq(0)
    yield
    if not rejected:
        while not (yield dut.vec.done):
            yield
    status = Status((yield dut.vec.status))
    elements = (yield dut.vec.elements)
    elapsed = cycles['cycles'] - start
    yield
    yield
    return status, elements, elapsed


def _preload(write, preload, bb):
    for addr, words in preload:
        blob = words_to_bytes(words)
        for off in range(0, len(blob), bb):
            word = int.from_bytes(blob[off:off + bb], 'little')
            yield from tmem_write(write, addr + off, word)


def _run(dut, descs, preload, *, deadline=400000, watch_reads=False):
    """Preload, then run the descriptors back to back on ``dut`` with
    always-ready writes; return (writes, reads, [(status, elements,
    cycles)])."""
    bb = HasTRoomParams(dut.params).beat_bytes
    writes = []
    reads = []
    results = []
    shared = {'cycles': 0}

    def tx():
        yield from _preload(dut.preload, preload, bb)
        for desc in descs:
            row = yield from _drive(dut.vec.sink, dut, desc, shared)
            results.append(row)
        for _ in range(8):
            yield

    def wrdrive():
        yield Passive()
        while True:
            yield dut.vec.tmem_w.ready.eq(1)
            yield

    def watch():
        yield Passive()
        while True:
            shared['cycles'] += 1
            if watch_reads and (yield dut.vec.tmem_rreq.fire):
                reads.append((yield dut.vec.tmem_rreq.bits.addr))
            if (yield dut.vec.tmem_w.fire):
                writes.append(((yield dut.vec.tmem_w.bits.addr),
                               (yield dut.vec.tmem_w.bits.data)))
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
    sim.add_sync_process(wrdrive)
    sim.add_sync_process(watch)
    sim.add_sync_process(finish)
    sim.run()
    return writes, reads, results


def run_preload(params, descs, preload):
    """``run_unit`` over a list of preload regions, result beats
    committed into TMEM (the reads meet the writes' bank conflicts)."""
    return _run(UnitHarness(params, commit=True), descs, preload,
                watch_reads=True)


# ---------------------------------------------------------------------------
# Slow TMEM: every response withheld a pseudorandom number of cycles
# ---------------------------------------------------------------------------


class SlowTMEM(HasTRoomParams, Elaboratable):
    """The TMEM model behind a response hold.

    At each accepted request the wrapper samples a pseudorandom hold
    (an LFSR, 0..``max_hold``) and withholds the memory's response from
    the consumer for that many cycles by holding the memory's response
    ready low, so the memory keeps its one outstanding slot and its
    data stable exactly as under a slow consumer. Only the timing
    changes: the arbiter, bank-conflict and crossing latencies of the
    core, in one place.
    """

    def __init__(self, params, seed=1, max_hold=15):
        HasTRoomParams.__init__(self, params)
        self.inner = TMEM(params)
        self.max_hold = max_hold
        aw, dw = self.tmem_addr_width, self.data_width
        self.write = Decoupled(Record, [('addr', aw, Direction.FANOUT),
                                        ('data', dw, Direction.FANOUT)])
        self.rreq = Decoupled(Record, [('addr', aw, Direction.FANOUT)])
        self.rresp = Decoupled(Record, [('data', dw, Direction.FANOUT)])
        if self.tmem_clusters == 2:
            self.write_b = Decoupled(Record, [('addr', aw, Direction.FANOUT),
                                              ('data', dw, Direction.FANOUT)])
            self.rreq_b = Decoupled(Record, [('addr', aw, Direction.FANOUT)])
            self.rresp_b = Decoupled(Record, [('data', dw, Direction.FANOUT)])
        self.lfsr = Signal(16, reset=seed or 1)

    def elaborate(self, platform):
        m = Module()
        m.submodules.inner = self.inner
        lfsr = self.lfsr
        m.d.sync += lfsr.eq(Cat(lfsr[1:],
                                lfsr[11] ^ lfsr[13] ^ lfsr[14] ^ lfsr[15]))

        def cluster(tag, write, rreq, rresp):
            iwrite = getattr(self.inner, 'write' + tag)
            irreq = getattr(self.inner, 'rreq' + tag)
            irresp = getattr(self.inner, 'rresp' + tag)
            hold = Signal(7)
            sample = Mux(lfsr[:6].as_unsigned() > self.max_hold,
                         self.max_hold, lfsr[:6].as_unsigned())
            with m.If(rreq.fire):
                m.d.sync += hold.eq(sample)
            with m.Elif(irresp.valid & (hold != 0)):
                m.d.sync += hold.eq(hold - 1)
            m.d.comb += [
                write.connect(iwrite),
                rreq.connect(irreq),
                rresp.valid.eq(irresp.valid & (hold == 0)),
                rresp.bits.data.eq(irresp.bits.data),
                # The memory's response fires only with the consumer's.
                irresp.ready.eq(rresp.ready & (hold == 0)),
            ]

        cluster('', self.write, self.rreq, self.rresp)
        if self.tmem_clusters == 2:
            cluster('_b', self.write_b, self.rreq_b, self.rresp_b)
        return m


class SlowHarness(UnitHarness):
    """``UnitHarness`` with the memory behind a response hold."""

    def __init__(self, params, commit=False, seed=1, max_hold=15):
        self.params = params
        self.tmem = SlowTMEM(params, seed=seed, max_hold=max_hold)
        self.preload = self.tmem.write.clone(name='preload')
        self.vec = VectorUnit(params)
        self.commit = commit


def run_slow(params, descs, preload, *, seed=1, max_hold=15):
    return _run(SlowHarness(params, commit=True, seed=seed,
                            max_hold=max_hold), descs, preload)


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
def test_prefetch_lockstep_ops(params):
    """Every op class writes the control's beats, in order, and reads
    the control's beats."""
    for name, descs, pre in op_cases():
        _, creads, cres, pres = _same(params, name, descs, pre)
        # In region order from the first request: A's first beat.
        assert creads[0] == A_BASE, name
        # An earlier request for the same beat never delays a consumer
        # that the control's refill-on-empty schedule fed: no command
        # of the op set runs longer.
        for d, c, p in zip(descs, cres, pres):
            assert p[2] <= c[2], (name, d['op'], d['n'], c[2], p[2])
            # The unary-context ops keep the standing schedule: their
            # reads, beats and cycles are the control's.
            if d['op'] in UNARY_OPS:
                assert p[2] == c[2], (name, d['op'], d['n'], c[2], p[2])
            # The prefetch streams A for these; at the 512-bit beat
            # the elementwise ops lose their refill bubbles.
            if params['data_width'] == 512 and d['op'] in (
                    int(VecOp.VEC_ADD), int(VecOp.VEC_SUB), int(VecOp.VEC_MUL),
                    int(VecOp.VEC_PSWAP), int(VecOp.VEC_F16)) and d['n'] >= 64:
                assert p[2] < c[2], (name, d['op'], d['n'])


@pytest.mark.parametrize('params', WIDTHS)
def test_prefetch_lockstep_chains(params):
    """The launches' chains, reading committed result beats, equal the
    control's."""
    for name, descs, pre in chain_cases():
        cw, _, _, _ = _same(params, name, descs, pre)
        assert cw, name


@pytest.mark.parametrize('params', WIDTHS)
def test_prefetch_lockstep_direct_act(params):
    """The direct-ACT ops (records, never TMEM beats) equal the
    control's."""
    rng = random.Random(77)
    g4 = dict(params, vec_mul_units=4, vec_quant_pipe=True)
    n = 224
    a = rand_words(rng, n, -5, 5)
    b = rand_words(rng, n, 0.5, 1.5)
    gain_image = words_to_bytes(b).ljust(O_BASE - B_BASE, b'\0')
    gain_image += words_to_bytes([f32_bits(0.71)])
    cmds = [
        ('q_act', dict(op=int(VecOp.VEC_QUANT_ACT), n=n),
         words_to_bytes(a), None),
        ('q_act-32', dict(op=int(VecOp.VEC_QUANT_ACT), n=32),
         words_to_bytes(a[:32]), None),
        ('mul_q_act', dict(op=int(VecOp.VEC_MUL_QUANT_ACT), n=n,
                           b_base=B_BASE, o_base=0xffffffff),
         words_to_bytes(a), words_to_bytes(b)),
        ('norm_q_act', dict(op=int(VecOp.VEC_NORM_QUANT_ACT), n=n),
         words_to_bytes(a), gain_image),
    ]
    for name, desc, a_bytes, b_bytes in cmds:
        c = run_q_act(control(g4), desc, a_bytes, b_bytes=b_bytes)
        p = run_q_act(candidate(g4), desc, a_bytes, b_bytes=b_bytes)
        assert p[0] == c[0], name  # ACT records
        assert p[1] == c[1] == [], name  # no TMEM beats
        assert p[2]['status'] == c[2]['status'] == Status.OK, name
        assert p[2]['elements'] == c[2]['elements'], name


@pytest.mark.parametrize('clusters', [1, 2])
@pytest.mark.parametrize('max_hold', [3, 15, 40])
def test_prefetch_slow_memory(clusters, max_hold):
    """Under withheld responses -- shorter than a beat's consumption,
    about one, and longer than one -- the candidate still equals the
    control's beats: the elementwise ops, VEC_SMEXP's second pass over
    A, and the chains that read committed results."""
    params = dict(PARAMS, data_width=512, n_tmem_banks=8, act_max_k=2048,
                  tmem_clusters=clusters)
    rng = random.Random(11)
    n = 100
    a = rand_words(rng, n)
    b = rand_words(rng, n, 0.5, 1.5)
    elem = [
        dict(op=int(VecOp.VEC_ADD), n=n),
        dict(op=int(VecOp.VEC_MUL), n=n),
        dict(op=int(VecOp.VEC_PSWAP), n=n),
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
            pw, _, pres = run_slow(candidate(params), descs, preload,
                                   seed=seed, max_hold=max_hold)
            assert [s for s, _, _ in pres] == [Status.OK] * len(descs), \
                (name, seed)
            assert [e for _, e, _ in pres] == [e for _, e, _ in cres], \
                (name, seed)
            assert pw == cw, (name, seed)


# ---------------------------------------------------------------------------
# The schedule: same beats, fewer cycles
# ---------------------------------------------------------------------------


# The roofline record's layout: A and B in cluster 0, the product in
# cluster 1, far enough apart for the 3,072-element rows.
RA, RB, RO = 0x100, 0x8000, 0x20000


def _rate_runs(op, ns, a, b):
    descs = [dict(op=int(op), n=k, a_base=RA, b_base=RB, o_base=RO)
             for k in ns]
    pre = [(RA, a)] + ([(RB, b)] if b else [])
    return (run_preload(control(DEPLOYED), descs, pre),
            run_preload(candidate(DEPLOYED), descs, pre))


def test_prefetch_control_reproduces_roofline():
    """The harness at the deployed parameters reproduces the
    2026-12-02 roofline's control points (VEC_MUL 1,285 / 3,845 cycles
    at 1,024 / 3,072 elements), so the candidate's numbers sit on the
    same footing."""
    rng = random.Random(5)
    n = 3072
    a = rand_words(rng, n)
    b = rand_words(rng, n, -3, 3)
    (_, _, cres), _ = _rate_runs(VecOp.VEC_MUL, (1024, 3072), a, b)
    assert [c[2] for c in cres] == [1285, 3845]


@pytest.mark.parametrize('op,ab,control_rate', [
    (VecOp.VEC_MUL, True, 1.25),
    (VecOp.VEC_ADD, True, 1.25),
    (VecOp.VEC_PSWAP, False, 1.125),
    (VecOp.VEC_F16, False, 1.125),
])
def test_prefetch_elementwise_rate(op, ab, control_rate):
    """At the deployed parameters the two mechanisms attribute: the
    read prefetch alone takes A+B from 1.25 and A-only from 1.125 to
    the packer's flush rate -- 17/16 cy/elem, 33/32 for VEC_F16 whose
    beat holds thirty-two halfwords -- which the read bubbles had
    hidden, and the streaming flush takes that to 1.0. Every arm reads
    the control's beats and writes its beats."""
    rng = random.Random(6)
    n = 2048
    a = rand_words(rng, n)
    b = rand_words(rng, n, -3, 3) if ab else None
    ns = (512, 1024, 1536, 2048)
    (cw, creads, cres), (pw, preads, pres) = _rate_runs(op, ns, a, b)
    assert [s for s, _, _ in pres] == [Status.OK] * len(ns)
    assert [e for _, e, _ in pres] == [e for _, e, _ in cres]
    assert sorted(preads) == sorted(creads)
    assert pw == cw
    for c, p in zip(cres, pres):
        assert p[2] < c[2]
    c1024, c2048 = cres[1], cres[3]
    p1024, p2048 = pres[1], pres[3]
    c_rate = (c2048[2] - c1024[2]) / 1024
    p_rate = (p2048[2] - p1024[2]) / 1024
    assert c_rate == pytest.approx(control_rate, abs=0.01)
    assert p_rate == pytest.approx(1.0, abs=0.01)
    # The whole 1,024-element command runs within the start's read
    # round trips and the tail of its element count: 1,033 measured
    # against the control's 1,285 (A+B), 1,029 against 1,156 (A only).
    assert 1024 <= p1024[2] <= 1024 + 16
    assert c1024[2] - p1024[2] >= (0.15 if ab else 0.10) * c1024[2]
    # The arms on the same words: the flush alone changes nothing the
    # read bubbles did not already hide, the prefetch alone lands on
    # the packer's 17/16, and the flush alone is never slower.
    arms = {}
    for tag, arm in (('flush', flush_only), ('prefetch', prefetch_only)):
        descs = [dict(op=int(op), n=k, a_base=RA, b_base=RB, o_base=RO)
                 for k in ns]
        pre = [(RA, a)] + ([(RB, b)] if b else [])
        arms[tag] = run_preload(arm(DEPLOYED), descs, pre)
    for tag, (aw, areads, ares) in arms.items():
        assert aw == cw and sorted(areads) == sorted(creads), tag
        assert [e for _, e, _ in ares] == [e for _, e, _ in cres], tag
    f1024, f2048 = arms['flush'][2][1], arms['flush'][2][3]
    q1024, q2048 = arms['prefetch'][2][1], arms['prefetch'][2][3]
    assert (f2048[2] - f1024[2]) / 1024 == pytest.approx(control_rate,
                                                        abs=0.01)
    # The packer's flush cycle per beat: a word beat holds sixteen
    # results (17/16), VEC_F16's packed halfword beat thirty-two (33/32).
    packer_rate = 33 / 32 if op == VecOp.VEC_F16 else 17 / 16
    assert (q2048[2] - q1024[2]) / 1024 == pytest.approx(packer_rate,
                                                        abs=0.01)
    for c, f, q, p in zip(cres, arms['flush'][2], arms['prefetch'][2], pres):
        assert p[2] <= q[2] <= c[2], (c[2], q[2], p[2])
        assert f[2] <= c[2], (c[2], f[2])


@pytest.mark.parametrize('params', WIDTHS)
def test_candidate_under_write_stalls(params):
    """With the write port held not-ready at random and for long
    stretches, the candidate's beats still equal the control's: a flush
    held by the port holds its take, and the held beat beside a window
    waits with it."""
    rng = random.Random(9)
    n = 100
    a = rand_words(rng, n)
    b = rand_words(rng, n, 0.5, 1.5)
    for op in (VecOp.VEC_MUL, VecOp.VEC_ADD, VecOp.VEC_PSWAP, VecOp.VEC_F16,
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


def test_prefetch_reads_stay_inside_the_command():
    """Earlier requests, never more of them: a one-beat region reads
    one beat, a rejected descriptor reads nothing, and the last element
    of a multi-beat region leaves nothing in flight or held (the next
    command's first read is its own region's first beat)."""
    rng = random.Random(8)
    a = rand_words(rng, 64)
    b = rand_words(rng, 64)
    p = candidate(dict(PARAMS, data_width=512, n_tmem_banks=8, act_max_k=2048))
    descs = [dict(op=int(VecOp.VEC_ADD), n=16),       # one beat each
             dict(op=int(VecOp.VEC_ADD), n=4),        # a partial beat
             dict(op=int(VecOp.VEC_PSWAP), n=16),     # A only
             dict(op=int(VecOp.VEC_ADD), n=16, o_base=A_BASE)]  # rejected
    _, res = run_unit(p, descs, words_to_bytes(a), b_bytes=words_to_bytes(b))
    assert res[0]['status'] is Status.OK
    assert sorted(res[0]['reads']) == [A_BASE, B_BASE]
    assert sorted(res[1]['reads']) == [A_BASE, B_BASE]
    assert sorted(res[2]['reads']) == [A_BASE]
    assert res[3]['status'] is Status.BAD_SHAPE
    assert res[3]['reads'] == []
    descs = [dict(op=int(VecOp.VEC_MUL), n=64),
             dict(op=int(VecOp.VEC_PSWAP), n=64, a_base=B_BASE),
             dict(op=int(VecOp.VEC_SMEXP), n=64, b_base=0x900)]
    _, res = run_unit(p, descs, words_to_bytes(a), b_bytes=words_to_bytes(b))
    assert res[0]['status'] is res[1]['status'] is Status.OK
    assert sorted(res[0]['reads']) == sorted(
        [A_BASE + 64 * i for i in range(4)] + [B_BASE + 64 * i for i in range(4)])
    assert res[1]['reads'] == [B_BASE + 64 * i for i in range(4)]
    assert res[2]['status'] is Status.OK
    # SMEXP reads A's four beats twice: the max fold, then the exp pass.
    assert res[2]['reads'] == [A_BASE + 64 * i for i in range(4)] * 2
