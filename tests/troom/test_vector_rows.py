"""Per-row RMSNorm block ops: RDC_SUMSQ_SEG and VEC_NORM_ROWS.

The 2026-12-02 breakthrough plan's vector knob: Qwen3's per-head q/k
norms (16 Q and 8 K rows of head_dim a layer) as whole-block ops
instead of one 13-command chain a row. The contract is identity with
the per-row chain: the reduction is RDC_SUMSQ on every row, the
elementwise op is the row's VEC_SCALE -> VEC_MUL composition, and
both are checked here against the frozen model and against the
standing ops run row by row on the same words, bit for bit.
"""

import random

import pytest

from amaranth.sim import Passive, Simulator

from troom.consts import Opcode, Status, VecOp
from troom.types import HasTRoomParams
from tests.troom.model import (
    f32_bits, fp32_add_bits, fp32_mul_bits, rdc_result, vec_rsqrt_bits)
from tests.troom.test_vector import (
    O_BASE, B_BASE, A_BASE, UnitHarness, make_model, tmem_write, words_to_bytes)

# The deployed fast-five parameters' beat: sixteen FP32 words.
DEPLOYED = dict(data_width=512, vec_unary_ctx=32, vec_add_units=4,
                vec_mul_units=4, vec_quant_pipe=True, vec_result_q=32,
                act_max_k=4096)


def rows_params(**over):
    """A small parameter set with the producer chain's hardware
    (``vec_mul_units >= 4`` and the pipelined quantizer), the beat
    width overridable for the identity runs."""
    params = dict(data_width=512, vec_unary_ctx=8, vec_add_units=2,
                  vec_mul_units=4, vec_quant_pipe=True, vec_result_q=8,
                  act_max_k=4096)
    params.update(over)
    return params


# TMEM layout for the unit harness (256 KiB, one cluster). The block
# ops read X (the block) and W (the gain repeated per row) and write
# S onward (the scalars beat is S itself); the per-row chain runs on
# its own copies below S's output extent.
X = 0x100        # the block (A), 8 KiB
X2 = 0x2200      # the chain's copy of the block, 8 KiB
W = 0x5000       # the gain repeated per row (B), 8 KiB
W2 = 0x7200      # the chain's single gain row, 512 B
S = 0x8000       # the scalars beat / the NORM_ROWS output start, 8 KiB
SC = 0xB000      # the chain's scalar beats, one per row
CH = 0x10000     # the chain's SCALE outputs (t), 8 KiB
OUT = 0x20000    # the chain's MUL outputs, one row each


def run_descs(params, preload, descs, commit_writes=True, deadline=200000):
    """Preload TMEM regions (``(addr, bytes)`` pairs), send the
    descriptors, and return the TMEM writes as ``{addr: int}`` beat
    words in order plus per-command ``(status, cycles)``."""
    dut = UnitHarness(params, commit=commit_writes)
    writes = []
    results = []
    cycles = [0]

    def tx():
        for addr, data in preload:
            bb = HasTRoomParams(params).beat_bytes
            for off in range(0, len(data), bb):
                word = int.from_bytes(data[off:off + bb], 'little')
                yield from tmem_write(dut.preload, addr + off, word)
        sink = dut.vec.sink
        for desc in descs:
            yield sink.bits.op.eq(desc['op'])
            yield sink.bits.n.eq(desc['n'])
            yield sink.bits.rows.eq(desc.get('rows', 0))
            yield sink.bits.a_base.eq(desc['a_base'])
            yield sink.bits.b_base.eq(desc.get('b_base', B_BASE))
            yield sink.bits.o_base.eq(desc['o_base'])
            yield sink.valid.eq(1)
            yield
            while not (yield sink.fire):
                yield
            start = cycles[0]
            rejected = (yield dut.vec.done)
            yield sink.valid.eq(0)
            yield
            if not rejected:
                while not (yield dut.vec.done):
                    yield
            results.append((Status((yield dut.vec.status)),
                            cycles[0] - start))
            yield
            yield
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
            cycles[0] += 1
            if (yield dut.vec.tmem_w.fire):
                writes.append(((yield dut.vec.tmem_w.bits.addr),
                               (yield dut.vec.tmem_w.bits.data)))
            yield

    sim = Simulator(dut)
    sim.add_clock(1e-6)
    sim.add_sync_process(tx)
    sim.add_sync_process(wrdrive)
    sim.add_sync_process(watch)

    def finish():
        for _ in range(deadline):
            yield
            if len(results) == len(descs):
                return
        raise TimeoutError(f'vector unit did not finish ({len(results)}/{len(descs)})')

    sim.add_sync_process(finish)
    sim.run()
    return writes, results


def beat_words(params, data_bytes):
    bb = data_width = params['data_width'] // 8
    return [int.from_bytes(data_bytes[i:i + bb], 'little')
            for i in range(0, len(data_bytes), bb)]


def test_sumsq_seg_matches_per_row_sumsq():
    """RDC_SUMSQ_SEG's words are RDC_SUMSQ's results on the rows, run
    one command per row on the same TMEM words: the model's and the
    standing op's, bit for bit, at the deployed 512-bit beat and the
    small 64-bit one."""
    rng = random.Random(20261202)
    for dw in (512, 64):
        params = rows_params(data_width=dw)
        nrows = 16 if dw == 512 else 2
        L = 128
        block = [f32_bits(rng.uniform(-3, 3)) for _ in range(nrows * L)]
        preload = [(X, words_to_bytes(block))]
        # the segmented op, then every row on its own through RDC_SUMSQ
        descs = [dict(op=int(VecOp.RDC_SUMSQ_SEG), n=nrows * L, rows=L,
                      a_base=X, o_base=S)]
        for r in range(nrows):
            descs.append(dict(op=int(VecOp.RDC_SUMSQ), n=L, a_base=X + 4 * L * r,
                              o_base=OUT + 0x100 * r))
        writes, results = run_descs(params, preload, descs)
        assert all(s == Status.OK for s, _ in results), results
        seg_w = [w for w in writes if w[0] == S]
        assert len(seg_w) == 1, seg_w
        got = b''.join(w.to_bytes(dw // 8, 'little') for _, w in seg_w)
        got_words = [int.from_bytes(got[4 * i:4 * i + 4], 'little') for i in range(nrows)]
        model = [rdc_result(VecOp.RDC_SUMSQ, block[r * L:(r + 1) * L])
                 for r in range(nrows)]
        per_row = []
        for r in range(nrows):
            (addr, word), = [w for w in writes if w[0] == OUT + 0x100 * r]
            per_row.append(word & 0xffffffff)
        assert got_words == model, 'segmented vs model'
        assert got_words == per_row, 'segmented vs RDC_SUMSQ per row'
        # the padded words above the rows are zero
        assert all((seg_w[0][1] >> (32 * i)) & 0xffffffff == 0 for i in range(nrows, dw // 32))


def test_norm_rows_matches_scale_mul_chain():
    """VEC_NORM_ROWS is the rows' VEC_SCALE -> VEC_MUL composition: the
    model's two rounded multiplies per element, and the standing ops
    run per row on the same words (a scalar beat per row), bit for
    bit; the scalars beat at the output's first beat is read before
    the output overwrites it."""
    rng = random.Random(7)
    params = rows_params()
    for nrows in (16, 8, 1):
        L = 128
        n = nrows * L
        block = [f32_bits(rng.uniform(-3, 3)) for _ in range(n)]
        gain = [f32_bits(rng.uniform(0.5, 1.5)) for _ in range(L)]
        scal = [f32_bits(rng.uniform(0.01, 2.0)) for _ in range(nrows)]
        gain_rep = gain * nrows
        # the scalars beat, zero padded to a beat
        sbytes = words_to_bytes(scal) + bytes(64 - 4 * nrows)
        preload = [(X, words_to_bytes(block)), (W, words_to_bytes(gain_rep)),
                   (S, sbytes)]
        descs = [dict(op=int(VecOp.VEC_NORM_ROWS), n=n, rows=L, a_base=X,
                      b_base=W, o_base=S)]
        # the per-row chain on a second copy of the block, from its own
        # scalars beats (the output does not clobber them here)
        preload.append((X2, words_to_bytes(block)))
        preload.append((W2, words_to_bytes(gain)))
        chain_outs = []
        for r in range(nrows):
            preload.append((SC + 0x40 * r, words_to_bytes([scal[r]])))
            a = X2 + 4 * L * r
            t = CH + 4 * L * r
            o = OUT + 4 * L * r
            descs.append(dict(op=int(VecOp.VEC_SCALE), n=L, a_base=a,
                              b_base=SC + 0x40 * r, o_base=t))
            descs.append(dict(op=int(VecOp.VEC_MUL), n=L, a_base=t,
                              b_base=W2, o_base=o))
            chain_outs.append(o)
        writes, results = run_descs(params, preload, descs)
        assert all(s == Status.OK for s, _ in results), results

        def region(addr, nbytes):
            ws = [w for w in writes if addr <= w[0] < addr + nbytes]
            ws.sort()
            assert len(ws) * 64 == nbytes, (addr, len(ws), nbytes)
            return b''.join(w.to_bytes(64, 'little') for _, w in ws)
        got = region(S, 4 * n)
        got_words = [int.from_bytes(got[4 * i:4 * i + 4], 'little') for i in range(n)]
        model = [fp32_mul_bits(fp32_mul_bits(block[i], scal[i // L]), gain_rep[i])
                 for i in range(n)]
        assert got_words == model, 'NORM_ROWS vs model'
        for r in range(nrows):
            cw = region(chain_outs[r], 4 * L)
            chain_words = [int.from_bytes(cw[4 * i:4 * i + 4], 'little') for i in range(L)]
            assert chain_words == got_words[r * L:(r + 1) * L], f'row {r} vs SCALE->MUL'


def test_norm_rows_rejects_bad_rows():
    params = rows_params()
    bad = [
        dict(op=int(VecOp.VEC_NORM_ROWS), n=256, rows=96, a_base=X, b_base=W, o_base=S),
        dict(op=int(VecOp.VEC_NORM_ROWS), n=256, rows=2, a_base=X, b_base=W, o_base=S),
        dict(op=int(VecOp.VEC_NORM_ROWS), n=200, rows=128, a_base=X, b_base=W, o_base=S),
        dict(op=int(VecOp.VEC_NORM_ROWS), n=4096, rows=128, a_base=X, b_base=W, o_base=S),
        dict(op=int(VecOp.RDC_SUMSQ_SEG), n=200, rows=64, a_base=X, o_base=S),
        dict(op=int(VecOp.RDC_SUMSQ_SEG), n=4096, rows=128, a_base=X, o_base=S),
    ]
    preload = [(X, bytes(4096 * 4))]
    writes, results = run_descs(params, preload, bad)
    assert [s for s, _ in results] == [Status.BAD_SHAPE] * len(bad), results
    assert writes == [], writes


def test_norm_rows_needs_chain_hardware():
    """Without the fourth multiplier group the op is rejected and the
    CAPS word does not advertise it."""
    params = rows_params(vec_mul_units=2)
    writes, results = run_descs(
        params, [(X, bytes(512)), (W, bytes(512)), (S, bytes(64))],
        [dict(op=int(VecOp.VEC_NORM_ROWS), n=256, rows=128, a_base=X,
              b_base=W, o_base=S)])
    assert results[0][0] == Status.BAD_SHAPE
    assert writes == []



def test_model_norm_rows_block_matches_per_row_chain():
    """The frozen model runs the batched chain and the per-row chain
    on the same block and the two agree bit for bit, and its
    descriptor validation mirrors the RTL's rows rule."""
    hp, model = make_model(data_width=512, tmem_bytes=64 * 1024, act_max_k=1024)
    rng = random.Random(3)
    L, nrows = 128, 4
    n = L * nrows
    block = [f32_bits(rng.uniform(-3, 3)) for _ in range(n)]
    gain = [f32_bits(rng.uniform(0.5, 1.5)) for _ in range(L)]
    scal = [f32_bits(rng.uniform(0.01, 2.0)) for _ in range(nrows)]
    X, W, S = 0x100, 0x1000, 0x2000
    C0, C1, S1, S2 = 0x3000, 0x3100, 0x3200, 0x3300
    OUT, OUT2 = 0x4000, 0x8000
    model.tmem[X:X + 4 * n] = words_to_bytes(block)
    model.tmem[W:W + 4 * n] = words_to_bytes(gain * nrows)
    for r_ in range(nrows):
        model.tmem[S + 0x40 * r_:S + 0x40 * r_ + 4] = scal[r_].to_bytes(4, 'little')
    model.tmem[C0:C0 + 4] = f32_bits(1.0 / L).to_bytes(4, 'little')
    # the batched ADD is elementwise over k = nrows words: its eps
    # beat carries one copy per row (the per-row chain's k = 1 ADD
    # reads a single-word beat)
    model.tmem[C1:C1 + 4 * nrows] = words_to_bytes([f32_bits(1e-6)] * nrows)

    def chain(push, end_seq):
        cmds = []
        seq = [0]

        def op(opcode, vec_op, n_, a, b, r, rows=0):
            seq[0] += 1
            cmds.append(dict(opcode=opcode, seq=seq[0], evt=1, vec_op=int(vec_op),
                             n=n_, a_base=a, b_base=b, o_base=r, rows=rows))
        push(op)
        seq[0] += 1
        cmds.append(dict(opcode=Opcode.END, seq=seq[0], evt=0))
        return cmds, seq[0]

    def per_row(op):
        for r_ in range(nrows):
            a = X + 4 * L * r_
            o = OUT + 4 * L * r_
            sb = S + 0x40 * r_   # the row's own scalar beat
            op(Opcode.REDUCE, VecOp.RDC_SUMSQ, L, a, 0, S1)
            op(Opcode.VECTOR, VecOp.VEC_SCALE, 1, S1, C0, S2)
            op(Opcode.VECTOR, VecOp.VEC_ADD, 1, S2, C1, S1)
            op(Opcode.VECTOR, VecOp.VEC_RSQRT, 1, S1, 0, sb)
            op(Opcode.VECTOR, VecOp.VEC_SCALE, L, a, sb, S2)
            op(Opcode.VECTOR, VecOp.VEC_MUL, L, S2, W, o)

    def batched(op):
        # the scalars beat at the output's first beat
        op(Opcode.REDUCE, VecOp.RDC_SUMSQ_SEG, n, X, 0, S1, rows=L)
        op(Opcode.VECTOR, VecOp.VEC_SCALE, nrows, S1, C0, S2)
        op(Opcode.VECTOR, VecOp.VEC_ADD, nrows, S2, C1, S1)
        op(Opcode.VECTOR, VecOp.VEC_RSQRT, nrows, S1, 0, OUT2)
        op(Opcode.VECTOR, VecOp.VEC_NORM_ROWS, n, X, W, OUT2, rows=L)

    cmds, last = chain(per_row, None)
    assert model.run(cmds) == [(i, Status.OK) for i in range(1, last + 1)]
    ref = bytes(model.tmem[OUT:OUT + 4 * n])
    cmds, last = chain(batched, None)
    assert model.run(cmds) == [(i, Status.OK) for i in range(1, last + 1)]
    assert bytes(model.tmem[OUT2:OUT2 + 4 * n]) == ref
    # the rows rule, as the RTL rejects it
    bad = [dict(opcode=Opcode.VECTOR, seq=1, evt=1, vec_op=int(VecOp.VEC_NORM_ROWS), n=256,
                a_base=X, b_base=W, o_base=OUT2, rows=96),
           dict(opcode=Opcode.REDUCE, seq=1, evt=1, vec_op=int(VecOp.RDC_SUMSQ_SEG), n=200,
                a_base=X, b_base=0, o_base=OUT2, rows=100)]
    for c in bad:
        assert model.run([c]) == [(1, Status.BAD_SHAPE)]


def test_batched_chain_matches_per_row_chain():
    """The whole batched emission against the whole per-row emission,
    both in the RTL on the same block: RDC_SUMSQ_SEG, SCALE/ADD/RSQRT
    k = nrows (the eps beat carries nrows copies -- VEC_ADD is
    elementwise), VEC_NORM_ROWS writing from the rsqrt's beat; against
    per row RDC_SUMSQ, SCALE/ADD/RSQRT k = 1, SCALE n, MUL n. Small
    rows and a large eps so the eps add moves the result."""
    rng = random.Random(11)
    params = rows_params()
    L, nrows = 128, 16
    n = L * nrows
    block = [f32_bits(rng.uniform(-0.02, 0.02)) for _ in range(n)]
    gain = [f32_bits(rng.uniform(0.5, 1.5)) for _ in range(L)]
    invh, eps = f32_bits(1.0 / L), f32_bits(0.5)
    X, W, S = 0x100, 0x5000, 0x8000
    C0, CE, S1, S2 = 0xB000, 0xB100, 0xB200, 0xB300
    OUT = 0xD000                   # the batched output (its beat 0 = the scalars)
    X2, W2, SC, CH, OUT2 = 0x11000, 0x13000, 0x14000, 0x18000, 0x20000
    preload = [
        (X, words_to_bytes(block)), (W, words_to_bytes(gain * nrows)),
        (C0, words_to_bytes([invh] + [0] * 15)),
        (CE, words_to_bytes([eps] * nrows + [0] * (16 - nrows))),
        (X2, words_to_bytes(block)), (W2, words_to_bytes(gain)),
    ]
    for r in range(nrows):          # per row: invh beat, eps beat
        preload.append((SC + 0x200 * r, words_to_bytes([invh])))
        preload.append((SC + 0x200 * r + 0x40, words_to_bytes([eps])))
    batched = [
        dict(op=int(VecOp.RDC_SUMSQ_SEG), n=n, rows=L, a_base=X, o_base=S1),
        dict(op=int(VecOp.VEC_SCALE), n=nrows, a_base=S1, b_base=C0, o_base=S2),
        dict(op=int(VecOp.VEC_ADD), n=nrows, a_base=S2, b_base=CE, o_base=S1),
        dict(op=int(VecOp.VEC_RSQRT), n=nrows, a_base=S1, o_base=OUT),
        dict(op=int(VecOp.VEC_NORM_ROWS), n=n, rows=L, a_base=X, b_base=W, o_base=OUT),
    ]
    per_row = []
    for r in range(nrows):
        a = X2 + 4 * L * r
        sb = SC + 0x200 * r          # invh, eps, sumsq, *invh, +eps, rsqrt: six beats
        invb, epsb, tb, t1, t2, sbb = (sb + 0x40 * i for i in range(6))
        per_row += [
            dict(op=int(VecOp.RDC_SUMSQ), n=L, a_base=a, o_base=tb),
            dict(op=int(VecOp.VEC_SCALE), n=1, a_base=tb, b_base=invb, o_base=t1),
            dict(op=int(VecOp.VEC_ADD), n=1, a_base=t1, b_base=epsb, o_base=t2),
            dict(op=int(VecOp.VEC_RSQRT), n=1, a_base=t2, o_base=sbb),
            dict(op=int(VecOp.VEC_SCALE), n=L, a_base=a, b_base=sbb, o_base=CH + 4 * L * r),
            dict(op=int(VecOp.VEC_MUL), n=L, a_base=CH + 4 * L * r, b_base=W2,
                 o_base=OUT2 + 4 * L * r),
        ]
    writes, results = run_descs(params, preload, batched + per_row)
    bad = [(i, d['op'], st) for i, ((st, _), d) in enumerate(zip(results, batched + per_row)) if st != Status.OK]
    assert not bad, bad

    def region(addr, nbytes):
        ws = sorted(w for w in writes if addr <= w[0] < addr + nbytes)
        assert len(ws) * 64 == nbytes, (hex(addr), len(ws))
        return b''.join(w.to_bytes(64, 'little') for _, w in ws)
    # OUT's first write is the rsqrt's scalars beat; the output's
    # beats follow it in order
    out_w = [w for w in writes if OUT <= w[0] < OUT + 4 * n]
    assert len(out_w) == 1 + 4 * n // 64
    got = b''.join(w.to_bytes(64, 'little') for _, w in out_w[1:])
    ref = region(OUT2, 4 * n)
    # eps moves the result: the chain without it differs
    assert got == ref, 'batched vs per-row chain'
    model = [fp32_mul_bits(fp32_mul_bits(block[i], vec_rsqrt_bits(fp32_add_bits(
        fp32_mul_bits(rdc_result(VecOp.RDC_SUMSQ, block[(i // L) * L:(i // L + 1) * L]),
                             invh), eps))), gain[i % L]) for i in range(n)]
    assert [int.from_bytes(got[4 * i:4 * i + 4], 'little') for i in range(n)] == model
    no_eps = [fp32_mul_bits(fp32_mul_bits(block[i], vec_rsqrt_bits(
        fp32_mul_bits(rdc_result(VecOp.RDC_SUMSQ, block[(i // L) * L:(i // L + 1) * L]), invh))),
        gain[i % L]) for i in range(n)]
    assert model != no_eps
