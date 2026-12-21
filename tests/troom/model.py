"""Executable reference model for the troom command contract.

Implements the semantics the engine promises so RTL runs can be
compared against an independent executable specification:

* ordered issue with one completion record per command, in issue order,
* ``SIGNAL`` sets an event, ``WAIT`` retires on a set event and clears
  it, ``END`` completes after draining earlier commands,
* 2D DMA descriptor semantics: beat alignment of every field, TMEM
  range checking row by row, and byte-exact data movement. Beats move
  before errors are observed, as in the RTL: a bus fault fails the
  response rather than the data stream, and a range error stops after
  the in-range prefix,
* status precedence ``BAD_ALIGN`` > ``DMA_ERROR`` > ``BAD_RANGE`` >
  ``OK``,
* the reviewed MATMUL numerical contract: per-format GGUF unpack
  algebra, the integer chain-end combines with their exactness bounds,
  segment/epilogue ordering (``isum_4``), and the ordered FP32
  epilogue with round-to-nearest-even at every step,
* the VECTOR/REDUCE numerical contract: bit-exact FP32
  add/subtract/multiply (double-rounding safe through Python's
  binary64), canonical-NaN policy, the ``isum_4`` reduction placement
  with its paired fold, and the RISC-V ``fmax`` maximum, with the same
  descriptor validation precedence as the RTL,
* the unary transcendental contract (``VEC_EXP2``/``VEC_RECIP``/
  ``VEC_RSQRT``): fixed rounded-op sequences over bit-exact
  ``FPURec`` table seeds, a frozen special-value/clamp table, and
  ulp-bounded accuracy against a binary64 reference.

The DMA part of the model executes commands synchronously. The RTL
issues them asynchronously but completes them in acceptance order, so
completion sequences and final memory states agree as long as events
are not reused by concurrently in-flight commands, which the model
rejects.

The weight pack/unpack below is written from llama.cpp's
``ggml-common.h`` layouts and ``ggml-quants.c`` reference decoders,
independently of ``troom/unpack.py``, so RTL and model agreement
exercises two separate readings of the formats.
"""

import math
import struct

from room.fpu import FPURec

from troom.abi import SG1_BEAT_BYTES, SG1_DEFAULT_PL_BEATS, SG1_STRIPE_BEATS
from troom.consts import (
    Format,
    Opcode,
    Status,
    VecOp,
    VEC_ELEMENTWISE,
    VEC_READS_B,
    VEC_REDUCTIONS,
)
from troom.types import HasTRoomParams


def dma_cmd(opcode,
            seq,
            evt=0,
            dram_addr=0,
            tmem_addr=0,
            row_bytes=0,
            rows=0,
            dram_stride=0,
            tmem_stride=0,
            force_error=False):
    """Build a LOAD_2D/STORE_2D command dictionary for the model."""
    return dict(opcode=opcode,
                seq=seq,
                evt=evt,
                dram_addr=dram_addr,
                tmem_addr=tmem_addr,
                row_bytes=row_bytes,
                rows=rows,
                dram_stride=dram_stride,
                tmem_stride=tmem_stride,
                force_error=force_error)


def simple_cmd(opcode, seq, evt=0):
    return dict(opcode=opcode, seq=seq, evt=evt)


class TRoomModel:
    """Reference model over bytearrays for DRAM and TMEM."""

    def __init__(self, params, dram, tmem):
        self.hp = HasTRoomParams(params)
        self.dram = dram
        self.tmem = tmem
        self.events = [False] * self.hp.n_events

    def run(self, cmds):
        """Execute commands, returning ``[(seq, Status), ...]``."""
        completions = []
        for cmd in cmds:
            opcode = cmd['opcode']
            if opcode is Opcode.SIGNAL:
                self.events[cmd['evt']] = True
                completions.append((cmd['seq'], Status.OK))
            elif opcode is Opcode.WAIT:
                if not self.events[cmd['evt']]:
                    raise AssertionError(
                        'model WAIT on a clear event would deadlock the '
                        'RTL; tests must only pair WAIT with events set '
                        'by earlier commands')
                self.events[cmd['evt']] = False
                completions.append((cmd['seq'], Status.OK))
            elif opcode in (Opcode.LOAD_2D, Opcode.STORE_2D):
                status = self._dma(cmd)
                self.events[cmd['evt']] = True
                completions.append((cmd['seq'], status))
            elif opcode in (Opcode.VECTOR, Opcode.REDUCE):
                status = self._vector(cmd)
                self.events[cmd['evt']] = True
                completions.append((cmd['seq'], status))
            elif opcode is Opcode.END:
                completions.append((cmd['seq'], Status.OK))
                break
            else:
                completions.append((cmd['seq'], Status.UNIMPLEMENTED))
        return completions

    def _dma(self, cmd):
        hp = self.hp
        if (cmd['row_bytes'] == 0 or cmd['rows'] == 0
                or cmd['dram_addr'] % hp.beat_bytes
                or cmd['tmem_addr'] % hp.beat_bytes
                or cmd['row_bytes'] % hp.beat_bytes
                or cmd['dram_stride'] % hp.beat_bytes
                or cmd['tmem_stride'] % hp.beat_bytes):
            return Status.BAD_ALIGN

        # Like the RTL, beats move before an error is observed: a bus
        # fault fails the response, not the data stream, and a range
        # error stops after the in-range prefix.
        store = cmd['opcode'] is Opcode.STORE_2D
        row_bytes = cmd['row_bytes']
        range_error = False
        for row in range(cmd['rows']):
            toff = cmd['tmem_addr'] + row * cmd['tmem_stride']
            if toff + row_bytes > hp.tmem_bytes:
                range_error = True
                break
            doff = cmd['dram_addr'] + row * cmd['dram_stride']
            if store:
                self.dram[doff:doff + row_bytes] = self.tmem[toff:toff +
                                                             row_bytes]
            else:
                self.tmem[toff:toff + row_bytes] = self.dram[doff:doff +
                                                             row_bytes]
        if cmd['force_error']:
            return Status.DMA_ERROR
        if range_error:
            return Status.BAD_RANGE
        return Status.OK

    def _vector(self, cmd):
        """Execute one VECTOR/REDUCE command against TMEM.

        Validation mirrors the RTL exactly: the opcode must name a
        sub-operation of its own class (checked by ``Core`` at issue
        there), then the unit checks shape (non-zero count, no output
        overlap with a read input -- B is unread by the reductions
        and the unary transcendentals), alignment, and range, in
        that precedence.
        """
        hp = self.hp
        bb = hp.beat_bytes
        opcode = cmd['opcode']
        raw_op = cmd['vec_op']

        # Mirrors Core's class decode: the opcode must name a
        # sub-operation of its own class; reserved encodings (and any
        # non-member value) match neither set.
        elem_ints = tuple(int(o) for o in VEC_ELEMENTWISE)
        rdc_ints = tuple(int(o) for o in VEC_REDUCTIONS)
        if opcode is Opcode.VECTOR:
            cls_ok = raw_op in elem_ints
        else:
            cls_ok = raw_op in rdc_ints
        if not cls_ok:
            return Status.BAD_SHAPE
        op = VecOp(raw_op)

        n = cmd['n']

        def pad(b):
            return -(-b // bb) * bb

        # Only operations that read the B region check it: the binary
        # elementwise ops and VEC_SCALE's scalar beat. The unary
        # transcendentals and the reductions ignore ``b_base``
        # entirely; VEC_QUANT and VEC_SMEXP instead write their
        # second output there.
        reads_b = op in VEC_READS_B
        quant = op is VecOp.VEC_QUANT
        f16 = op is VecOp.VEC_F16
        pswap = op is VecOp.VEC_PSWAP
        smexp = op is VecOp.VEC_SMEXP
        sumsq_seg = op is VecOp.RDC_SUMSQ_SEG
        norm_rows = op is VecOp.VEC_NORM_ROWS
        # The per-row block ops' rows word is the row length: a power
        # of two >= 4 dividing n, at most beat_bytes / 4 rows.
        rows = cmd.get('rows', 0)
        rows_bad = (sumsq_seg or norm_rows) and (
            (rows & (rows - 1)) != 0 or rows < 4
            or n % rows != 0 or n > rows * (bb // 4))

        a_bytes = pad(4 * n)
        b_bytes = bb if op is VecOp.VEC_SCALE else a_bytes
        o_bytes = bb if opcode is Opcode.REDUCE else a_bytes
        if quant:
            nsegs = -(-n // 32)
            o_bytes = pad(32 * nsegs)
            b_bytes = pad(8 * nsegs)
        if f16:
            o_bytes = pad(2 * n)
        if smexp:
            b_bytes = bb

        def overlap(x_base, x_bytes, y_base, y_bytes):
            return (x_base < y_base + y_bytes and y_base < x_base + x_bytes)

        shape_bad = (n == 0) \
            or overlap(cmd['o_base'], o_bytes, cmd['a_base'], a_bytes) \
            or (reads_b and overlap(cmd['o_base'], o_bytes,
                                    cmd['b_base'], b_bytes)) \
            or (quant and (overlap(cmd['o_base'], o_bytes,
                                   cmd['b_base'], b_bytes)
                           or overlap(cmd['b_base'], b_bytes,
                                      cmd['a_base'], a_bytes))) \
            or (smexp and (overlap(cmd['o_base'], o_bytes,
                                   cmd['b_base'], b_bytes)
                           or overlap(cmd['b_base'], b_bytes,
                                      cmd['a_base'], a_bytes))) \
            or (pswap and n % 2) \
            or rows_bad
        align_bad = (cmd['a_base'] % bb or cmd['o_base'] % bb
                     or (reads_b and cmd['b_base'] % bb)
                     or ((quant or smexp) and cmd['b_base'] % bb))
        range_bad = (cmd['a_base'] + a_bytes > hp.tmem_bytes
                     or cmd['o_base'] + o_bytes > hp.tmem_bytes
                     or (reads_b and cmd['b_base'] + b_bytes > hp.tmem_bytes)
                     or (quant and cmd['b_base'] + b_bytes > hp.tmem_bytes)
                     or (smexp and cmd['b_base'] + b_bytes > hp.tmem_bytes))
        if shape_bad:
            return Status.BAD_SHAPE
        if align_bad:
            return Status.BAD_ALIGN
        if range_bad:
            return Status.BAD_RANGE

        def word(base, i):
            off = base + 4 * i
            return int.from_bytes(self.tmem[off:off + 4], 'little')

        if quant:
            qblob, mblob = vec_quant_regions(
                [word(cmd['a_base'], i) for i in range(n)], bb)
            self.tmem[cmd['o_base']:cmd['o_base'] + o_bytes] = qblob
            self.tmem[cmd['b_base']:cmd['b_base'] + b_bytes] = mblob
            return Status.OK

        if f16:
            # The frozen narrow (fp32_to_fp16_rne_bits == the RTL's
            # Fp32To16 == ggml's compute conversion), packed two
            # halfwords per word with a zero-padded final partial beat.
            blob = b''.join(
                fp32_to_fp16_rne_bits(word(cmd['a_base'], i)).to_bytes(
                    2, 'little') for i in range(n))
            self.tmem[cmd['o_base']:cmd['o_base'] + o_bytes] = \
                blob + bytes(o_bytes - len(blob))
            return Status.OK

        if pswap:
            # Pure data movement: adjacent element pairs exchanged,
            # exact bit patterns, zero-padded final partial beat.
            a = [word(cmd['a_base'], i) for i in range(n)]
            out = [a[i ^ 1] for i in range(n)]
            blob = b''.join(w.to_bytes(4, 'little') for w in out)
            self.tmem[cmd['o_base']:cmd['o_base'] + o_bytes] = \
                blob + bytes(o_bytes - len(blob))
            return Status.OK

        if smexp:
            # The fused softmax body: the composed five-op chain
            # (RDC_MAX -> VEC_SCALE/VEC_SUB shift -> VEC_EXP2 ->
            # RDC_SUM) over the masked-score region, both products
            # emitted. Every rounding point is the standing ops'.
            words = [word(cmd['a_base'], i) for i in range(n)]
            out, result = smexp_regions(words)
            self.tmem[cmd['o_base']:cmd['o_base'] + o_bytes] = \
                out + bytes(o_bytes - len(out))
            self.tmem[cmd['b_base']:cmd['b_base'] + bb] = \
                result.to_bytes(4, 'little') + bytes(bb - 4)
            return Status.OK

        if norm_rows:
            # the rows' VEC_SCALE -> VEC_MUL composition in one pass:
            # the per-row scalar s[i // rows] read from the r_base
            # beat (the output's first beat, read before it is
            # overwritten), the gain repeated per row in b.
            out = [
                vec_word(VecOp.VEC_MUL,
                         vec_word(VecOp.VEC_SCALE, word(cmd['a_base'], i),
                                  word(cmd['o_base'], i // rows)),
                         word(cmd['b_base'], i))
                for i in range(n)
            ]
            blob = b''.join(w.to_bytes(4, 'little') for w in out)
            self.tmem[cmd['o_base']:cmd['o_base'] + o_bytes] = \
                blob + bytes(o_bytes - len(blob))
            return Status.OK

        if sumsq_seg:
            # one RDC_SUMSQ fold per consecutive row, the rows'
            # results as the contiguous words of one zero-padded beat
            a = [word(cmd['a_base'], i) for i in range(n)]
            out = [rdc_result(VecOp.RDC_SUMSQ, a[r * rows:(r + 1) * rows])
                   for r in range(n // rows)]
            blob = b''.join(w.to_bytes(4, 'little') for w in out)
            self.tmem[cmd['o_base']:cmd['o_base'] + o_bytes] = \
                blob + bytes(o_bytes - len(blob))
            return Status.OK

        if opcode is Opcode.VECTOR:
            a = [word(cmd['a_base'], i) for i in range(n)]
            b = [
                word(cmd['b_base'], 0 if op is VecOp.VEC_SCALE else i)
                for i in range(n)
            ] if reads_b else [0] * n
            out = [vec_word(op, a[i], b[i]) for i in range(n)]
            blob = b''.join(w.to_bytes(4, 'little') for w in out)
            self.tmem[cmd['o_base']:cmd['o_base'] + o_bytes] = \
                blob + bytes(o_bytes - len(blob))
        else:
            a = [word(cmd['a_base'], i) for i in range(n)]
            result = rdc_result(op, a)
            blob = result.to_bytes(4, 'little')
            self.tmem[cmd['o_base']:cmd['o_base'] + o_bytes] = \
                blob + bytes(o_bytes - len(blob))
        return Status.OK


# ---------------------------------------------------------------------------
# MATMUL numerical contract
# ---------------------------------------------------------------------------

SEG_LEN = 32
QK_SUPER = 256

BLOCK_BYTES = {
    Format.Q5_0: 22,
    Format.Q8_0: 34,
    Format.Q4_K: 144,
    Format.Q6_K: 210,
}

BLOCK_SEGS = {
    Format.Q5_0: 1,
    Format.Q8_0: 1,
    Format.Q4_K: QK_SUPER // SEG_LEN,
    Format.Q6_K: QK_SUPER // SEG_LEN,
}

# Largest segment partial each format can produce, from the plan's
# bounds proof: |w| * |a| * 32 products, then the sub-scale combine.
#   Q8_0: 32 * 128 * 128                      = 524,288
#   Q5_0: 32 *  16 * 128                      =  65,536
#   Q4_K: 63 * (32 * 15 * 128)                = 3,870,720
#   Q6_K: 128 * 2 * (16 * 32 * 128)           = 16,777,216
# All are <= 2^24, so INT32 -> FP32 conversion is exact and the sums
# never overflow a signed INT32 chain-end combine.
SEGMENT_BOUND = {
    Format.Q5_0: 32 * 16 * 128,
    Format.Q8_0: 32 * 128 * 128,
    Format.Q4_K: 63 * 32 * 15 * 128,
    Format.Q6_K: 128 * 2 * 16 * 32 * 128,
}


def f32(x):
    """Round to the nearest FP32 value (round-to-nearest-even)."""
    return struct.unpack('<f', struct.pack('<f', x))[0]


def f32_bits(x):
    return struct.unpack('<I', struct.pack('<f', x))[0]


def bits_to_f32(bits):
    return struct.unpack('<f', struct.pack('<I', bits))[0]


def fp16_to_f32(h):
    """Exact FP16 bit pattern -> Python float."""
    return struct.unpack('<e', struct.pack('<H', h))[0]


def f32_to_fp16_bits(x):
    return struct.unpack('<H', struct.pack('<e', f32(x)))[0]


def _sgn8(v):
    return v - 256 if v >= 128 else v


def _round_half_away(x):
    return math.floor(x + 0.5) if x >= 0 else math.ceil(x - 0.5)


def _pack_k4_scales(sc, mi):
    """Pack 8 unsigned 6-bit (sc, mi) pairs into Q4_K's 12 bytes.

    Inverse of the ``get_scale_min_k4`` decoder: pairs 0..3 take the
    low 6 bits of bytes j and j+4; pairs 4..7 scatter their high bits
    into the top 2 bits of bytes j-4, j, j+4 and the halves of j+4+4.
    """
    q = bytearray(12)
    for j in range(4):
        q[j] = (sc[j] & 63) | ((sc[j + 4] >> 4) << 6)
        q[j + 4] = (mi[j] & 63) | ((mi[j + 4] >> 4) << 6)
        q[j + 8] = (sc[j + 4] & 0xF) | ((mi[j + 4] & 0xF) << 4)
    return bytes(q)


def _unpack_k4_scales(q):
    sc = []
    mi = []
    for j in range(8):
        if j < 4:
            sc.append(q[j] & 63)
            mi.append(q[j + 4] & 63)
        else:
            sc.append((q[j + 4] & 0xF) | ((q[j - 4] >> 6) << 4))
            mi.append((q[j + 4] >> 4) | ((q[j] >> 6) << 4))
    return sc, mi


def split_sg1_payload(payload, pl_beats=SG1_DEFAULT_PL_BEATS):
    """Return packed (PL bytes, PS bytes) for a striped SG1 descriptor.

    Upload the returned byte strings to dram_addr and w_base. Upload the
    original scale stream separately at dram_stride in PL DDR.
    """
    if not 0 <= pl_beats < SG1_STRIPE_BEATS:
        raise ValueError('PL beats must be between 0 and 31')
    if pl_beats == 0:
        pl_beats = SG1_DEFAULT_PL_BEATS
    if len(payload) % SG1_BEAT_BYTES:
        raise ValueError('SG1 payload must contain whole 64-byte beats')
    pl, ps = bytearray(), bytearray()
    chunk_bytes = SG1_STRIPE_BEATS * SG1_BEAT_BYTES
    pl_bytes = pl_beats * SG1_BEAT_BYTES
    for offset in range(0, len(payload), chunk_bytes):
        pl.extend(payload[offset:offset + pl_bytes])
        ps.extend(payload[offset + pl_bytes:offset + chunk_bytes])
    return bytes(pl), bytes(ps)


def hbm_stripe_split(payload, n_ports, stripe):
    """Per-port images of a payload striped across ``n_ports`` HBM ports.

    The host mirror of ``troom.stream.StripeMap`` and of the PCIe
    driver's scatter: stripe ``i`` of the logical ``payload`` (``stripe``
    bytes) lives in port ``i % n_ports`` at ``(i // n_ports) * stripe``,
    so each port holds its stripes in order as one linear range. Returns
    ``n_ports`` byte strings whose lengths sum to ``len(payload)``; the
    last stripe may be short and then so is the last port's image.
    """
    if n_ports < 1 or n_ports & (n_ports - 1) or stripe < 1 or stripe & (stripe - 1):
        raise ValueError('ports and stripe must be powers of two')
    images = [bytearray() for _ in range(n_ports)]
    for index, start in enumerate(range(0, len(payload), stripe)):
        images[index % n_ports] += payload[start:start + stripe]
    return tuple(bytes(image) for image in images)


def hbm_stripe_gather(images, stripe, length):
    """The logical payload back from per-port images (``hbm_stripe_split``)."""
    images = tuple(bytes(image) for image in images)
    payload = bytearray()
    index = 0
    while len(payload) < length:
        image = images[index % len(images)]
        offset = (index // len(images)) * stripe
        payload += image[offset:offset + stripe]
        index += 1
    return bytes(payload[:length])


def pack_row(fmt, segs):
    """Pack per-segment logical fields into device-format row bytes.

    Each segment dict carries ``w`` (32 weights in the format's decoded
    integer range) plus its scale fields: ``d``/``dmin`` as FP16 bit
    patterns, Q4_K's ``mi`` and per-segment scale ``sc0``, Q6_K's two
    signed chain scales ``sc0``/``sc1``. K-quant blocks take 8 segments
    at a time sharing one ``d`` (and ``dmin``).
    """
    out = bytearray()
    if fmt is Format.Q5_0:
        for s in segs:
            qs = bytearray(16)
            qh = 0
            for i in range(SEG_LEN):
                code = s['w'][i] + 16
                assert 0 <= code <= 31
                if i < 16:
                    qs[i] |= code & 0xF
                else:
                    qs[i - 16] |= (code & 0xF) << 4
                qh |= ((code >> 4) & 1) << i
            out += s['d'].to_bytes(2, 'little')
            out += qh.to_bytes(4, 'little')
            out += bytes(qs)
    elif fmt is Format.Q8_0:
        for s in segs:
            out += s['d'].to_bytes(2, 'little')
            out += bytes(x & 0xFF for x in s['w'])
    elif fmt is Format.Q4_K:
        for b in range(len(segs) // 8):
            blk = segs[8 * b:8 * b + 8]
            out += blk[0]['d'].to_bytes(2, 'little')
            out += blk[0]['dmin'].to_bytes(2, 'little')
            out += _pack_k4_scales([s['sc0'] for s in blk],
                                   [s['mi'] for s in blk])
            qs = bytearray(128)
            for j in range(8):
                for l in range(SEG_LEN):
                    qs[32 * (j // 2) + l] |= (blk[j]['w'][l] & 0xF) \
                        << (4 if j % 2 else 0)
            out += bytes(qs)
    elif fmt is Format.Q6_K:
        for b in range(len(segs) // 8):
            blk = segs[8 * b:8 * b + 8]
            w256 = [x for s in blk for x in s['w']]
            ql = bytearray(128)
            qh = bytearray(64)
            for h in range(2):
                for l in range(32):
                    codes = [
                        w256[128 * h + off + l] + 32 for off in (0, 32, 64, 96)
                    ]
                    for c in codes:
                        assert 0 <= c <= 63
                    ql[64 * h + l] |= codes[0] & 0xF
                    ql[64 * h + l + 32] |= codes[1] & 0xF
                    ql[64 * h + l] |= (codes[2] & 0xF) << 4
                    ql[64 * h + l + 32] |= (codes[3] & 0xF) << 4
                    qh[32 * h + l] = (((codes[0] >> 4) & 3)
                                      | (((codes[1] >> 4) & 3) << 2)
                                      | (((codes[2] >> 4) & 3) << 4)
                                      | (((codes[3] >> 4) & 3) << 6))
            out += bytes(ql) + bytes(qh)
            out += bytes(s & 0xFF for s2 in blk
                         for s in (s2['sc0'], s2['sc1']))
            out += blk[0]['d'].to_bytes(2, 'little')
    else:
        raise ValueError(f'unsupported format {fmt}')
    return bytes(out)


def unpack_row(fmt, data):
    """Unpack device-format row bytes into per-segment logical fields.

    The mirror of ``pack_row``, written straight from the GGUF
    reference decoders: Q4_K's nibble pairs interleave two segments per
    byte, Q6_K splits every element across a ql nibble and a 2-bit qh
    plane, and the scale planes follow the layouts above.
    """
    BB = BLOCK_BYTES[fmt]
    assert len(data) % BB == 0
    segs = []
    for b in range(len(data) // BB):
        blk = data[b * BB:(b + 1) * BB]
        if fmt is Format.Q5_0:
            d = int.from_bytes(blk[0:2], 'little')
            qh = int.from_bytes(blk[2:6], 'little')
            qs = blk[6:22]
            w = []
            for i in range(SEG_LEN):
                nib = (qs[i] & 0xF) if i < 16 else (qs[i - 16] >> 4)
                w.append((nib | (((qh >> i) & 1) << 4)) - 16)
            segs.append(dict(w=w, d=d, dmin=0, mi=0, sc0=0, sc1=0))
        elif fmt is Format.Q8_0:
            d = int.from_bytes(blk[0:2], 'little')
            w = [_sgn8(v) for v in blk[2:34]]
            segs.append(dict(w=w, d=d, dmin=0, mi=0, sc0=0, sc1=0))
        elif fmt is Format.Q4_K:
            d = int.from_bytes(blk[0:2], 'little')
            dmin = int.from_bytes(blk[2:4], 'little')
            sc, mi = _unpack_k4_scales(blk[4:16])
            qs = blk[16:144]
            for j in range(8):
                w = []
                for l in range(SEG_LEN):
                    byte = qs[32 * (j // 2) + l]
                    w.append((byte >> 4) if j % 2 else (byte & 0xF))
                segs.append(
                    dict(w=w, d=d, dmin=dmin, mi=mi[j], sc0=sc[j], sc1=0))
        elif fmt is Format.Q6_K:
            ql = blk[0:128]
            qh = blk[128:192]
            sc8 = blk[192:208]
            d = int.from_bytes(blk[208:210], 'little')
            for j in range(8):
                h, q = divmod(j, 4)
                w = []
                for l in range(SEG_LEN):
                    base = 64 * h + l + (32 if q % 2 else 0)
                    lo = (ql[base] >> 4) if q >= 2 else (ql[base] & 0xF)
                    hb = (qh[32 * h + l] >> (2 * q)) & 3
                    w.append((lo | (hb << 4)) - 32)
                segs.append(
                    dict(w=w,
                         d=d,
                         dmin=0,
                         mi=0,
                         sc0=_sgn8(sc8[8 * h + 2 * q]),
                         sc1=_sgn8(sc8[8 * h + 2 * q + 1])))
        else:
            raise ValueError(f'unsupported format {fmt}')
    return segs


def seg_combine(fmt, wseg, quants):
    """Integer chain-end combine: the two 16-product chain partials and
    the format's sub-scale multiplication, exact in signed INT32."""
    P0 = sum(wseg['w'][i] * quants[i] for i in range(16))
    P1 = sum(wseg['w'][i] * quants[i] for i in range(16, SEG_LEN))
    if fmt in (Format.Q5_0, Format.Q8_0):
        S = P0 + P1
    elif fmt is Format.Q4_K:
        S = wseg['sc0'] * (P0 + P1)
    else:
        S = wseg['sc0'] * P0 + wseg['sc1'] * P1
    assert abs(S) <= SEGMENT_BOUND[fmt], (fmt, S)
    return S


def quantize_act_q8_0(x):
    """Q8_0-style activation block: FP16 scale over 32, INT8 quants."""
    amax = max(abs(v) for v in x)
    if amax == 0:
        quants = [0] * SEG_LEN
    else:
        d = f32(amax / 127.0)
        quants = [max(-128, min(127, _round_half_away(v / d))) for v in x]
        quants = [float(q) for q in quants]
    d16 = f32_to_fp16_bits(f32(amax / 127.0)) if amax else 0
    return dict(quants=[int(q) for q in quants],
                s_act=f32_bits(fp16_to_f32(d16)),
                sum_a=sum(int(q) for q in quants))


def quantize_act_q8_k(x):
    """Q8_K-style activation block: FP32 scale over 256, INT8 quants.

    The per-32 signed sum the Q4_K correction needs would come from the
    per-16 sums; this host-side builder simply sums the quants, which
    is the same integer.
    """
    amax = max(abs(v) for v in x)
    if amax == 0:
        quants = [0] * QK_SUPER
        d = 0.0
    else:
        d = f32(amax / 127.0)
        quants = [max(-128, min(127, _round_half_away(v / d))) for v in x]
    segs = []
    for j in range(QK_SUPER // SEG_LEN):
        q32 = [int(q) for q in quants[32 * j:32 * j + 32]]
        segs.append(dict(quants=q32, s_act=f32_bits(d), sum_a=sum(q32)))
    return segs


def build_act(fmt, vec):
    """Quantize a float vector into ACT segments for a weight format.

    Q5_0/Q8_0 weights pair with Q8_0-style activation blocks; K-quants
    pair with Q8_K-style blocks, whose per-256 scale replicates across
    the super-block's eight segments.
    """
    if fmt in (Format.Q4_K, Format.Q6_K):
        assert len(vec) % QK_SUPER == 0
        out = []
        for i in range(len(vec) // QK_SUPER):
            out += quantize_act_q8_k(vec[QK_SUPER * i:QK_SUPER * (i + 1)])
        return out
    assert len(vec) % SEG_LEN == 0
    return [
        quantize_act_q8_0(vec[32 * j:32 * j + 32])
        for j in range(len(vec) // SEG_LEN)
    ]


def row_bytes(fmt, k):
    nblocks = k // (QK_SUPER if fmt in (Format.Q4_K, Format.Q6_K) else SEG_LEN)
    return nblocks * BLOCK_BYTES[fmt]


def mm_segments(fmt, k, rows, weight_rows, act, n_outputs=2):
    """Reference chain-end records, in launch order.

    ``weight_rows`` is the list of ``rows`` packed device-format rows;
    ``act`` is ``build_act`` output (or any per-segment quants/scale/
    sum image). The returned records match the matrix unit's output
    stream field for field, including the row-pair order and the masked
    lane of a final odd row.
    """
    nsegs = k // SEG_LEN
    pairs = (rows + n_outputs - 1) // n_outputs
    seg_rows = [unpack_row(fmt, weight_rows[r]) for r in range(rows)]

    recs = []
    for pair in range(pairs):
        for j in range(nsegs):
            rec = dict(fmt=fmt,
                       seg_k=j,
                       row_last=(j == nsegs - 1),
                       s_act=act[j]['s_act'],
                       sum_a=act[j]['sum_a'],
                       row_mask=0)
            for p in range(n_outputs):
                row = n_outputs * pair + p
                if row >= rows:
                    continue
                wseg = seg_rows[row][j]
                rec[f'S{p}'] = seg_combine(fmt, wseg, act[j]['quants'])
                rec[f'row{p}'] = row
                rec[f'd{p}'] = wseg['d']
                rec[f'dmin{p}'] = wseg['dmin']
                rec[f'mi{p}'] = wseg['mi']
                rec['row_mask'] |= 1 << p
            recs.append(rec)
    return recs


def mm_row_results(records):
    """Ordered FP32 epilogue over the reference records, per output row.

    For segment k of a row:

    .. code-block:: text

        u_k = R(R(float(S_k) * d) * s_act)
        v_k = R(R(float(mi_k * sum_a_k) * dmin) * s_act)   # Q4_K only
        t_k = R(u_k - v_k) | u_k
        p[k mod 4] = R(p[k mod 4] + t_k)
        result = R(R(p[0] + p[2]) + R(p[1] + p[3]))

    No multiply-adds are fused; every rounding point is explicit, so a
    later epilogue module can match this bit for bit.
    """
    per_row = {}
    for rec in records:
        for p in range(rec['row_mask'].bit_length()):
            if not (rec['row_mask'] >> p) & 1:
                continue
            per_row.setdefault(rec[f'row{p}'], []).append((rec, p))

    results = {}
    for row, items in per_row.items():
        acc = [0.0, 0.0, 0.0, 0.0]
        for k, (rec, p) in enumerate(items):
            s_act = bits_to_f32(rec['s_act'])
            d = fp16_to_f32(rec[f'd{p}'])
            u = f32(f32(float(rec[f'S{p}']) * d) * s_act)
            if rec['fmt'] is Format.Q4_K:
                dmin = fp16_to_f32(rec[f'dmin{p}'])
                v = f32(
                    f32(float(rec[f'mi{p}'] * rec['sum_a']) * dmin) * s_act)
                t = f32(u - v)
            else:
                t = u
            acc[k % 4] = f32(acc[k % 4] + t)
        results[row] = f32(f32(acc[0] + acc[2]) + f32(acc[1] + acc[3]))
    return results


# ---------------------------------------------------------------------------
# VECTOR/REDUCE numerical contract
# ---------------------------------------------------------------------------
#
# Bit-exact FP32 primitives mirroring the ROOM FPU blocks the RTL
# instantiates. NaN operands and invalid operations produce the
# canonical NaN (FType.default_nan()); signed-zero behavior matches
# the blocks as measured: zero sums follow IEEE 754 (an exact
# cancellation under RNE yields +0) and zero products keep the
# product's sign. Add/subtract/multiply of finite operands round
# through binary64 without double-rounding hazards: a binary64 holds
# 53 significand bits and 53 >= 2*24 + 2 (Figueroa's bound), and a
# product of two binary32 values is exact in binary64.

FP32_NAN_BITS = 0x7fc00000


def _f32_pack(x):
    """Round-to-nearest-even binary64 -> FP32 bits, overflow to inf."""
    try:
        return struct.unpack('<I', struct.pack('<f', x))[0]
    except OverflowError:
        return 0xff800000 if x < 0 else 0x7f800000


def _fp32_is_nan(b):
    return (b & 0x7f800000) == 0x7f800000 and (b & 0x007fffff) != 0


def _fp32_is_inf(b):
    return (b & 0x7fffffff) == 0x7f800000


def _fp32_is_zero(b):
    return (b & 0x7fffffff) == 0


def _fp32_is_subnormal_bits(b):
    return (b & 0x7f800000) == 0 and (b & 0x007fffff) != 0


def fp32_add_bits(a, b):
    """R(a + b): RNE, canonical NaN on NaN or inf - inf."""
    if _fp32_is_nan(a) or _fp32_is_nan(b):
        return FP32_NAN_BITS
    if _fp32_is_inf(a) and _fp32_is_inf(b) \
            and ((a ^ b) & 0x80000000):
        return FP32_NAN_BITS
    if _fp32_is_inf(a):
        return a
    if _fp32_is_inf(b):
        return b
    return _f32_pack(bits_to_f32(a) + bits_to_f32(b))


def fp32_mul_bits(a, b):
    """R(a * b): RNE with the product's sign (IEEE multiply).

    The RTL rounds the exact FMA ``a * b + 0.0``; the +0.0 addend is
    fully shifted out of the alignment (it contributes no sticky), so
    a zero product keeps its product sign and nothing else changes.
    """
    if _fp32_is_nan(a) or _fp32_is_nan(b):
        return FP32_NAN_BITS
    if (_fp32_is_zero(a) and _fp32_is_inf(b)) \
            or (_fp32_is_inf(a) and _fp32_is_zero(b)):
        return FP32_NAN_BITS
    if _fp32_is_inf(a) or _fp32_is_inf(b):
        return ((a ^ b) & 0x80000000) | 0x7f800000
    return _f32_pack(bits_to_f32(a) * bits_to_f32(b))


def fp32_max_bits(a, b):
    """RISC-V fmax: the non-NaN operand wins, +0 beats -0."""
    if _fp32_is_nan(a):
        return FP32_NAN_BITS if _fp32_is_nan(b) else b
    if _fp32_is_nan(b):
        return a
    fa, fb = bits_to_f32(a), bits_to_f32(b)
    if fa == fb:
        # Equal values are bit-identical except +0/-0, where the
        # bitwise and selects the positive zero.
        return a & b
    return a if fa > fb else b


def fp32_neg_bits(b):
    return b ^ 0x80000000


# ---------------------------------------------------------------------------
# Unary transcendental contract (VEC_EXP2 / VEC_RECIP / VEC_RSQRT)
# ---------------------------------------------------------------------------
#
# Frozen per ``plans/2026-10-10-troom-vector-transcendentals.md``. Each
# op is a fixed sequence of the rounded primitives above, executed by
# the ROOM blocks the RTL instantiates (``FPURec`` seed for reciprocal
# and rsqrt; ``FPUFMA`` multiply and add/subtract for every refinement
# and polynomial step), so the RTL matches this model bit for bit.
# Accuracy is bounded in ulps, not correct rounding; the measured
# maxima over the tested domains (every exponent with dense mantissa
# samples, table-index boundaries, powers of two, and clamp
# neighbors) are 2 ulp for recip, 2 ulp for rsqrt, and 13 ulp for
# exp2. Sampling is not a proof of a global bound.
#
# Special cases are classified before any arithmetic, so exceptional
# inputs never enter a Newton refinement (where ``0 * inf`` could
# manufacture spurious NaNs). Subnormal policy: inputs and outputs
# are NOT flushed (the plain primitives preserve subnormals); the
# only intentional departures from the real function are the frozen
# clamps below, chosen so every intermediate and every sequenced
# result stays in the normal domain:
#
# * ``VEC_RECIP``: subnormal input -> signed infinity (|1/x| >
#   2^126; finite only for |x| > 2^-128), |x| >= 2^126 -> signed
#   zero (|1/x| <= 2^-126 would be subnormal or the smallest
#   normal);
# * ``VEC_RSQRT``: negative input -> canonical NaN, -0 -> -inf, +0
#   -> +inf, +inf -> +0 (IEEE sqrt-class policy, matching FPURec's
#   own special values); positive subnormal -> +inf (true value is
#   the finite normal 2^63.5..2^75, but the frozen sequence's
#   ``h = R(0.5*x)`` loses the leading bit for x < 2^-148);
# * ``VEC_EXP2``: x >= 128 -> +inf, x < -126 -> +0 (subnormal and
#   underflowing results flush), NaN -> canonical NaN, +/-inf ride
#   the clamps (+inf -> +inf, -inf -> +0).
#
# Seeds are bit-exact models of ``room.fpu.FPURec`` restricted to the
# positive normal inputs the sequencer feeds it (the reciprocal path
# additionally excludes exponent fields >= 253, where FPURec builds
# subnormal estimates the contract replaces with the clamp above).
# The tables are imported from the RTL definition rather than
# transcribed, so model and RTL cannot drift; the bit-exact unit
# tests drive the same inputs through the RTL block.

FP32_INF_BITS = 0x7f800000


def fp32_rec_seed_bits(a):
    """FPURec reciprocal estimate of a positive normal, bit for bit.

    Table indexed by the top 7 mantissa bits (the FPURec address is
    ``norm_mantissa[-7:]``, Amaranth's top-bit slice); estimate
    exponent field ``2*127 - 1 - e``; table entry in the top 7
    mantissa bits (``Cat(zeros, table)``).
    """
    e = (a >> 23) & 0xff
    assert 1 <= e <= 252
    idx = (a >> 16) & 0x7f
    return ((253 - e) << 23) | (FPURec._REC_TABLE[idx] << 16)


def fp32_rsqrt_seed_bits(x):
    """FPURec rsqrt estimate of a positive normal, bit for bit.

    Table indexed by the top 6 mantissa bits and the exponent LSB;
    estimate exponent field ``(3*127 - 1 - e) >> 1``.
    """
    e = (x >> 23) & 0xff
    man = x & 0x7fffff
    assert 1 <= e <= 254
    idx = ((man >> 17) & 0x3f) | ((e & 1) << 6)
    return (((3 * 127 - 1 - e) >> 1) << 23) \
        | (FPURec._RSQRT_TABLE[idx] << 16)


# exp2 Taylor coefficients Ck = fp32(ln(2)**k / k!), k = 0..7,
# derived from the binary64 math.log(2) (provenance: mathematical
# definition, matching the openTPU reference's degree-7 Taylor of
# 2**f over f in [0, 1)). The RTL (troom/vector.py) hardcodes these
# same bit patterns.
EXP2_COEFFS = tuple(
    f32_bits(math.log(2)**k / math.factorial(k)) for k in range(8))


def vec_recip_bits(x):
    """Roughly 1/x: FPURec seed plus two Newton iterations on |x|.

    .. code-block:: text

        a = |x|;  y = seed_rec(a)
        repeat twice:
            t = R(a * y);  t = R(2.0 - t);  y = R(y * t)
        result = y with the sign of x
    """
    if _fp32_is_nan(x):
        return FP32_NAN_BITS
    e = (x >> 23) & 0xff
    if e == 0:  # +-0 and subnormals -> signed infinity
        return (x & 0x80000000) | FP32_INF_BITS
    if e >= 253:  # +-inf and |x| >= 2^126 -> signed zero
        return x & 0x80000000
    a = x & 0x7fffffff
    y = fp32_rec_seed_bits(a)
    for _ in range(2):
        t = fp32_mul_bits(a, y)
        t = fp32_add_bits(0x40000000, fp32_neg_bits(t))
        y = fp32_mul_bits(y, t)
    return y | (x & 0x80000000)


def vec_rsqrt_bits(x):
    """Roughly 1/sqrt(x): FPURec seed plus two Newton iterations.

    .. code-block:: text

        y = seed_rsqrt(x);  h = R(0.5 * x)
        repeat twice:
            t = R(h * y);  t = R(t * y);  t = R(1.5 - t);  y = R(y * t)

    The multiplication order is fixed (never ``y*y`` first): for
    tiny positive x that would overflow even though the correction
    is finite.
    """
    if _fp32_is_nan(x):
        return FP32_NAN_BITS
    if x & 0x80000000:
        return 0xff800000 if _fp32_is_zero(x) else FP32_NAN_BITS
    if _fp32_is_zero(x) or _fp32_is_subnormal_bits(x):
        return FP32_INF_BITS
    if _fp32_is_inf(x):
        return 0
    y = fp32_rsqrt_seed_bits(x)
    h = fp32_mul_bits(0x3f000000, x)
    for _ in range(2):
        t = fp32_mul_bits(h, y)
        t = fp32_mul_bits(t, y)
        t = fp32_add_bits(0x3fc00000, fp32_neg_bits(t))
        y = fp32_mul_bits(y, t)
    return y


def _exp2_floor_i(x):
    """(floor(x), float32(floor(x))) for finite -126 <= x < 128.

    Mirrors the RTL's bounded bit helper: for |x| >= 1 the integer
    part is the 24-bit significand shifted right by ``150 - e``
    (exact for every FP32 with e <= 133, i.e. |x| < 128), with the
    negative side rounding down (magnitude plus any lost fraction
    bit); for |x| < 1 the floor is 0 or -1. float32(i) is exact for
    |i| <= 127.
    """
    sign = x >> 31
    e = (x >> 23) & 0xff
    man = x & 0x7fffff
    if e < 127:
        if sign and (e != 0 or man != 0):
            return -1, 0xbf800000
        return 0, 0x00000000
    sig = man | 0x800000
    shift = 150 - e
    mag = sig >> shift
    frac_nz = (sig & ((1 << shift) - 1)) != 0
    if sign:
        i = -(mag + (1 if frac_nz else 0))
    else:
        i = mag
    return i, f32_bits(float(i))


def _scale_pow2_bits(p, i):
    """Scale normal p by 2**i by adding i to the exponent field.

    Overflow (field >= 255) gives +inf; a nonpositive field gives
    +0 (the frozen flush for underflowing exp2 results; unreachable
    for in-domain inputs, where p >= 1.0 and i >= -126).
    """
    e = ((p >> 23) & 0xff) + i
    if e >= 255:
        return FP32_INF_BITS
    if e <= 0:
        return 0
    return (p & 0x807fffff) | (e << 23)


def vec_exp2_bits(x):
    """Roughly 2**x: bounded range reduction plus degree-7 Horner.

    .. code-block:: text

        i = floor(x);  f = R(x - float32(i))
        p = C7
        for k = 6 down to 0:
            p = R(R(p * f) + Ck)
        result = scale_by_power_of_two(p, i)

    Integer inputs are exact (f = +0 collapses the polynomial to
    C0 = 1.0 and the scaling is an exponent-field add).
    """
    if _fp32_is_nan(x):
        return FP32_NAN_BITS
    xf = bits_to_f32(x)
    if xf >= 128.0:  # includes +inf
        return FP32_INF_BITS
    if xf < -126.0:  # includes -inf
        return 0
    i, i2f = _exp2_floor_i(x)
    f = fp32_add_bits(x, fp32_neg_bits(i2f))
    p = EXP2_COEFFS[7]
    for k in range(6, -1, -1):
        p = fp32_add_bits(fp32_mul_bits(p, f), EXP2_COEFFS[k])
    return _scale_pow2_bits(p, i)


# The VEC_SILU embedded scalars, bit-identical to the scalar beat the
# backend uploaded for the standalone chain's VEC_SCALE (ggml-troom's
# ``-1.4426950408889634f``) and to troom/vector.py's
# SILU_NLOG2E_BITS/SILU_ONE_BITS, so the fused op and the six-command
# chain round identically at every step.
SILU_NLOG2E_BITS = f32_bits(-math.log2(math.e))
SILU_ONE_BITS = 0x3f800000  # fp32(1.0)


def vec_silu_bits(x):
    """o = x * sigmoid(x), sigmoid(x) = recip(exp2(x*-log2 e) + 1).

    The composed sequence of the frozen VEC_EXP2 and VEC_RECIP
    contracts above -- every rounding point of the backend's
    six-command SwiGLU chain (VEC_SCALE -> VEC_EXP2 -> VEC_ADD ->
    VEC_RECIP -> VEC_MUL) in one op, with the scalar and the +1 as
    the embedded constants. The recip argument w3 = 1 + exp2(...) is
    >= 1 or non-finite, so its sign fold is the identity; it is
    applied exactly as the RTL's final-product operand does.
    """
    m0 = fp32_mul_bits(x, SILU_NLOG2E_BITS)
    w2 = vec_exp2_bits(m0)
    w3 = fp32_add_bits(w2, SILU_ONE_BITS)
    w4 = vec_recip_bits(w3)
    return fp32_mul_bits(x, w4)


# ---------------------------------------------------------------------------
# Device-side activation quantization contract (VEC_QUANT)
# ---------------------------------------------------------------------------
#
# Frozen per the attention plan (the openTPU otpu_quant.sv reference,
# re-expressed over the TROOM arithmetic blocks): per 32-word segment,
#
#     a  = fold of RISC-V fmax over |x| from +0   (NaN never wins)
#     sc = R(a * fp32(1/127))                      (the dequant scale)
#     r  = recip(a)                                (the frozen
#                                                  recip sequence)
#     q_i = q8(R(R(x_i * r) * 127.0))              (RNE int8,
#                                                  saturating)
#
# The element product runs in two rounded steps through the unscaled
# r ~ 1/a: |R(x*r)| <= ~1 for every element, so no intermediate can
# overflow -- 127*recip(a) itself overflows to +inf for a near the
# smallest normal, which is why the scale is folded into the second
# step. Clamps, classified before any arithmetic like the
# transcendental table: a == 0 or subnormal (every |x| < 2^-126, or
# all NaN) zeroes the segment; a >= 2^126 (including +inf, which an
# NaN-free fold can produce) keeps sc = R(a/127) but forces r = +0,
# so the quants are zero. The scale pair is two independent rounded
# products of one recip estimate (2 ulp), so dequant error stays far
# below the INT8 grid; accuracy is ulp-bounded, not correctly rounded.
#
# The output is the activation image the QUANTIZE copy consumes:
# dense INT8 quants (little-endian words, byte i = element i) padded
# to a beat at ``r_base``, then per-segment meta (s_act word, int16
# quant sum, two pad bytes) padded to a beat at ``b_base``. A final
# partial segment zero-pads its buffer slots, so its pad bytes are
# q8(R(R(+0 * r) * 127)) = 0 and change neither amax nor the sum.

INV127_BITS = f32_bits(1.0 / 127.0)
F127_BITS = f32_bits(127.0)


def q8_rne_bits(p):
    """INT8 quantization of an FP32 word: RNE on the integer grid with
    saturation, the bounded bit helper the RTL instantiates.

    |p| < 0.5 rounds to 0; |p| >= 128 saturates (+127 / -128); exact
    halves round to even. NaN and infinity ride the saturation by
    their sign bit.
    """
    e = (p >> 23) & 0xff
    man = (p & 0x7fffff) | 0x800000
    if e < 126:
        return 0
    if e >= 134:
        return 0x80 if (p >> 31) else 0x7f
    sh = 150 - e
    ip = man >> sh
    g = (man >> (sh - 1)) & 1
    st = (man & ((1 << (sh - 1)) - 1)) != 0
    q = ip + (1 if g and (st or ip & 1) else 0)
    if q > 127:
        q = 127
    return (256 - q) & 0xff if (p >> 31) else q


def vec_quant_segments(words):
    """Per-segment activation image of VEC_QUANT.

    Returns ``build_act``-shaped dicts (quants, s_act, sum_a) in
    segment order, mirroring the RTL bit for bit; quants are signed
    like ``quantize_act_q8_0``'s.
    """
    segs = []
    for s0 in range(0, len(words), 32):
        seg = list(words[s0:s0 + 32])
        seg += [0] * (32 - len(seg))  # the pad slots the RTL zeroes
        a = 0
        for w in seg:
            a = fp32_max_bits(a, w & 0x7fffffff)
        e = (a >> 23) & 0xff
        if e == 0:
            sc, r = 0, 0
        elif e >= 253:
            sc, r = fp32_mul_bits(a, INV127_BITS), 0
        else:
            y = fp32_rec_seed_bits(a)
            for _ in range(2):
                t = fp32_mul_bits(a, y)
                t = fp32_add_bits(0x40000000, fp32_neg_bits(t))
                y = fp32_mul_bits(y, t)
            sc = fp32_mul_bits(a, INV127_BITS)
            r = y
        qb = [
            q8_rne_bits(fp32_mul_bits(fp32_mul_bits(w, r), F127_BITS))
            for w in seg
        ]
        quants = [q - 256 if q > 127 else q for q in qb]
        segs.append(dict(quants=quants, s_act=sc, sum_a=sum(quants)))
    return segs


def vec_quant_regions(words, beat_bytes):
    """The two padded TMEM regions VEC_QUANT writes: quants, then meta."""
    segs = vec_quant_segments(words)

    def pad(b):
        return b + bytes((-len(b)) % beat_bytes)

    qblob = pad(bytes(q & 0xff for s in segs for q in s['quants']))
    mblob = pad(
        b''.join(s['s_act'].to_bytes(4, 'little') +
                 (s['sum_a'] & 0xffff).to_bytes(2, 'little') + b'\x00\x00'
                 for s in segs))
    return qblob, mblob


def smexp_regions(words):
    """The VEC_SMEXP products: the numerator words and the denominator.

    The composition of the frozen standing ops over the region --
    ``RDC_MAX``'s fmax fold, the ``VEC_SCALE``/``VEC_SUB`` shift
    collapsed to one rounded subtract (the broadcast of ``m`` was
    exact), ``VEC_EXP2``'s sequence on the shifted operand, and
    ``RDC_SUM``'s isum_4 placement and fold over the result words in
    element order. Bit for bit the five-op chain.
    """
    m = rdc_result(VecOp.RDC_MAX, words)
    nm = fp32_neg_bits(m)
    e = [vec_exp2_bits(fp32_add_bits(w, nm)) for w in words]
    out = b''.join(w.to_bytes(4, 'little') for w in e)
    return out, rdc_result(VecOp.RDC_SUM, e)


# ---------------------------------------------------------------------------
# Device-side V-window tile contract (VBUILD, M5)
# ---------------------------------------------------------------------------
#
# A V tile row is a Q8_0 weight row over the 64 window slots: two
# blocks of [FP16 d][32 INT8 quants]. The numeric sequence is the
# frozen VEC_QUANT contract above, re-expressed over the FP16 pool
# values: the amax folds over the FP16 magnitude patterns (NaN never
# wins; +inf does), the winning pattern widens exactly
# (``fp16_to_f32`` matches the RTL's Fp16Widen, canonical NaNs), and
# the block scale pair and quants follow ``vec_quant_segments`` with
# the FP16-rounded ``sc`` stored as the block's ``d``:
#
#     a   = widen(max |x|)  over the live slots of the block
#     sc  = R(a * fp32(1/127));  d = fp16_RNE(sc)
#     r   = the frozen recip sequence of a (+0 when a == 0 or
#           a >= 2^126, where every quant collapses to zero)
#     q_i = q8(R(R(widen(x_i) * r) * 127.0))
#
# The RTL (troom.vbuild), this model, and the backend's host-side
# tile builder are bit-frozen together: a tile is byte-identical no
# matter which side built it.


def fp32_to_fp16_rne_bits(x):
    """FP32 word -> FP16 bits, RNE for every pattern (troom.convert
    .Fp32To16 bit for bit).

    Normals round their 24-bit significand to 11 bits (one guard plus
    sticky, ties to even); values below the normal range round into
    the FP16 subnormal grid 2^-24, a carry out of it becoming the
    smallest normal; magnitudes at or past the half-way point above
    the largest finite become infinity; zeros and infinities pass
    through; NaNs canonicalize to a quiet NaN with the sign kept.
    """
    sign = x >> 31
    e = (x >> 23) & 0xff
    man = x & 0x7fffff
    if e == 255:
        return (sign << 15) | 0x7c00 | (0x200 if man else 0)
    if e == 0:
        # FP32 zeros and subnormals are far below the FP16 grid.
        return sign << 15
    if e >= 127 + 16:
        return (sign << 15) | 0x7c00
    sig = man | 0x800000
    if e >= 127 - 14:
        keep = sig >> 13
        guard = (sig >> 12) & 1
        sticky = (sig & 0xfff) != 0
        rne = keep + (1 if guard and (sticky or keep & 1) else 0)
        exp16 = e - 127 + 15 + (1 if rne == 0x800 else 0)
        if exp16 >= 31:
            return (sign << 15) | 0x7c00
        frac16 = 0 if rne == 0x800 else rne & 0x3ff
        return (sign << 15) | (exp16 << 10) | frac16
    sh = 126 - e  # 14..125: scale into FP16 subnormal units of 2^-24
    full = sig >> sh
    guard = (sig >> (sh - 1)) & 1 if sh <= 24 else 0
    sticky = (sig & ((1 << (sh - 1)) - 1)) != 0 if sh <= 24 \
        else sig != 0
    rne = full + (1 if guard and (sticky or full & 1) else 0)
    if rne == 1024:
        return (sign << 15) | (1 << 10)  # the smallest normal
    return (sign << 15) | rne


def vbuild_amax_bits(xh):
    """The widened amax of one block of FP16 patterns (bit pattern).

    Mirrors the RTL's magnitude fold: NaN patterns (>= 0x7c01) never
    win, +inf (0x7c00) does, and the winner widens exactly like
    Fp16Widen. Equal to the FP32 fmax fold over the widened
    magnitudes for every input mix.
    """
    best = 0
    for h in xh:
        mag = h & 0x7fff
        if mag >= 0x7c01:
            continue  # NaN never wins
        if mag > best:
            best = mag
    return f32_bits(fp16_to_f32(best))


def vbuild_quant_row(xh):
    """One V tile row / K slot row (64 or 128 FP16 patterns, live slots
    first, the tail already zeroed) -> its Q8_0 bytes (two or four
    independent 32-dim blocks)."""
    assert len(xh) in (64, 128)
    blocks = len(xh) // 32
    out = bytearray(34 * blocks)
    for b in range(blocks):
        seg = list(xh[32 * b:32 * b + 32])
        a = vbuild_amax_bits(seg)
        e = (a >> 23) & 0xff
        if e == 0:
            sc, r = 0, 0
        elif e >= 253:
            sc, r = fp32_mul_bits(a, INV127_BITS), 0
        else:
            y = fp32_rec_seed_bits(a)
            for _ in range(2):
                t = fp32_mul_bits(a, y)
                t = fp32_add_bits(0x40000000, fp32_neg_bits(t))
                y = fp32_mul_bits(y, t)
            sc, r = fp32_mul_bits(a, INV127_BITS), y
        d16 = fp32_to_fp16_rne_bits(sc)
        out[34 * b:34 * b + 2] = d16.to_bytes(2, 'little')
        for i, h in enumerate(seg):
            x = f32_bits(fp16_to_f32(h))
            q = q8_rne_bits(fp32_mul_bits(fp32_mul_bits(x, r), F127_BITS))
            out[34 * b + 2 + i] = q
    return bytes(out)


def vbuild_tile(window, beat_bytes):
    """The padded V tile image of one 64-slot FP16 window.

    ``window`` is the slot-major TMEM image: 64 slots x 64 dims,
    little-endian FP16 patterns, live slots first (slots at or above
    the live count are already zero). The result is the 64-row tile
    the engine writes: row ``d`` (the transposed dim) is
    ``vbuild_quant_row`` over that dim's slots, zero-padded to a
    whole bus beat.
    """
    assert len(window) == 64 * 64
    pad = -68 % beat_bytes

    def col(d):
        return [window[j * 64 + d] for j in range(64)]

    return b''.join(vbuild_quant_row(col(d)) + bytes(pad) for d in range(64))


def vbuild_sg1(window, lanes=4):
    """The SG1 payload and meta staging images of one 64-slot window.

    Byte-for-byte what the engine's SG1 drain (nonzero ``m_base``,
    64-byte beat) stages: quant bytes and FP16 d patterns identical to
    :func:`vbuild_tile`'s rows, placed in the stream consumption order
    (group-major, block within group, lane within block) over
    ``lanes``-row interleave groups -- the consuming stream engine's
    ``n_outputs``, the frozen quad at the default -- with a short
    final group dropping its missing lanes exactly like the on-wire
    pack. Payload 4096 bytes, chunk (row, block) at
    ``((row // lanes) * 2 * lanes + block * gl + (row % lanes)) * 32``
    (``gl`` the row's group's live lane count); meta 256 bytes, d16
    (row, block) at the same cell index times two. Mirrors the host
    builder's ``troom_sg1_pack`` at the matching lane count.
    """
    assert len(window) == 64 * 64

    def col(d):
        return [window[j * 64 + d] for j in range(64)]

    rows = [vbuild_quant_row(col(d)) for d in range(64)]
    payload = bytearray(64 * 64)
    meta = bytearray(64 * 4)
    for r in range(64):
        g, l = divmod(r, lanes)
        gl = lanes if (g + 1) * lanes <= 64 else 64 - g * lanes
        for j in range(2):
            off = (g * 2 * lanes + j * gl + l) * 32
            payload[off:off + 32] = rows[r][34 * j + 2:34 * j + 34]
            moff = (g * 2 * lanes + j * gl + l) * 2
            meta[moff:moff + 2] = rows[r][34 * j:34 * j + 2]
    return bytes(payload), bytes(meta)


def vbuild_sg1_wide(window, lanes=4):
    """The wide (128-dim) V tile's SG1 images -- the temporal
    full-rebuild reference. ``window`` is the 64-slot slot-major image
    (slots at or above the live count already zero). The interleave
    group is ``lanes`` rows (the consuming engine's ``n_outputs``,
    the frozen quad at the default); a short final group drops its
    missing lanes."""
    assert len(window) == 64 * 128
    rows = [
        vbuild_quant_row([window[j * 128 + d] for j in range(64)])
        for d in range(128)
    ]
    payload = bytearray(128 * 64)
    meta = bytearray(128 * 4)
    for r in range(128):
        g, l = divmod(r, lanes)
        gl = lanes if (g + 1) * lanes <= 128 else 128 - g * lanes
        for j in range(2):
            off = (g * 2 * lanes + j * gl + l) * 32
            payload[off:off + 32] = rows[r][34 * j + 2:34 * j + 34]
            moff = (g * 2 * lanes + j * gl + l) * 2
            meta[moff:moff + 2] = rows[r][34 * j:34 * j + 2]
    return bytes(payload), bytes(meta)


def vbuild_sg1_k(group):
    """The SG1 payload and meta staging images of one 16-slot K group.

    Byte-for-byte what the engine's K orientation (``rows == 16``,
    nonzero ``m_base``, 64-byte beat) stages: each slot row is one
    :func:`vbuild_quant_row` over its 64 dims (slots at or above the
    live count already zero), placed in the same stream consumption
    order as :func:`vbuild_sg1` -- payload 1024 bytes, chunk (row,
    block) at ``((row >> 2) * 8 + block * 4 + (row & 3)) * 32``; meta
    64 bytes (one beat), d16 (row, block) at ``(row >> 2) * 16 +
    block * 8 + (row & 3) * 2``. Mirrors the host builder's
    ``troom_sg1_pack(..., 64, 16)``.
    """
    assert len(group) == 16 * 64
    rows = [vbuild_quant_row(group[u * 64:(u + 1) * 64]) for u in range(16)]
    payload = bytearray(16 * 64)
    meta = bytearray(16 * 4)
    for r in range(16):
        for j in range(2):
            off = ((r >> 2) * 8 + j * 4 + (r & 3)) * 32
            payload[off:off + 32] = rows[r][34 * j + 2:34 * j + 34]
            moff = (r >> 2) * 16 + j * 8 + (r & 3) * 2
            meta[moff:moff + 2] = rows[r][34 * j:34 * j + 2]
    return bytes(payload), bytes(meta)


def vbuild_sg1_k_stream(rows, lanes=4):
    """The whole-stream K images of ``rows`` canonical Q8_0 slot rows.

    Every slot of one per-head stream packs into ``lanes``-row
    interleave groups -- group-major, block within group, lane within
    block -- so 16-row maintenance blocks concatenate cleanly only
    where ``lanes`` divides 16 (the quad). ``rows`` is a whole number
    of groups (pad the tail with zero rows); each row is
    ``blocks * 34`` bytes.
    """
    blocks = len(rows[0]) // 34
    assert len(rows) % lanes == 0
    payload = bytearray()
    meta = bytearray()
    for group in range(len(rows) // lanes):
        for j in range(blocks):
            for lane in range(lanes):
                blk = rows[group * lanes + lane]
                payload += blk[34 * j + 2:34 * j + 34]
                meta += blk[34 * j:34 * j + 2]
    return bytes(payload), bytes(meta)


def _k_window_geo(blocks, nq, p0, lanes):
    """(first group, groups, cells, meta first beat, meta beats)."""
    g0 = p0 // lanes
    ng = (p0 % lanes + nq - 1) // lanes + 1
    cells = ng * blocks * lanes
    first = (g0 * blocks * lanes * 2) // 64
    mb = ((g0 * blocks * lanes * 2 - first * 64) + cells * 2 + 63) // 64
    return g0, ng, cells, first, mb


def vbuild_sg1_k_window_slice(pay0, met0, blocks, nq, p0, lanes=4):
    """The staging slices a K window run pre-reads: the window's
    payload beats and beat-aligned meta beats of the prior stream
    images (``blocks`` Q8_0 blocks per slot row). The host LOADs
    exactly these before the descriptor."""
    g0, ng, cells, first, mb = _k_window_geo(blocks, nq, p0, lanes)
    pay = pay0[g0 * blocks * lanes * 32:(g0 + ng) * blocks * lanes * 32]
    met = met0[first * 64:first * 64 + mb * 64]
    return pay, met


def vbuild_sg1_k_window(pay0, met0, rows, p0, lanes=4):
    """One K window run's staging images and rewrite masks (non-quad).

    A K mode of a non-quad build (``rows`` 16/17/20) stages the whole
    interleave window its rebuilt rows touch: every ``lanes``-row
    group containing one of them. ``pay0``/``met0`` are the per-head
    stream images before the run (whole groups); ``rows`` the run's
    rebuilt canonical slot rows in stream order (dead rows are zero
    rows); ``p0`` the stream slot of the first. Returns ``(pay, met,
    mpay, mmet)``: the staging payload beats (``r_base``) and meta
    beats (``m_base``) the run leaves -- the window's slice of the
    stream with the rebuilt cells replaced, every other byte the
    pre-read prior image -- and the byte masks of the cells it
    rewrote. The meta window is the beat-aligned slice of the stream
    meta holding the window's 2-B cells, so its first cell can sit
    anywhere inside its beat (the hardware takes that offset from the
    first group's index mod 16).
    """
    blocks = len(rows[0]) // 34
    nq = len(rows)
    assert nq in (16, 2, 1) and blocks in (2, 4)
    assert len(pay0) % (blocks * lanes * 32) == 0
    assert (p0 + nq - 1) // lanes < len(pay0) // (blocks * lanes * 32)
    g0, ng, cells, first, mb = _k_window_geo(blocks, nq, p0, lanes)
    pay = bytearray(pay0[g0 * blocks * lanes * 32:(g0 + ng) * blocks * lanes *
                         32])
    met = bytearray(met0[first * 64:first * 64 + mb * 64])
    assert len(met) == mb * 64
    mpay = bytearray(len(pay))
    mmet = bytearray(len(met))
    for i, blk in enumerate(rows):
        for j in range(blocks):
            g, l = divmod(p0 + i, lanes)
            c = g * blocks * lanes + j * lanes + l
            po = (c - g0 * blocks * lanes) * 32
            pay[po:po + 32] = blk[34 * j + 2:34 * j + 34]
            mpay[po:po + 32] = b'\x01' * 32
            mo = c * 2 - first * 64
            met[mo:mo + 2] = blk[34 * j:34 * j + 2]
            mmet[mo:mo + 2] = b'\x01\x01'
    return bytes(pay), bytes(met), bytes(mpay), bytes(mmet)


def vbuild_sg1_block_mask(blk, lanes=4):
    """Byte masks of one V block's SG1 staging extents (P2d-a).

    Marks, over the 4096-B payload and 256-B meta images, exactly the
    cells a partial run (descriptor ``rows`` 1/2) rebuilds: block
    ``blk``'s chunk and d16 cell per row, at their interleave offsets
    over ``lanes``-row groups (the consuming engine's ``n_outputs``).
    At an odd group width the boundary beat straddles the blocks: the
    run writes that whole beat, but its retained half carries the
    pre-read previous build's bytes, so the mask marks only the
    rebuilt cells -- exactly the extents that take the reference's
    values. The unmarked extents are the host-loaded previous build's
    bytes and are never rebuilt."""
    assert blk in (0, 1)
    pay = bytearray(64 * 64)
    met = bytearray(64 * 4)
    for r in range(64):
        g, l = divmod(r, lanes)
        gl = lanes if (g + 1) * lanes <= 64 else 64 - g * lanes
        c = g * 2 * lanes + blk * gl + l
        pay[32 * c:32 * c + 32] = b'\x01' * 32
        met[2 * c:2 * c + 2] = b'\x01\x01'
    return bytes(pay), bytes(met)


def vbuild_sg1_k_mask(k):
    """Byte masks of a K partial run's staging extents (P2d-a).

    Marks, over the 1024-B payload and 64-B meta images, exactly what
    a row-extent run (descriptor ``rows`` 17) with ``k`` valid
    re-based rows writes: the 64-B payload beats of lane pairs whose
    first row is live (a beat spans both lanes of one block -- a dead
    odd lane lands as the dead-tail zeros the full drain writes), and
    the meta cells of rows below ``k``."""
    pay = bytearray(16 * 64)
    met = bytearray(16 * 4)
    for p in range(8):
        if 2 * p >= k:
            continue
        for b in range(2):
            off = ((2 * p + 1) >> 2) * 256 + (p & 1) * 64 + b * 128
            pay[off:off + 64] = b'\x01' * 64
    for r in range(min(k, 16)):
        for b in range(2):
            moff = (r >> 2) * 16 + b * 8 + (r & 3) * 2
            met[moff:moff + 2] = b'\x01\x01'
    return bytes(pay), bytes(met)


# ---------------------------------------------------------------------
# P2d-b append-friendly V (2026-11-06 phase-A GO,
# results/troom-p2db-phasea-20261106): the open-block per-token row
# sequence, its staging contract, and the march's P fold. Frozen with
# the VBUILD append mode (descriptor rows 18/19) and the backend host
# twin (troom_vbuild_quant_row_token / troom_vbuild_pfold).
# ---------------------------------------------------------------------

# The open block's meta cells while it accepts appends: FP16 1.0,
# exact under the Q8_0 decode (x1.0), so the open segment's PV
# consumes the payload scale-free and the epilogue applies only P's.
VB_OPEN_META_BITS = 0x3C00


def vbuild_quant_row_token(xh):
    """One appended slot's V row (its 64 or 128 FP16 dim patterns) ->
    the two/four-block assembly under ONE per-token scale.

    The frozen VEC_QUANT sequence re-expressed over the whole row --
    exactly the K-mode gather direction with the 32-element segments
    sharing a single amax: one classify (``vbuild_amax_bits`` over all
    dims), one ``sc = R(a * 1/127)`` -> ``d16``, one frozen recip
    ``r``, the RNE int8 quants. The assembly keeps the K layout (chunk
    b holds dims ``32b..32b+31``) with the single d16 written to EVERY
    block slot, so the drain patches payload chunks from the assembly's
    bytes and the scale row from any d16 slot. A fully zero row
    yields d16 0 and all-zero bytes (the frozen a == 0 branch); NaN
    patterns never win the fold but saturate their own bytes.

    The 128-dim form is the Q3c candidate-A writer contract
    (``vbuild_max_head_dim=128`` append, one FP16 scale per token over
    all 128 dims); the 64-dim form is the P2d-b ancestor.
    """
    assert len(xh) in (64, 128)
    blocks = len(xh) // 32
    out = bytearray(34 * blocks)
    a = vbuild_amax_bits(xh)
    e = (a >> 23) & 0xff
    if e == 0:
        sc, r = 0, 0
    elif e >= 253:
        sc, r = fp32_mul_bits(a, INV127_BITS), 0
    else:
        y = fp32_rec_seed_bits(a)
        for _ in range(2):
            t = fp32_mul_bits(a, y)
            t = fp32_add_bits(0x40000000, fp32_neg_bits(t))
            y = fp32_mul_bits(y, t)
        sc, r = fp32_mul_bits(a, INV127_BITS), y
    d16 = fp32_to_fp16_rne_bits(sc)
    for j in range(blocks):
        out[34 * j:34 * j + 2] = d16.to_bytes(2, 'little')
    for i, h in enumerate(xh):
        x = f32_bits(fp16_to_f32(h))
        q = q8_rne_bits(fp32_mul_bits(fp32_mul_bits(x, r), F127_BITS))
        out[34 * (i >> 5) + 2 + (i & 31)] = q
    return bytes(out)


def vbuild_pfold_bits(p_bits, d16):
    """The march's P fold for an open-segment element: one rounded
    multiply by the widened per-token scale, ``P' = R(P * fp32(d16))``.

    The FP16 d widens exactly (``fp16_to_f32`` is lossless), so this is
    one :func:`fp32_mul_bits` -- the SCALE the open segment's SQUANTIZE
    reads from the scale row instead of the plain P operand. d16 1.0
    (0x3C00) is the identity, which is why a sealed block's plain
    segment needs no fold.
    """
    return fp32_mul_bits(p_bits, f32_bits(fp16_to_f32(d16)))


def vbuild_sg1_append(slot, blk, p, pay0, srow0, lanes=4):
    """The composed staging images of one append run (rows 18/19).

    ``pay0``/``srow0`` are the host-loaded prior images (the dims*64-B
    payload staging and the 256-B per-window F32 scale row at
    ``m_base`` -- the previous appends' words over the host-seeded
    1.0s). The run patches block ``blk``'s payload chunk byte ``p``
    for every dim row d with the token row's quant of dim d, and the
    scale row's WORD ``blk*32 + p`` with the widened token d16
    (``f32_bits(fp16_to_f32(d16))`` -- exact, the value the march's
    VEC_MUL fold multiplies P by; 1.0 words are the fold's exact
    identity, which is why sealed/unappended slots seed 1.0); every
    other byte keeps its loaded value, so the returned images are
    the run's byte contract. The meta staging is not touched: under
    the Q3c candidate-A contract the cells stay the birth-seeded 1.0s
    for the window's whole lifetime (A-keep reader).

    The slot is 64 or 128 patterns (the appended token's dims); the
    payload image is dims*64 bytes either way. ``lanes`` is the
    consuming engine's n_outputs (the frozen quad at the default):
    each dim row's chunk sits at its ``lanes``-row interleave cell.
    """
    dims = len(slot)
    assert dims in (64, 128)
    assert blk in (0, 1) and 0 <= p < 32
    assert len(pay0) == dims * 64 and len(srow0) == 64 * 4
    row = vbuild_quant_row_token(slot)
    pay = bytearray(pay0)
    srow = bytearray(srow0)
    for d in range(dims):
        off = vbuild_sg1_cell(d, blk, lanes, dims) * 32 + p
        pay[off] = row[34 * (d >> 5) + 2 + (d & 31)]
    d16 = int.from_bytes(row[0:2], 'little')
    wo = 4 * (blk * 32 + p)
    srow[wo:wo + 4] = f32_bits(fp16_to_f32(d16)).to_bytes(4, 'little')
    return bytes(pay), bytes(srow)


def vbuild_sg1_append_mask(blk, p, dims=64, lanes=4):
    """Byte masks of one append run's staging writes: block ``blk``'s
    chunk byte ``p`` per dim row (payload) and the scale row's word
    ``blk*32 + p``. The unmarked extents are the host-loaded previous
    appends' bytes and are never written."""
    assert dims in (64, 128)
    pay = bytearray(dims * 64)
    srow = bytearray(64 * 4)
    for d in range(dims):
        off = vbuild_sg1_cell(d, blk, lanes, dims) * 32 + p
        pay[off] = 1
    wo = 4 * (blk * 32 + p)
    srow[wo] = 1
    srow[wo + 1] = 1
    srow[wo + 2] = 1
    srow[wo + 3] = 1
    return bytes(pay), bytes(srow)


def vbuild_sg1_append_beats(blk, dims=64, lanes=4):
    """The payload beats a V append composes on a non-quad build: the
    distinct beats holding the block's cells, in image order."""
    return sorted(
        {vbuild_sg1_cell(d, blk, lanes, dims) >> 1
         for d in range(dims)})


def vbuild_sg1_k_append(slot, k, pay0, met0):
    """The composed staging images of one K append run (rows 20).

    ``pay0``/``met0`` are the host-loaded prior group images (16*dims
    payload bytes and 16*(dims//16) meta bytes). The run quantizes the
    token's row with the frozen PER-BLOCK K sequence
    (:func:`vbuild_quant_row` -- numerically the installed K contract)
    and patches token ``k-1``'s extents in place: each block's whole
    32-B payload chunk at ``((r>>2)*(4*blocks) + b*4 + (r&3))*32`` and
    its 2-B meta cell at ``(r>>2)*(8*blocks) + b*8 + (r&3)*2``; every
    other byte keeps the loaded value. A lane's chunk is half a beat
    and the meta cells sub-beat, so the drain composes whole beats
    from the pre-read image; neighboring packed tokens are preserved
    byte-identically. Overwrite (same k) re-quantizes through the same
    primitive."""
    dims = len(slot)
    blocks = dims // 32
    assert dims in (64, 128)
    assert 1 <= k <= 16
    assert len(pay0) == 16 * dims and len(met0) == 16 * blocks * 2
    r = k - 1
    row = vbuild_quant_row(slot)
    pay = bytearray(pay0)
    met = bytearray(met0)
    for b in range(blocks):
        off = ((r >> 2) * (blocks * 4) + b * 4 + (r & 3)) * 32
        pay[off:off + 32] = row[34 * b + 2:34 * b + 34]
        moff = (r >> 2) * (blocks * 8) + b * 8 + (r & 3) * 2
        met[moff:moff + 2] = row[34 * b:34 * b + 2]
    return bytes(pay), bytes(met)


def vbuild_sg1_k_append_mask(k, dims=64):
    """Byte masks of one K append run's staging writes: token ``k-1``'s
    per-block 32-B payload chunks and meta cells. The unmarked extents
    are the host-loaded neighboring tokens' bytes and are never
    written."""
    assert dims in (64, 128)
    blocks = dims // 32
    assert 1 <= k <= 16
    r = k - 1
    pay = bytearray(16 * dims)
    met = bytearray(16 * blocks * 2)
    for b in range(blocks):
        off = ((r >> 2) * (blocks * 4) + b * 4 + (r & 3)) * 32
        pay[off:off + 32] = b'\x01' * 32
        moff = (r >> 2) * (blocks * 8) + b * 8 + (r & 3) * 2
        met[moff:moff + 2] = b'\x01\x01'
    return bytes(pay), bytes(met)


def vec_word(op, a, b):
    """One elementwise result word from FP32 operand bit patterns."""
    if op is VecOp.VEC_ADD:
        return fp32_add_bits(a, b)
    if op is VecOp.VEC_SUB:
        return fp32_add_bits(a, fp32_neg_bits(b))
    if op is VecOp.VEC_EXP2:
        return vec_exp2_bits(a)
    if op is VecOp.VEC_RECIP:
        return vec_recip_bits(a)
    if op is VecOp.VEC_RSQRT:
        return vec_rsqrt_bits(a)
    if op is VecOp.VEC_SILU:
        return vec_silu_bits(a)
    assert op in (VecOp.VEC_MUL, VecOp.VEC_SCALE), op
    return fp32_mul_bits(a, b)


def rdc_result(op, words):
    """One reduction result from the region's FP32 word patterns.

    The sum reductions pin the ``isum_4`` placement and fold order the
    RTL implements (identical to the matmul epilogue); the maximum
    seeds from the first element, which makes its serial fold exactly
    the model's fold.
    """
    if op is VecOp.RDC_MAX:
        m = words[0]
        for w in words[1:]:
            m = fp32_max_bits(m, w)
        return m
    assert op in (VecOp.RDC_SUM, VecOp.RDC_SUMSQ), op
    p = [0, 0, 0, 0]
    for i, w in enumerate(words):
        x = fp32_mul_bits(w, w) if op is VecOp.RDC_SUMSQ else w
        p[i % 4] = fp32_add_bits(p[i % 4], x)
    return fp32_add_bits(fp32_add_bits(p[0], p[2]), fp32_add_bits(p[1], p[3]))


# ---------------------------------------------------------------------
# D2 K4 selective same-contract requant (2026-11-12,
# plans/2026-11-09-troom-qwen3-hill-climb.md; the VBUILD rows-3|WIDE
# writer): the wide tile's temporal reference images, the per-block
# state extraction, and the selective append's composed images.
# ---------------------------------------------------------------------


def _vbuild_block_state(seg):
    """One 32-element block's frozen sequence, split out.

    Returns ``(pattern, d16, r, qs)`` -- the exact winning magnitude
    pattern, the FP16 d16, the frozen reciprocal bits and the live
    quant bytes -- exactly the quantities the K4 state image retains
    and the temporal rebuild recomputes."""
    a = vbuild_amax_bits(seg)
    # the winning pattern itself (pre-widen), NaN patterns excluded
    best = 0
    for h in seg:
        mag = h & 0x7fff
        if mag < 0x7c01 and mag > best:
            best = mag
    e = (a >> 23) & 0xFF
    if e == 0:
        sc, r = 0, 0
    elif e >= 253:
        sc, r = fp32_mul_bits(a, INV127_BITS), 0
    else:
        y = fp32_rec_seed_bits(a)
        for _ in range(2):
            t = fp32_mul_bits(a, y)
            t = fp32_add_bits(0x40000000, fp32_neg_bits(t))
            y = fp32_mul_bits(y, t)
        sc, r = fp32_mul_bits(a, INV127_BITS), y
    d16 = fp32_to_fp16_rne_bits(sc)
    qs = bytes(
        q8_rne_bits(
            fp32_mul_bits(fp32_mul_bits(f32_bits(fp16_to_f32(h)), r),
                          F127_BITS)) for h in seg)
    return best, d16, r, qs


def vbuild_sg1_k4_state(window, k):
    """The open block's state image (128 x 8 B) after the temporal
    rebuild at live prefix ``k`` -- pattern | reserved | r per row."""
    blk = 1 if k > 32 else 0
    e = ((k - 1) & 31) + 1
    st = bytearray(128 * 8)
    for d in range(128):
        seg = [window[(32 * blk + j) * 128 + d] for j in range(e)]
        pat, _, r, _ = _vbuild_block_state(seg)
        st[d * 8:d * 8 + 2] = pat.to_bytes(2, 'little')
        st[d * 8 + 4:d * 8 + 8] = r.to_bytes(4, 'little')
    return bytes(st)


def vbuild_sg1_cell(row, blk, lanes=4, rows=128):
    """The staging cell index of tile row ``row``'s block ``blk`` in a
    row-interleaved SG1 image of ``lanes``-row groups over ``rows``
    rows (group-major, block within group, lane within block; the
    final group drops its missing lanes)."""
    group, lane = divmod(row, lanes)
    gl = lanes if (group + 1) * lanes <= rows else rows - group * lanes
    return group * 2 * lanes + blk * gl + lane


def vbuild_sg1_k4_append(window, k, pay0, met0, st0, heal=False, lanes=4):
    """One K4 selective append's composed staging images (rows 3|WIDE).

    ``window`` is the full 64-slot pool image (the open block's live
    prefix including the appended slot is read); ``k`` the live count
    after the append; ``pay0``/``met0``/``st0`` the host-loaded prior
    payload/meta/state images of the open block's extents. Rows whose
    retained exact pattern strictly rises (or every row under heal)
    re-quantize through the frozen per-block sequence -- chunk, d16
    cell and state row all rewritten; every other row writes only its
    new column byte quantized under the state's stored r bits.
    ``lanes`` is the consuming engine's n_outputs (the frozen quad at
    the default): the cells sit at the five-lane interleave on a
    non-quad build, the state image being row-indexed either way."""
    assert len(window) == 64 * 128
    assert len(pay0) == 128 * 64 and len(met0) == 128 * 4
    assert len(st0) == 128 * 8
    blk = 1 if k > 32 else 0
    pos = (k - 1) & 31
    e = pos + 1
    pay, met, st = bytearray(pay0), bytearray(met0), bytearray(st0)
    for d in range(128):
        xh = window[(k - 1) * 128 + d]
        mag = xh & 0x7FFF
        pat = int.from_bytes(st0[d * 8:d * 8 + 2], 'little')
        r = int.from_bytes(st0[d * 8 + 4:d * 8 + 8], 'little')
        cell = vbuild_sg1_cell(d, blk, lanes)
        if heal or (mag < 0x7C01 and mag > pat):
            seg = [window[(32 * blk + j) * 128 + d] for j in range(e)]
            npat, d16, nr, qs = _vbuild_block_state(seg)
            off = cell * 32
            pay[off:off + 32] = bytes(qs) + bytes(32 - e)
            moff = cell * 2
            met[moff:moff + 2] = d16.to_bytes(2, 'little')
            st[d * 8:d * 8 + 2] = npat.to_bytes(2, 'little')
            st[d * 8 + 4:d * 8 + 8] = nr.to_bytes(4, 'little')
        else:
            q = q8_rne_bits(
                fp32_mul_bits(fp32_mul_bits(f32_bits(fp16_to_f32(xh)), r),
                              F127_BITS))
            off = cell * 32 + pos
            pay[off] = q
    return bytes(pay), bytes(met), bytes(st)
