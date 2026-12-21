"""Replay the reader against a timed DDR4_0 port: the scales' window versus latency.

The card reading of 2026-12-20 (room/results/troom-v80-rampmasks-20261220)
itemised the nine starvation masks of the projections' ramp on the four-tile
V80 image: per command 9.8 us of masks, of which the wait before the first
issue is 0.5; the scale short is 47% (95% of it with scale requests
outstanding and nothing landing), a lane's queue empty alone 35%, the
activation empty 13%, the payload short 9%. Every figure scaled with the
command's length, and the scale short and the lane-empty counts stood at
9-12 and 7-9 cycles a scale request in every shape.

This runs the same reader as hbm_window_replay.py -- the HBM profile's
ports, five Q8_0 lanes, bit-exact -- on tile 0's share of the four-tile
split, with the V80 profile's scale parameters (``sg_meta_fifo`` 32,
``sg_meta_min_burst_beats`` 8) where that replay had the test defaults, and
reads the window's nine masks. The shared port's latency is swept first, to
find what reproduces the card's counts, then the scale knobs.

    .venv/bin/python -m tests.troom.hbm_scale_replay            # the tables
"""

import random
from collections import deque

from amaranth import Module
from amaranth.sim import Passive, Simulator
from amaranth.utils import log2_int

from troom.abi import MM_STARVATION_FIELDS, MM_STARVATION_MASKS
from troom.consts import Format, Status
from troom.platforms.v80 import v80_hbm_read_topology
from troom.stream import StreamGemv, StreamMultiPortReader, pack_stream_q8_0
from tests.troom.hbm_window_replay import BEAT_BYTES, LANES, PRODUCTION
from tests.troom.model import split_sg1_payload
from tests.troom.test_stream import (
    PARAMS,
    act_write,
    check_records,
    make_tile,
    push_desc,
    record_fields,
)

# Tile 0's share of the four-tile split (sg1_quad_stride: tiles 0-2 take
# whole 80-row blocks), and the card's counts a launch, medians of the
# warm tokens' MUL_MAT launches with one launch a node (shapes-diag.txt).
SHAPES = {
    'k, v': dict(k=1024, rows=240),
    'q': dict(k=1024, rows=480),
    'o': dict(k=2048, rows=240),
    'gate, up': dict(k=1024, rows=800),
    'down': dict(k=3072, rows=240),
}
CARD = {   # run, issue, first_wait, the nine masks in MM_STARVATION_MASKS order: each the median over the shape's launches
    'k, v': (2144, 1536, 43, (87, 170, 6, 54, 0, 256, 2, 27, 1)),
    'q': (4267, 3072, 43, (172, 406, 15, 56, 0, 501, 4, 29, 1)),
    'o': (4251, 3072, 43, (86, 437, 5, 56, 0, 561, 4, 29, 1)),
    'gate, up': (6905, 5120, 43, (289, 663, 22, 56, 0, 717, 8, 29, 1)),
    'down': (6374, 4608, 43, (85, 695, 8, 54, 0, 887, 2, 27, 1)),
}
MASKS = tuple(f'mask_{mask:02x}' for mask in MM_STARVATION_MASKS)


def replay(*, shape='k, v', pl_latency=135, meta_fifo=32, meta_min=8, window=1024,
           latency=135, gap=1, pl_beats=1, n_ports=8, stripe=4096, seed=3, act_fifo=4):
    """One cell: the command's window, with the GEMV checked bit-exact.

    ``pl_latency`` is the cycles from an AR on the shared port (the scales
    and the payload's PL share) to its first beat; ``latency`` and ``gap``
    are the HBM ports'. ``meta_fifo`` and ``meta_min`` are the scale
    FIFO's depth and request batching.
    """
    k, rows = SHAPES[shape]['k'], SHAPES[shape]['rows']
    params = dict(PARAMS, **PRODUCTION, data_width=512, n_outputs=LANES,
                  sg_min_burst_beats=16, sg_pay_fifo=window, sg_credits=window,
                  sg_meta_fifo=meta_fifo, sg_meta_min_burst_beats=meta_min,
                  mm_act_fifo=act_fifo)
    topology = v80_hbm_read_topology(params, n_ports=n_ports, stripe_bytes=stripe,
                                     return_buffer_beats=max(128, window // n_ports))
    secondary = topology.regions[topology.secondary_region]
    lg_stripe, lg_ports = log2_int(stripe), log2_int(n_ports)
    gemv = StreamGemv(params, read_topology=topology)
    reader = StreamMultiPortReader(params, topology)
    m = Module()
    m.submodules.gemv = gemv
    m.submodules.reader = reader
    m.d.comb += [
        gemv.mem_rreq.connect(reader.rreq),
        reader.presp.connect(gemv.mem_rresp),
        reader.mresp.connect(gemv.mem_sresp),
        reader.pair_en.eq(gemv.supply.pair_ok),
        reader.triple_en.eq(gemv.supply.triple_ok),
    ]
    tile = make_tile(random.Random(seed), k, rows, Format.Q8_0, n_outputs=LANES)
    payload, meta = pack_stream_q8_0(tile['wsegs'], k, rows, n_outputs=LANES)
    pl_payload, ps_payload = ((b'', payload) if pl_beats is None
                              else split_sg1_payload(payload, pl_beats))
    payload_base, meta_base, pl_base = secondary.start + stripe - 64, 0x81000000, 0x80010000
    ps_image = ps_payload + bytes(-len(ps_payload) % 32)
    stats = dict(cycles=0, first=None, bursts=0, diag={}, scale_requests=0, payload_requests=0)
    records = []

    def timed(bus, port):
        """Answer each AR ``latency`` cycles on, a beat each ``gap`` cycles
        (hbm_window_replay.py's responder; the shared port's latency is
        its own here)."""
        yield Passive()
        shared = port == topology.shared_port
        beat_bytes = (topology.ports[port].axi_data_width or 512) // 8
        local = None if shared else secondary.ports.index(port)
        latency_cycles, port_gap = (pl_latency, 1) if shared else (latency, gap)
        pending = deque()
        next_free = 0
        for cycle in range(1 << 22):
            if stats['cycles']:
                break
            yield bus.ar.ready.eq(1)
            if (yield bus.ar.valid) and (yield bus.ar.ready):
                addr = yield bus.ar.bits.addr
                beats = (yield bus.ar.bits.len) + 1
                if shared:
                    # DDR4_0: the scales, and the payload's PL share.
                    start = addr
                    regions = [(meta_base, meta),
                               (pl_base, pl_payload) if pl_beats is not None
                               else (payload_base, payload)]
                    base, image = next((b, d) for b, d in regions
                                       if b <= addr < b + len(d))
                else:
                    stats['bursts'] += 1
                    start = ((n_ports * (addr >> lg_stripe) + local) << lg_stripe) \
                        | (addr & (stripe - 1))
                    base, image = payload_base, ps_image
                due = max(cycle + latency_cycles, next_free)
                for beat in range(beats):
                    off = start + beat_bytes * beat - base
                    pending.append((due + beat * port_gap,
                                    image[off:off + beat_bytes], beat == beats - 1))
                next_free = due + beats * port_gap
            if (yield bus.r.valid) and (yield bus.r.ready):
                pending.popleft()
            if pending and pending[0][0] <= cycle:
                _, data, last = pending[0]
                yield bus.r.valid.eq(1)
                yield bus.r.bits.data.eq(int.from_bytes(data, 'little'))
                yield bus.r.bits.last.eq(last)
            else:
                yield bus.r.valid.eq(0)
            yield

    def drive():
        for index, entry in enumerate(tile['act']):
            yield from act_write(gemv, index, entry)
        yield gemv.segs.ready.eq(1)
        if pl_beats is not None:
            yield gemv.sink.bits.ps_base.eq(payload_base)
            yield gemv.sink.bits.pl_beats.eq(pl_beats)
        yield from push_desc(gemv, Format.Q8_0, k, rows,
                             payload_base if pl_beats is None else pl_base, meta_base)
        for cycle in range(1 << 22):
            if (yield reader.presp.fire) and stats['first'] is None:
                stats['first'] = cycle
            # The accepted ARs by region (the reader's own request counters
            # are wired by the wrapper, not by this harness).
            if (yield gemv.mem_rreq.fire):
                stats['scale_requests' if (yield gemv.mem_rreq.bits.meta) else 'payload_requests'] += 1
            if (yield gemv.segs.fire):
                record = {}
                for field in record_fields(LANES):
                    record[field] = yield getattr(gemv.segs.bits, field)
                records.append(record)
            if (yield gemv.done):
                assert (yield gemv.status) == Status.OK
                stats['cycles'] = cycle
                break
            yield
        else:
            raise AssertionError('SG1 did not finish')
        for field in MM_STARVATION_FIELDS:
            stats['diag'][field] = yield gemv.diag[f'other_{field}']

    sim = Simulator(m)
    sim.add_clock(1e-6)
    for port, axi_reader in enumerate(reader.readers):
        sim.add_sync_process(lambda bus=axi_reader.bus, port=port:
                             (yield from timed(bus, port)))
    sim.add_sync_process(drive)
    sim.run()
    check_records(records, tile['exp'], n_outputs=LANES)
    diag = stats['diag']
    assert diag['run'] == diag['issue'] + diag['credit'] + sum(diag[m] for m in MASKS)
    result = dict(shape=shape, k=k, rows=rows, pl_latency=pl_latency, meta_fifo=meta_fifo,
                  meta_min=meta_min, window=window, act_fifo=act_fifo)
    result.update({f: diag[f] for f in ('run', 'issue', 'credit', 'first_issue_wait', 'macs',
                                        'payload_beats', 'scale_beats', 'scale_eligible_short',
                                        'scale_outstanding_gap', 'payload_outstanding_gap')})
    result['payload_requests'] = stats['payload_requests']
    result['scale_requests'] = stats['scale_requests']
    result['masks'] = sum(diag[m] for m in MASKS)
    result.update({m: diag[m] for m in MASKS})
    return result


def line(r):
    return (f'{r["pl_latency"]:>5} {r["meta_fifo"]:>5} {r["meta_min"]:>4} | {r["run"]:>5} {r["issue"]:>5} '
            f'{r["masks"]:>5} {r["first_issue_wait"]:>4} | ' + ' '.join(f'{r[m]:>4}' for m in MASKS)
            + f' | {r["scale_requests"]:>3} {r["scale_eligible_short"]:>5} {r["scale_outstanding_gap"]:>6}')


HEAD = ('pl-lat  fifo  min |   run issue masks  wait | ' + ' '.join(f'{m[5:]:>4}' for m in MASKS)
        + ' | s_req s_elig   s_gap')


def card_line(shape):
    run, issue, wait, masks = CARD[shape]
    return f'  card        32    8 | {run:>5} {issue:>5} {sum(masks):>5} {wait:>4} | ' + ' '.join(f'{c:>4}' for c in masks) + ' |'


def latency_table(shape='k, v'):
    """The shared port's latency swept, the V80 profile's scale parameters."""
    print(f'== the DDR4_0 port\'s latency against the scale window: {shape}, one tile on the port, fifo 32, requests '
          f'batched at 8 beats, payload window 1024, PL share 1 of 32')
    print(HEAD)
    print(card_line(shape))
    for pl_latency in (38, 78, 135, 200, 300):
        print(line(replay(shape=shape, pl_latency=pl_latency)), flush=True)


def knob_table(shape='k, v'):
    """The scale FIFO's depth and the request batching, at two latencies."""
    print(f'== the scale knobs: {shape}, one tile on the port')
    print(HEAD)
    print(card_line(shape))
    for pl_latency in (200, 300):
        for meta_fifo, meta_min in ((32, 8), (32, 1), (32, 16), (64, 8), (64, 1), (128, 8), (128, 1),
                                    (256, 8), (256, 16), (512, 16)):
            print(line(replay(shape=shape, pl_latency=pl_latency, meta_fifo=meta_fifo, meta_min=meta_min)), flush=True)
        print('-- the payload PL share off (all on HBM):')
        print(line(replay(shape=shape, pl_latency=pl_latency, meta_fifo=32, meta_min=8, pl_beats=None)), flush=True)


def shape_table(pl_latency=200):
    """Every shape against the card's counts at one latency."""
    print(f'== the shapes at pl latency {pl_latency}, fifo 32, requests batched at 8 beats')
    for shape in ('k, v', 'q', 'o', 'gate, up', 'down'):
        print(f'-- {shape}: k = {SHAPES[shape]["k"]}, {SHAPES[shape]["rows"]} rows on tile 0')
        print(HEAD)
        print(card_line(shape))
        print(line(replay(shape=shape, pl_latency=pl_latency)), flush=True)


def act_table(pl_latency=200):
    """The activation FIFO's depth against the pair-start mask."""
    print(f'== the activation FIFO (mm_act_fifo) against the pair-start mask: pl latency {pl_latency}, scale fifo 64')
    for shape in ('k, v', 'down'):
        print(f'-- {shape}')
        print(HEAD)
        print(card_line(shape))
        for act_fifo in (4, 8, 16):
            r = replay(shape=shape, pl_latency=pl_latency, meta_fifo=64, meta_min=8, act_fifo=act_fifo)
            print(line(r) + f'  | act_fifo {act_fifo}', flush=True)


if __name__ == '__main__':
    latency_table()
    knob_table()
    shape_table()
    act_table()
