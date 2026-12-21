"""Replay the H1 reader against timed HBM ports: payload rate versus window.

The reader of the HBM profile (eight 256-bit ports, the compacted 4 KiB
stripe map) runs a Q8_0 GEMV bit-exact against responders that model
what the plan assumes of each port: no data before a fixed latency, then
at most one 32-byte beat a cycle (4.32 GB/s at the core clock). The
outstanding window (``sg_pay_fifo = sg_credits``) bounds the payload
rate at window / round trip, so the payload rate against the window and
the latency is the pre-silicon form of the adoption plan's section 1.3:

    .venv/bin/python -m tests.troom.hbm_window_replay            # the table
    pytest tests/troom/test_stream_hbm.py -k window               # one cell

Each cell reports the payload rate over the whole command (start to the
last record) and from the first returned beat on, in 64-byte beats a
cycle. Five Q8_0 lanes ask for 2.5 beats a cycle of payload (160 of
their 170 bytes a cycle; scales ride DDR4_0).
"""

import random
from collections import deque

from amaranth import Module
from amaranth.sim import Passive, Simulator
from amaranth.utils import log2_int

from troom.consts import Format, Status
from troom.platforms.v80 import v80_hbm_read_topology
from troom.stream import StreamGemv, StreamMultiPortReader, pack_stream_q8_0
from tests.troom.model import split_sg1_payload
from tests.troom.test_stream import (
    PARAMS,
    act_write,
    check_records,
    make_tile,
    push_desc,
    record_fields,
)

LANES = 5
BEAT_BYTES = 64

# The V80 profile's geometry as scripts/troom-v80-rtl.sh builds it,
# over the test defaults: with these the lanes' cadence in pysim is
# 2.29 payload beats a cycle, the 2.27 the board's counters show for
# its issue phase (441 MB of payload and scales in 21.3 ms). The small
# test parameters (16 KiB TMEM, four banks, k <= 1024) hold it at 2.05,
# so they must not set the ceiling a prediction is read against.
PRODUCTION = dict(
    act_max_k=4096, tmem_bytes=262144, n_tmem_banks=8, mm_out_depth=24,
    cmd_queue_depth=8, seq_bits=16, id_width=6, n_events=8,
    vec_unary_ctx=32, vec_result_q=32, vec_add_units=4, vec_mul_units=4,
    vec_quant_pipe=True, vec_read_prefetch=True, vec_pack_stream=True,
    vec_lanes=4, vbuild_max_head_dim=128, vbuild_k4_selective=True,
    mm_starvation_counters=True)


def replay(*, window=512, latency=135, gap=1, k=1024, rows=512, pl_beats=1,
           n_ports=8, stripe=4096, seed=3):
    """One cell: the run's counters, with the GEMV checked bit-exact.

    ``latency`` is the cycles from an AR to its first beat and ``gap``
    the cycles between a port's beats (1: line rate); ``pl_beats`` is
    the descriptor's PL share per 32-beat chunk (None: all on HBM).
    """
    params = dict(PARAMS, **PRODUCTION, data_width=512, n_outputs=LANES,
                  sg_min_burst_beats=16, sg_pay_fifo=window, sg_credits=window)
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
    stats = dict(cycles=0, first=None, bursts=0)
    records = []

    def timed(bus, port):
        """Answer each AR ``latency`` cycles on, a beat each ``gap`` cycles.

        A port's beats never overlap: a burst's first beat is presented
        no earlier than the port's next free cycle. An HBM port sees the
        port-relative offset the reader issues, which decodes to the
        logical address of the stripe it belongs to.
        """
        yield Passive()
        shared = port == topology.shared_port
        beat_bytes = (topology.ports[port].axi_data_width or 512) // 8
        local = None if shared else secondary.ports.index(port)
        latency_cycles, port_gap = (38, 1) if shared else (latency, gap)
        pending = deque()
        next_free = 0
        for cycle in range(1 << 21):
            if stats['cycles']:
                break
            yield bus.ar.ready.eq(1)
            if (yield bus.ar.valid) and (yield bus.ar.ready):
                addr = yield bus.ar.bits.addr
                beats = (yield bus.ar.bits.len) + 1
                if shared:
                    # DDR4_0: the scales, and the payload's PL share (all
                    # of it when the descriptor has no secondary part).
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
        for cycle in range(1 << 21):
            if (yield reader.presp.fire) and stats['first'] is None:
                stats['first'] = cycle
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

    sim = Simulator(m)
    sim.add_clock(1e-6)
    for port, axi_reader in enumerate(reader.readers):
        sim.add_sync_process(lambda bus=axi_reader.bus, port=port:
                             (yield from timed(bus, port)))
    sim.add_sync_process(drive)
    sim.run()
    check_records(records, tile['exp'], n_outputs=LANES)
    beats = len(ps_payload) // BEAT_BYTES + len(pl_payload) // BEAT_BYTES
    return dict(window=window, latency=latency, gap=gap, pl_beats=pl_beats,
                n_ports=n_ports, beats=beats, bursts=stats['bursts'],
                cycles=stats['cycles'], first=stats['first'],
                rate=beats / stats['cycles'],
                steady=beats / (stats['cycles'] - stats['first']))


def table():
    """The plan's section 1.3 as the reader delivers it."""
    print(f'HBM profile, {LANES} Q8_0 lanes, k = 1024, 512 rows, PL share 1 of 32, '
          f'production geometry: payload beats (64 B) a cycle; the lanes take '
          f'{replay(window=2048, latency=2)["steady"]:.2f} with instant memory')
    print(f'{"window":>6} {"latency":>7} | {"beats":>5} {"bursts":>6} {"cycles":>6} '
          f'{"first":>5} | {"rate":>5} {"steady":>6} | GB/s')
    rows = []
    for latency in (57, 99, 135, 200):
        for window in (256, 512, 1024):
            result = replay(window=window, latency=latency)
            rows.append(result)
            print(f'{result["window"]:>6} {result["latency"]:>7} | {result["beats"]:>5} '
                  f'{result["bursts"]:>6} {result["cycles"]:>6} {result["first"]:>5} | '
                  f'{result["rate"]:5.2f} {result["steady"]:6.2f} | '
                  f'{result["rate"] * BEAT_BYTES * 134.944564e6 / 1e9:5.2f}')
    return rows


if __name__ == '__main__':
    table()
