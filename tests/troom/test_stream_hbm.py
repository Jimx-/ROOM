"""The V80 HBM adoption's reader side (room/plans/2026-12-07-troom-v80-hbm-adoption.md).

``StripeMap`` places each port's share of an N-way, S-byte interleave as
one linear range; these tests hold the map to its closed form, exercise
it on Amaranth values, check what ``ReadTopology.validate`` refuses, the
capability bit, and replay a striped GEMV bit-exact on the HBM topology
with a memory that decodes every bus address back to logical space.
"""

import random
from collections import deque

import pytest

from amaranth import Elaboratable, Module, Signal
from amaranth.sim import Delay, Passive, Simulator
from amaranth.utils import log2_int

from troom.abi import CAPS_SG1_HBM, CAPS_SG1_STRIPED, REG_CAPS
from troom.consts import Format, Status
from troom.platforms.v80 import (
    V80_HBM_PSEUDO_CHANNEL_BYTES,
    v80_hbm_read_topology,
    v80_read_topology,
)
from troom.stream import (
    ReadPort,
    ReadRegion,
    ReadTopology,
    StripeMap,
    StreamGemv,
    StreamMultiPortReader,
    pack_stream_q8_0,
)
from tests.troom.model import hbm_stripe_gather, hbm_stripe_split, split_sg1_payload
from tests.troom.test_ctrl import PARAMS as CTRL_PARAMS, CtrlTop, cread, run_ctrl
from tests.troom.test_stream import (
    PARAMS,
    act_write,
    check_records,
    make_tile,
    push_desc,
    record_fields,
)

GEOMETRY = [(n, s) for n in (1, 2, 4, 8, 16) for s in (1024, 4096, 16384)]


class _Offset(Elaboratable):
    """``offset = StripeMap.offset(addr)`` as hardware."""

    def __init__(self, stripe_map):
        self.stripe_map = stripe_map
        self.addr = Signal(32)
        self.offset = Signal(32)

    def elaborate(self, platform):
        m = Module()
        m.d.comb += self.offset.eq(self.stripe_map.offset(self.addr))
        return m


def addresses(rng, stripe):
    """Stripe edges, window ends and random addresses."""
    yield 0
    yield stripe - 1
    yield stripe
    yield 0x7fefffff & ~63
    for _ in range(24):
        yield rng.randrange(0, 0x80000000) & ~31


@pytest.mark.parametrize("n_ports,stripe", GEOMETRY)
def test_stripe_map_is_one_to_one_in_range_and_closed_form(n_ports, stripe):
    """One-to-one, in range, and equal to the closed form (openTPU's recipe)."""
    stripe_map = StripeMap(stripe, n_ports, aperture=V80_HBM_PSEUDO_CHANNEL_BYTES)
    lg_stripe, lg_ports = log2_int(stripe), log2_int(n_ports)
    placements = set()
    for index in range(0, 4096):
        logical = index * stripe
        port, offset = logical >> lg_stripe & (n_ports - 1), stripe_map.offset(logical)
        # Closed form: stripe i lives in port i mod N at (i // N) * S.
        assert port == index % n_ports
        assert offset == index // n_ports * stripe
        assert (port, offset) not in placements, 'two stripes in one place'
        placements.add((port, offset))
        assert offset < V80_HBM_PSEUDO_CHANNEL_BYTES, 'past the pseudo-channel'
        assert stripe_map.offset(logical + 77) == offset + 77
        assert stripe_map.offset(logical + stripe - 1) == offset + stripe - 1
    # The identity at N = 1, where the 2 GiB window cannot fit a 1 GiB
    # pseudo-channel: the profile needs two ports or more, and each
    # port's share of the window is 2 GiB / N.
    last = stripe_map.offset(0x7fefffff)
    assert (last < V80_HBM_PSEUDO_CHANNEL_BYTES) == (n_ports >= 2)
    assert last < (0x80000000 >> log2_int(n_ports))
    if n_ports == 1:
        assert stripe_map.offset(0x12345678) == 0x12345678
    rng = random.Random(n_ports * 100 + stripe)
    for logical in addresses(rng, stripe):
        index, within = divmod(logical, stripe)
        assert stripe_map.offset(logical) == (index // n_ports * stripe + within)


@pytest.mark.parametrize("n_ports,stripe", [(2, 1024), (8, 4096), (16, 16384)])
def test_stripe_map_on_hardware_values(n_ports, stripe):
    """The same map evaluated as an Amaranth expression."""
    stripe_map = StripeMap(stripe, n_ports, aperture=V80_HBM_PSEUDO_CHANNEL_BYTES)
    dut = _Offset(stripe_map)
    rng = random.Random(n_ports * stripe)
    probes = [a & ~31 for a in addresses(rng, stripe)]

    def drive():
        # Combinational: no clock, one settle per probe.
        for logical in probes:
            yield dut.addr.eq(logical)
            yield Delay(1e-6)
            assert (yield dut.offset) == stripe_map.offset(logical), logical

    sim = Simulator(dut)
    sim.add_process(drive)
    sim.run()


def topology(n_ports, stripe, *, map_kwargs=None, mapped=None):
    """The HBM topology's shape with small buffers, for the refusals below."""
    compacted = StripeMap(*(map_kwargs or (stripe, n_ports)))
    default = dict(
        ports=(ReadPort('pl', 0, 256),
               *(ReadPort(f'hbm{i}', 2, max(64, stripe // 32), axi_data_width=256,
                          address_map=compacted if mapped is None or i in mapped else None)
                 for i in range(n_ports))),
        regions=(ReadRegion(0x80000000, 0xff000000, (0, )),
                 ReadRegion(0x1000, 0x7ff00000, tuple(range(1, 1 + n_ports)),
                            stripe_bytes=stripe)),
        primary_region=0, scale_region=0, shared_port=0, secondary_region=1,
        retirement_lanes=3, dual_bank_shared_port=True, register_axi_requests=True)
    return ReadTopology(**default)


@pytest.mark.parametrize(
    "kwargs, message",
    [ (dict(map_kwargs=(1024, 8, 0x40000000)), 'must match the region interleave'),
      (dict(map_kwargs=(4096, 4, 0x40000000)), 'must match the region interleave'),
      (dict(map_kwargs=(4096, 8, 0x1000)), 'exceeds the port aperture'),
      (dict(mapped=range(3)), 'must share one address map') ])
def test_validate_refuses_a_mismatched_map(kwargs, message):
    with pytest.raises(ValueError, match=message):
        topology(8, 4096, **kwargs).validate(32, 64)


def test_validate_refuses_a_map_on_a_direct_region():
    with pytest.raises(ValueError, match='must match the region interleave'):
        ReadTopology(
            ports=(ReadPort('pl', 0, 256), ReadPort('one', 2, 64, address_map=StripeMap(4096, 1))),
            regions=(ReadRegion(0x80000000, 0xff000000, (0, )),
                     ReadRegion(0x1000, 0x7ff00000, (1, ))),
            primary_region=0, scale_region=0, shared_port=0, secondary_region=1,
            retirement_lanes=3).validate(32, 64)


@pytest.mark.parametrize("hbm, expected", [(False, 0), (True, 1 << CAPS_SG1_HBM)])
def test_hbm_capability_bit(hbm, expected):
    def drive():
        caps = yield from cread(top.axil, REG_CAPS)
        assert caps & (1 << CAPS_SG1_STRIPED)
        assert caps & (1 << CAPS_SG1_HBM) == expected

    top = CtrlTop(CTRL_PARAMS, sg1_striped=True, sg1_hbm=hbm)
    run_ctrl(top, drive)


def test_hbm_profile_advertises_the_bit_and_ddr_does_not():
    from troom.wrapper import TroomWrapper
    wide = dict(PARAMS, data_width=512)
    for read_topology, expected in (
            (v80_hbm_read_topology(wide, n_ports=2, stripe_bytes=4096,
                                   return_buffer_beats=128), True),
            (v80_read_topology(wide), False)):
        wrapper = TroomWrapper(wide, mem_base=0x80000000,
                              mem_size=0x7f000000, mmio_base=0xff000000,
                              read_topology=read_topology)
        assert wrapper.ctrl.sg1_hbm is expected
        assert [name for name in wrapper.aux_buses] == (
            [f'hbm{i}' for i in range(2)] if expected else ['ddr1'])


def test_hbm_profile_rules():
    params = dict(PARAMS, data_width=512)
    assert [port.name for port in v80_hbm_read_topology(params).ports] == [
        'pl', *[f'hbm{i}' for i in range(8)]]
    for port in v80_hbm_read_topology(params).ports[1:]:
        assert port.axi_data_width == 256
        assert port.address_map == StripeMap(4096, 8, aperture=V80_HBM_PSEUDO_CHANNEL_BYTES)
    with pytest.raises(ValueError):
        v80_hbm_read_topology(params, n_ports=6)
    with pytest.raises(ValueError):
        v80_hbm_read_topology(params, return_buffer_beats=32)
    with pytest.raises(ValueError):
        v80_hbm_read_topology(params, stripe_bytes=3000)


@pytest.mark.parametrize("n_ports, stripe, length", [(1, 64, 500), (2, 1024, 5000), (8, 4096, 40000)])
def test_model_split_matches_the_map(n_ports, stripe, length):
    payload = bytes((i * 37 + 11) & 0xff for i in range(length))
    images = hbm_stripe_split(payload, n_ports, stripe)
    stripe_map = StripeMap(stripe, n_ports)
    assert sum(map(len, images)) == length
    for logical in range(0, length, 31):
        port = (logical // stripe) % n_ports
        assert images[port][stripe_map.offset(logical)] == payload[logical]
    assert hbm_stripe_gather(images, stripe, length) == payload


def pack(fmt, wsegs, k, rows, n_outputs):
    if fmt in (Format.Q4_K, Format.Q6_K):
        from troom.stream import pack_stream_kquant
        return pack_stream_kquant(fmt, wsegs, k, rows, n_outputs)
    if fmt == Format.Q5_0:
        from troom.stream import pack_stream_q5_0
        return pack_stream_q5_0(wsegs, k, rows, n_outputs)
    return pack_stream_q8_0(wsegs, k, rows, n_outputs)


@pytest.mark.parametrize("n_ports, stripe, pl_beats, fmt", [
    (2, 1024, None, Format.Q8_0),
    (2, 1024, 13, Format.Q8_0),
    (8, 4096, None, Format.Q8_0),
    (8, 4096, 0, Format.Q8_0),
    (8, 4096, 11, Format.Q8_0),
    (4, 4096, 13, Format.Q8_0),
    (8, 4096, 13, Format.Q6_K),
    (8, 4096, 13, Format.Q5_0),
])
def test_hbm_striped_replay_bit_exact(n_ports, stripe, pl_beats, fmt):
    """Records stay bit-exact through the compacted map on 256-bit ports.

    Each port's memory decodes every bus address back to logical space,
    re-encodes it with the reader's own map and requires the same
    address, so each burst the hardware issues is checked against the
    Python map; a burst must also be one stripe run inside one 4 KiB
    page. Bases are unaligned to the stripe, bursts clip at stripe and
    chunk boundaries, and the ports answer with different latencies.
    """
    params = dict(PARAMS, data_width=512, n_outputs=5, sg_min_burst_beats=16,
                  sg_pay_fifo=256, sg_credits=256)
    read_topology = v80_hbm_read_topology(params, n_ports=n_ports, stripe_bytes=stripe,
                                          return_buffer_beats=max(64, stripe // 32))
    primary, secondary = read_topology.payload_regions
    primary_port, = primary.ports
    gemv = StreamGemv(params, read_topology=read_topology)
    reader = StreamMultiPortReader(params, read_topology)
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
    # K-quants and Q5_0 take the geometry of their striped tests.
    k, rows = (512, 11) if fmt != Format.Q8_0 else (992, 16)
    tile = make_tile(random.Random(4), k, rows, fmt, n_outputs=5)
    payload, meta = pack(fmt, tile['wsegs'], k, rows, 5)
    # A short first stripe: the payload starts one beat before a boundary.
    payload_base = secondary.start + stripe - 64
    meta_base = read_topology.scales.start + 0x1000
    pl_base = primary.start + 0x2000
    if pl_beats is not None:
        pl_payload, ps_payload = split_sg1_payload(payload, pl_beats)
    else:
        pl_payload, ps_payload = b'', payload
    lg_stripe, lg_ports = log2_int(stripe), log2_int(n_ports)
    seen = [set() for _ in read_topology.ports]
    records, retired, triple_cycles = [], bytearray(), []

    def memory(bus, port):
        yield Passive()
        beat_bytes = (read_topology.ports[port].axi_data_width or 512) // 8
        regions = ((meta_base, meta), (pl_base, pl_payload)) if port == primary_port \
            else ((payload_base, ps_payload), )
        address_map = read_topology.ports[port].address_map
        # The map's port number is the index inside the secondary
        # region, where the shared port does not count.
        local = secondary.ports.index(port) if port != primary_port else None
        pending = deque()
        yield bus.ar.ready.eq(1)
        for cycle in range(6000):
            if (yield bus.ar.valid) and (yield bus.ar.ready):
                bus_addr = yield bus.ar.bits.addr
                beats = (yield bus.ar.bits.len) + 1
                assert 1 << (yield bus.ar.bits.size) == beat_bytes
                if port == primary_port:
                    start = bus_addr
                else:
                    # Stripe i lives in port i mod N at (i // N) * S.
                    start = ((n_ports * (bus_addr >> lg_stripe) + local) << lg_stripe) \
                        | (bus_addr & (stripe - 1))
                    assert (start >> lg_stripe) % n_ports == local
                    assert address_map.offset(start) == bus_addr
                    assert start >> lg_stripe == (start + beat_bytes * beats - 1) >> lg_stripe
                    assert bus_addr >> 12 == (bus_addr + beat_bytes * beats - 1) >> 12
                base, image = next((base, data) for base, data in regions
                                   if base <= start < base + len(data))
                assert start + beat_bytes * beats <= base + (len(image) + 63) // 64 * 64
                for beat in range(beats):
                    beat_addr = start + beat_bytes * beat
                    assert beat_addr not in seen[port]
                    seen[port].add(beat_addr)
                    pending.append((cycle + 2 + port * 3,
                                    image[beat_addr - base:beat_addr - base + beat_bytes],
                                    beat == beats - 1))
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
        yield from push_desc(gemv, fmt, k, rows,
                             payload_base if pl_beats is None else pl_base, meta_base)
        for cycle in range(6000):
            if (yield reader.presp.fire):
                lanes = yield reader.presp.bits.beat_count
                if lanes == 3:
                    triple_cycles.append(cycle)
                for lane in range(lanes):
                    data = yield reader.presp.bits[f'data{lane}']
                    offset = len(retired)
                    expected = payload[offset:offset + 64]
                    assert data.to_bytes(64, 'little') == expected, (offset, lane)
                    retired.extend(expected)
            if (yield gemv.segs.fire):
                record = {}
                for field in record_fields(5):
                    record[field] = yield getattr(gemv.segs.bits, field)
                records.append(record)
            if (yield gemv.done):
                assert (yield gemv.status) == Status.OK
                break
            yield
        else:
            raise AssertionError('SG1 did not finish')
        assert bytes(retired) == payload

    sim = Simulator(m)
    sim.add_clock(1e-6)
    for port, axi_reader in enumerate(reader.readers):
        sim.add_sync_process(lambda bus=axi_reader.bus, port=port:
                             (yield from memory(bus, port)))
    sim.add_sync_process(drive)
    sim.run()
    check_records(records, tile['exp'], n_outputs=5)
    if fmt == Format.Q8_0:
        assert triple_cycles, 'five lanes never retired three beats'
    hp_beat_bytes = 32
    assert set().union(*(seen[port] for port in secondary.ports)) == set(
        range(payload_base, payload_base + len(ps_payload), hp_beat_bytes))
    assert seen[primary_port] == (
        set(range(pl_base, pl_base + len(pl_payload), 64))
        | set(range(meta_base, meta_base + len(meta), 64)))


def test_hbm_window_replay_runs_bit_exact_on_timed_ports():
    """The timed-port replay (tests/troom/hbm_window_replay.py) in one
    small cell: bit-exact, and the payload rate sane for a window that
    holds rate x round trip."""
    from tests.troom.hbm_window_replay import replay
    result = replay(window=512, latency=135, rows=64)
    assert result['beats'] == 64 * 1024 // 64      # k bytes a row; scales ride meta
    assert result['bursts'] > 0 and result['first'] >= 38   # the PL share returns first
    # With instant memory the production geometry takes 2.29 beats a
    # cycle (the lanes' cadence, 91% of their 2.5 nominal); a 512-beat
    # window at a 135-cycle round trip reaches 86% of that over a long
    # run, where 256 falls to 1.16.
    assert result['rate'] > 1.2, result
