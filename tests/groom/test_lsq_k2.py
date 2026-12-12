"""LSQ allocation, ordering, retry, and writeback through the registered input."""

import json
from pathlib import Path
from types import SimpleNamespace

import pytest

from amaranth import *
from amaranth.sim import Simulator

from room.consts import (FUType, IssueQueueType, MemoryCommand, RegisterType,
                         UOpCode)
from room.types import HasCoreParams

from groom.lsu import LoadStoreUnit


def lsq_params(entries):
    with open(
            Path(__file__).resolve().parents[2] /
            'config/groom/default.json') as f:
        params = json.load(f)
    params['lsq_entries_per_warp'] = entries
    return params


class LSQHarness(HasCoreParams, Elaboratable):
    """LoadStoreUnit alone with its memory interfaces exposed."""

    def __init__(self, params):
        super().__init__(params)

    def elaborate(self, platform):
        m = Module()
        lsu = m.submodules.lsu = LoadStoreUnit(self.params, sim_debug=True)

        m.d.comb += [
            lsu.exec_iresp.ready.eq(1),
            lsu.exec_fresp.ready.eq(1),
        ]

        self.alloc = lsu.lsu_debug
        self.exec_req = lsu.exec_req
        self.fp_std = lsu.fp_std
        self.dcache_req = lsu.dcache_req
        self.dcache_resp = lsu.dcache_resp
        self.dcache_nack = lsu.dcache_nack
        self.exec_fresp = lsu.exec_fresp
        self.exec_iresp = lsu.exec_iresp
        self.warp_memory = lsu.warp_memory
        self.warp_lsq_full = lsu.warp_lsq_full

        return m


def load_fields(uop_id):
    return [
        ('uop_id', uop_id),
        ('opcode', UOpCode.LD),
        ('iq_type', IssueQueueType.MEM),
        ('fu_type', FUType.MEM),
        ('is_load', 1),
        ('uses_ldq', 1),
        ('mem_cmd', MemoryCommand.READ),
        ('mem_size', 2),
        ('dst_rtype', RegisterType.FIX),
        ('ldst', 5),
        ('ldst_valid', 1),
        ('tmask', 0b1111),
    ]


def store_fields(uop_id):
    # Fused integer store: address and data in one micro-op.
    return [
        ('uop_id', uop_id),
        ('opcode', UOpCode.STA),
        ('iq_type', IssueQueueType.MEM),
        ('fu_type', FUType.MEM),
        ('is_sta', 1),
        ('is_std', 1),
        ('uses_stq', 1),
        ('mem_cmd', MemoryCommand.WRITE),
        ('mem_size', 2),
        ('tmask', 0b1111),
    ]


def split_sta_fields(uop_id):
    # FP store address half; the data half arrives through fp_std.
    return [
        ('uop_id', uop_id),
        ('opcode', UOpCode.STA),
        ('iq_type', IssueQueueType.FMEM),
        ('fu_type', FUType.F2IMEM),
        ('is_sta', 1),
        ('fp_valid', 1),
        ('uses_stq', 1),
        ('mem_cmd', MemoryCommand.WRITE),
        ('mem_size', 2),
        ('tmask', 0b1111),
    ]


def amo_fields(uop_id):
    # AMO: is_sta & is_std (fused-store-like) plus the serial bit.
    return [
        ('uop_id', uop_id),
        ('opcode', UOpCode.AMO_AG),
        ('iq_type', IssueQueueType.MEM),
        ('fu_type', FUType.MEM),
        ('is_sta', 1),
        ('is_std', 1),
        ('is_amo', 1),
        ('uses_stq', 1),
        ('mem_cmd', MemoryCommand.AMO_ADD),
        ('mem_size', 2),
        ('tmask', 0b1111),
    ]


def run_scenario(stimulus, entries=2):
    params = lsq_params(entries)
    n_threads = params['n_threads']
    dut = LSQHarness(params)
    sim = Simulator(dut)
    sim.add_clock(1e-6)

    events = {
        'cycle': 0,
        'req': {},
        'enqueue': {},
        'alloc': {},
        'tag': {},
        'lanes': {},
        'req_data': {},
        'iresp': {},
        'iresp_data': {},
    }

    sampled = {'cycle': -1}

    def sample():
        if sampled['cycle'] == events['cycle']:
            return
        sampled['cycle'] = events['cycle']
        for t in range(n_threads):
            if (yield dut.dcache_req[t].valid) and (yield dut.dcache_req[t].ready):
                uop_id = (yield dut.dcache_req[t].bits.uop.uop_id)
                events['req'].setdefault(uop_id, events['cycle'])
                events['tag'].setdefault(
                    uop_id, (yield dut.dcache_req[t].bits.uop.lsq_wid))
                key = (uop_id, t)
                events['lanes'][key] = events['lanes'].get(key, 0) + 1
                events['req_data'][key] = (yield dut.dcache_req[t].bits.data)
        if (yield dut.exec_req.valid) and (yield dut.exec_req.ready):
            uop_id = (yield dut.exec_req.bits.uop.uop_id)
            events['enqueue'].setdefault(uop_id, events['cycle'])
        if (yield dut.alloc.valid):
            uop_id = (yield dut.alloc.bits.uop_id)
            events['alloc'].setdefault(uop_id, events['cycle'])
        if (yield dut.exec_iresp.valid):
            uop_id = (yield dut.exec_iresp.bits.uop.uop_id)
            events['iresp'].setdefault(uop_id, events['cycle'])
            for t in range(n_threads):
                events['iresp_data'][(uop_id, t)] = (
                    yield dut.exec_iresp.bits.data[t])

    def tick():
        yield from sample()
        yield
        events['cycle'] += 1

    def step():
        # Advance one edge, then sample: the cycle that a pending
        # drive becomes active in is sampled, unlike tick().
        yield from sample()
        yield
        events['cycle'] += 1
        yield from sample()

    def settle(n=5):
        for _ in range(n):
            yield from tick()

    def try_drive(fields, wid, addr, data=0):
        # Start from a zeroed micro-op: a fields list only carries the
        # bits its scenario cares about, and the request port retains
        # whatever the previous drive left in the rest.
        yield dut.exec_req.bits.uop.eq(0)
        for name, value in fields:
            yield getattr(dut.exec_req.bits.uop, name).eq(value)
        yield dut.exec_req.bits.wid.eq(wid)
        for t in range(n_threads):
            yield dut.exec_req.bits.addr[t].eq(addr)
            yield dut.exec_req.bits.data[t].eq(data)
        yield dut.exec_req.valid.eq(1)
        # The port handshake enqueues the request. The LSU debug port
        # reports allocation separately, including after a retry.
        yield from step()
        fired = (yield dut.exec_req.ready)
        yield dut.exec_req.valid.eq(0)
        yield from step()
        return fired

    def drive_fp_std(wid, data):
        yield dut.fp_std.bits.wid.eq(wid)
        for t in range(n_threads):
            yield dut.fp_std.bits.data[t].eq(data + t)
        yield dut.fp_std.valid.eq(1)
        yield from step()
        ready = (yield dut.fp_std.ready)
        yield dut.fp_std.valid.eq(0)
        yield from step()
        return ready

    def respond(tag, data=0x1000):
        for t in range(n_threads):
            yield dut.dcache_resp[t].valid.eq(1)
            yield dut.dcache_resp[t].bits.uop.lsq_wid.eq(tag)
            yield dut.dcache_resp[t].bits.uop.lsq_tid.eq(t)
            yield dut.dcache_resp[t].bits.data.eq(data + t)
        yield from tick()
        for t in range(n_threads):
            yield dut.dcache_resp[t].valid.eq(0)
        yield from tick()

    def nack(tag, tid):
        yield dut.dcache_nack[tid].valid.eq(1)
        yield dut.dcache_nack[tid].bits.uop.lsq_wid.eq(tag)
        yield dut.dcache_nack[tid].bits.uop.lsq_tid.eq(tid)
        yield from tick()
        yield dut.dcache_nack[tid].valid.eq(0)
        yield from tick()

    ctx = SimpleNamespace(
        dut=dut,
        events=events,
        n_threads=n_threads,
        tick=tick,
        step=step,
        settle=settle,
        try_drive=try_drive,
        drive_fp_std=drive_fp_std,
        respond=respond,
        nack=nack,
    )

    def process():
        for t in range(n_threads):
            yield dut.dcache_req[t].ready.eq(1)
            yield dut.dcache_resp[t].valid.eq(0)
            yield dut.dcache_nack[t].valid.eq(0)
        yield dut.exec_req.valid.eq(0)
        yield dut.fp_std.valid.eq(0)
        yield from settle(3)
        yield from stimulus(ctx)
        yield from settle(10)

    sim.add_sync_process(process)
    sim.run()
    return events


def test_coresident_independent_loads_both_fire():
    """Two non-overlapping loads of one warp co-issue: the second keeps
    the fire-at-allocate fast path instead of serializing behind the
    first, and the per-warp exports OR the two entries."""

    def stimulus(d):
        ev = d.events
        assert (yield from d.try_drive(load_fields(1), 0, 0x1000))
        a_alloc = ev['req'][1]
        assert a_alloc is not None, 'load A never issued'

        assert (yield from d.try_drive(load_fields(2), 0, 0x2000))
        b_alloc = ev['req'][2]
        assert b_alloc is not None, 'load B never issued at allocate'
        assert ev['req'][2] == ev['alloc'][2], 'load B missed the fast path'
        assert ev['tag'][1] != ev['tag'][2], 'loads shared one entry'

        assert (yield d.dut.warp_memory[0]) == 1
        assert (yield d.dut.warp_lsq_full[0]) == 1, 'both slots resident'

        yield from d.respond(ev['tag'][1], data=0x1100)
        # Let A's writeback clear its entry before sampling occupancy.
        yield from d.settle(2)
        assert (yield d.dut.warp_memory[0]) == 1, 'B still resident'
        assert (yield d.dut.warp_lsq_full[0]) == 0, 'one slot freed'

        yield from d.respond(ev['tag'][2], data=0x2200)
        yield from d.settle()
        assert (yield d.dut.warp_memory[0]) == 0, 'warp never drained'

    events = run_scenario(stimulus)
    assert events['iresp'][1] is not None, 'load A never wrote back'
    assert events['iresp'][2] is not None, 'load B never wrote back'
    for t in range(4):
        assert events['iresp_data'][(1, t)] == 0x1100 + t
        assert events['iresp_data'][(2, t)] == 0x2200 + t
    # Each load issued its four lanes exactly once.
    for t in range(4):
        assert events['lanes'][(1, t)] == 1
        assert events['lanes'][(2, t)] == 1


def test_overlapping_store_blocks_younger_load():
    """A load overlapping an older resident store of its warp waits for
    the store to leave the LSQ before issuing (no forwarding exists)."""

    def stimulus(d):
        ev = d.events
        assert (yield from d.try_drive(store_fields(1), 0, 0x1000, data=0xABCD))
        assert ev['req'][1] is not None, 'store A never issued'

        # Same word: the ordering filter must hold load B in the LSQ.
        assert (yield from d.try_drive(load_fields(2), 0, 0x1000))
        yield from d.settle()
        assert 2 not in ev['req'], 'overlapping load issued early'
        assert ev['alloc'][2] is not None, 'load B never allocated'

        yield from d.respond(ev['tag'][1])
        yield from d.settle()
        assert ev['req'][2] is not None, 'load B never issued after A'
        assert ev['req'][2] > ev['req'][1]

        yield from d.respond(ev['tag'][2], data=0x3300)
        yield from d.settle()
        assert (yield d.dut.warp_memory[0]) == 0

    events = run_scenario(stimulus)
    assert events['iresp'][2] is not None, 'load B never wrote back'


def test_fused_store_slow_path_when_sibling_resident():
    """A fused store loses the fire-at-allocate fast path while any
    sibling entry is valid, even without an address conflict: its
    request comes through the wakeup path, strictly after its allocate
    cycle."""

    def stimulus(d):
        ev = d.events
        assert (yield from d.try_drive(store_fields(1), 0, 0x1000, data=1))
        assert ev['req'][1] is not None
        assert ev['req'][1] == ev['alloc'][1], 'store A missed the fast path'

        # Non-overlapping, but not alone: no fire-at-allocate — the
        # request must come later, through the wakeup path.
        assert (yield from d.try_drive(store_fields(2), 0, 0x9000, data=2))
        assert ev['alloc'][2] is not None, 'store B never allocated'
        yield from d.settle()
        assert ev['req'][2] is not None, 'store B never issued'
        assert ev['req'][2] > ev['alloc'][2], 'store B fired at allocate'

        yield from d.respond(ev['tag'][1])
        yield from d.settle()
        assert ev['req'][2] > ev['req'][1]

        yield from d.respond(ev['tag'][2])
        yield from d.settle()
        assert (yield d.dut.warp_memory[0]) == 0

    events = run_scenario(stimulus)
    assert 1 not in events['iresp'] and 2 not in events['iresp'], \
        'stores must not write back'


@pytest.mark.parametrize('entries', [1, 2])
def test_split_store_single_in_progress_and_fp_std_fill(entries):
    """At most one split store is in progress per warp: a second split
    store address cannot allocate while a data-less store waits for its
    fp_std data, and the fill completes the first store."""

    def stimulus(d):
        ev = d.events
        assert (yield from d.try_drive(split_sta_fields(1), 0, 0x1000))
        yield from d.settle()
        assert 1 not in ev['req'], 'split store fired without data'

        assert (yield from d.try_drive(split_sta_fields(2), 0, 0x5000))
        yield from d.settle()
        assert 2 not in ev['alloc'], 'second split store allocated before data'
        assert 2 not in ev['tag']

        assert (yield from d.drive_fp_std(0, 0x600D)), 'fp_std fill not accepted'
        yield from d.settle()
        assert ev['req'][1] is not None, 'filled store never issued'
        for t in range(4):
            assert events_req_data(ev, 1, t) == 0x600D + t

        yield from d.respond(ev['tag'][1])
        yield from d.settle()

        assert 2 in ev['alloc'], 'buffered second store never allocated'
        assert (yield from d.drive_fp_std(0, 0x700D))
        yield from d.settle()
        assert ev['req'][2] is not None
        for t in range(4):
            assert events_req_data(ev, 2, t) == 0x700D + t

        yield from d.respond(ev['tag'][2])
        yield from d.settle()
        assert (yield d.dut.warp_memory[0]) == 0

    def events_req_data(ev, uop_id, t):
        return ev['req_data'][(uop_id, t)]

    events = run_scenario(stimulus, entries=entries)
    assert 1 not in events['iresp'] and 2 not in events['iresp']


def test_nack_retry_on_second_entry():
    """A nacked lane of the second entry retries without disturbing the
    first entry."""

    def stimulus(d):
        ev = d.events
        assert (yield from d.try_drive(load_fields(1), 0, 0x1000))
        assert (yield from d.try_drive(load_fields(2), 0, 0x2000))

        yield from d.nack(ev['tag'][2], 0)
        yield from d.settle()

        yield from d.respond(ev['tag'][1], data=0x9100)
        yield from d.respond(ev['tag'][2], data=0x9200)
        yield from d.settle()
        assert (yield d.dut.warp_memory[0]) == 0

    events = run_scenario(stimulus)
    # The nacked lane re-issued; everything else fired exactly once.
    assert events['lanes'][(2, 0)] == 2, 'nacked lane never retried'
    for t in range(1, 4):
        assert events['lanes'][(2, t)] == 1
        assert events['lanes'][(1, t)] == 1
    assert events['lanes'][(1, 0)] == 1, 'entry A disturbed by the nack'
    assert events['iresp'][1] is not None
    assert events['iresp'][2] is not None


def test_warp_exports_are_per_warp():
    """The per-warp exports OR across a warp's entries and leave other
    warps untouched: warp_memory tracks any resident entry (or an
    allocating request) of the warp; warp_lsq_full asserts only when
    every slot of the warp is resident."""

    def stimulus(d):
        ev = d.events
        assert (yield from d.try_drive(load_fields(1), 0, 0x1000))
        assert (yield from d.try_drive(load_fields(2), 0, 0x2000))
        # A single entry in warp 1: memory set, full clear.
        assert (yield from d.try_drive(load_fields(3), 1, 0x3000))

        assert (yield d.dut.warp_memory) == 0b0011
        assert (yield d.dut.warp_lsq_full) == 0b0001

        # Drain warp 0: its bits clear while warp 1's stay.
        yield from d.respond(ev['tag'][1])
        yield from d.respond(ev['tag'][2])
        yield from d.settle()
        assert (yield d.dut.warp_memory) == 0b0010
        assert (yield d.dut.warp_lsq_full) == 0b0000

        yield from d.respond(ev['tag'][3])
        yield from d.settle()
        assert (yield d.dut.warp_memory) == 0
        assert (yield d.dut.warp_lsq_full) == 0

    events = run_scenario(stimulus)
    assert events['iresp'][1] is not None
    assert events['iresp'][2] is not None
    assert events['iresp'][3] is not None


@pytest.mark.parametrize('entries', [1, 2])
def test_writeback_entry_tag(entries):
    def stimulus(d):
        wid = 3
        for slot in range(entries):
            fields = load_fields(slot + 1)
            if slot == 0:
                fields.append(('dst_rtype', RegisterType.FLT))
            assert (yield from d.try_drive(fields, wid, 0x1000 * (slot + 1)))
            assert d.events['tag'][slot + 1] == wid * entries + slot
        yield from d.settle()
        assert (yield d.dut.warp_lsq_full) == 1 << wid

        for slot in reversed(range(entries)):
            tag = wid * entries + slot
            yield from d.respond(tag)
            resp = d.dut.exec_fresp if slot == 0 else d.dut.exec_iresp
            for _ in range(10):
                if (yield resp.valid):
                    break
                yield from d.tick()
            assert (yield resp.valid)
            assert (yield resp.bits.wid) == wid
            assert (yield resp.bits.uop.lsq_wid) == tag
            yield from d.settle()
            assert (yield d.dut.warp_lsq_full) == 0
            assert (yield d.dut.warp_memory) == (1 << wid if slot else 0)

    run_scenario(stimulus, entries=entries)


def test_delayed_fp_store_data_preserves_order():
    def stimulus(d):
        ev = d.events
        assert (yield from d.try_drive(split_sta_fields(1), 0, 0x1000))
        assert (yield from d.try_drive(load_fields(2), 0, 0x1000))
        yield from d.settle()
        assert 2 in ev['alloc'] and 2 not in ev['req']

        assert (yield from d.drive_fp_std(0, 0x600D))
        yield from d.settle(10)
        assert 1 in ev['req']
        assert 2 not in ev['req'], 'load passed an older uncommitted FP store'

        yield from d.respond(ev['tag'][1])
        yield from d.settle()
        assert 2 in ev['req']
        yield from d.respond(ev['tag'][2], data=0x600D)

    events = run_scenario(stimulus)
    assert events['iresp_data'][2, 0] == 0x600D


def test_partial_lane_backpressure_does_not_repeat_store():
    def stimulus(d):
        yield d.dut.dcache_req[1].ready.eq(0)
        assert (yield from d.try_drive(store_fields(1), 0, 0x1000, data=42))
        yield from d.settle(3)
        yield d.dut.dcache_req[1].ready.eq(1)
        yield from d.settle()
        assert [d.events['lanes'][1, t] for t in range(4)] == [1] * 4
        yield from d.respond(d.events['tag'][1])

    run_scenario(stimulus)
