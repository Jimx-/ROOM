"""Registered LSU input timing, backpressure, and retry tests."""

import pytest

from tests.groom.test_lsq_k2 import (amo_fields, load_fields, run_scenario,
                                     split_sta_fields, store_fields)


def test_entry_buffer_delays_request_one_cycle_and_keeps_results():
    """The request leaves one cycle after the port fire; everything else
    about the co-resident-loads scenario is unchanged."""

    def stimulus(d):
        ev = d.events
        assert (yield from d.try_drive(load_fields(1), 0, 0x1000))
        assert ev['enqueue'][1] is not None, 'load A never entered the buffer'
        assert ev['req'][1] == ev['enqueue'][1] + 1, \
            'request did not issue one cycle after the port fire'

        assert (yield from d.try_drive(load_fields(2), 0, 0x2000))
        assert ev['req'][2] == ev['enqueue'][2] + 1
        assert ev['tag'][1] != ev['tag'][2], 'loads shared one entry'

        assert (yield d.dut.warp_lsq_full[0]) == 1, 'both slots resident'

        yield from d.respond(ev['tag'][1], data=0x1100)
        yield from d.settle(2)
        assert (yield d.dut.warp_lsq_full[0]) == 0, 'one slot freed'
        yield from d.respond(ev['tag'][2], data=0x2200)
        yield from d.settle()
        assert (yield d.dut.warp_memory[0]) == 0, 'warp never drained'

    events = run_scenario(stimulus)
    for t in range(4):
        assert events['iresp_data'][(1, t)] == 0x1100 + t
        assert events['iresp_data'][(2, t)] == 0x2200 + t
        assert events['lanes'][(1, t)] == 1
        assert events['lanes'][(2, t)] == 1


def test_entry_buffer_sustains_back_to_back_requests():
    """Two beats offered on consecutive cycles flow through the buffer
    with no bubble: their requests issue on consecutive cycles."""

    def stimulus(d):
        ev = d.events
        for uop_id, addr in ((1, 0x1000), (2, 0x2000)):
            yield d.dut.exec_req.bits.uop.eq(0)
            for name, value in load_fields(uop_id):
                yield getattr(d.dut.exec_req.bits.uop, name).eq(value)
            yield d.dut.exec_req.bits.wid.eq(0)
            for t in range(d.n_threads):
                yield d.dut.exec_req.bits.addr[t].eq(addr)
                yield d.dut.exec_req.bits.data[t].eq(0)
            yield d.dut.exec_req.valid.eq(1)
            yield from d.step()
            assert (yield d.dut.exec_req.ready), \
                f'beat {uop_id} refused with buffer room'
            # beat fired: the payload may change under a held valid
        yield d.dut.exec_req.valid.eq(0)
        yield from d.settle()

        assert ev['req'][1] is not None and ev['req'][2] is not None
        assert ev['req'][2] - ev['req'][1] == 1, 'bubble between beats'

        yield from d.respond(ev['tag'][1], data=0x1100)
        yield from d.respond(ev['tag'][2], data=0x2200)
        yield from d.settle()
        assert (yield d.dut.warp_memory[0]) == 0

    events = run_scenario(stimulus)
    for t in range(4):
        assert events['iresp_data'][(1, t)] == 0x1100 + t
        assert events['iresp_data'][(2, t)] == 0x2200 + t
        assert events['lanes'][(1, t)] == 1
        assert events['lanes'][(2, t)] == 1


def test_entry_buffer_holds_third_load_until_slot_frees():
    """With both slots resident the port still accepts (the skid has
    room), but the third load neither allocates nor issues until a slot
    frees."""

    def stimulus(d):
        ev = d.events
        assert (yield from d.try_drive(load_fields(1), 0, 0x1000))
        assert (yield from d.try_drive(load_fields(2), 0, 0x2000))
        assert (yield d.dut.warp_lsq_full[0]) == 1

        assert (yield from d.try_drive(load_fields(3), 0, 0x3000)), \
            'port refused a beat while the skid had room'
        yield from d.settle(5)
        assert 3 not in ev['alloc']
        assert 3 not in ev['req'], 'third load issued with both slots full'
        assert (yield d.dut.warp_memory[0]) == 1, 'held request invisible'

        yield from d.respond(ev['tag'][1], data=0x4400)
        yield from d.settle()
        assert ev['req'][3] is not None, \
            'third load never issued after a slot freed'

        yield from d.respond(ev['tag'][2], data=0x5500)
        yield from d.respond(ev['tag'][3], data=0x6600)
        yield from d.settle()
        assert (yield d.dut.warp_memory[0]) == 0

    events = run_scenario(stimulus)
    for t in range(4):
        assert events['iresp_data'][(3, t)] == 0x6600 + t
        assert events['lanes'][(3, t)] == 1


def test_entry_buffer_warp_memory_covers_transit_and_retry():
    """warp_memory is asserted on the allocation edge itself (before the
    entry is valid) and through a filter-held retry, so the buffer's
    transit can never read as a drained warp."""

    def stimulus(d):
        ev = d.events
        assert (yield from d.try_drive(store_fields(1), 0, 0x1000,
                                       data=0xABCD))
        # try_drive landed one cycle after the port fire: this is the
        # buffer's deq fire, the allocation edge before the entry reads
        # valid.
        assert (yield d.dut.warp_memory[0]) == 1, \
            'transit cycle read as drained'

        # An overlapping same-warp load allocates behind the store and
        # only issues after it: its whole retry window must stay visible.
        assert (yield from d.try_drive(load_fields(2), 0, 0x1000))
        for _ in range(4):
            yield from d.tick()
            assert (yield d.dut.warp_memory[0]) == 1, \
                'retry window read as drained'
        assert 2 not in ev['req'], 'overlapping load issued early'

        yield from d.respond(ev['tag'][1])
        yield from d.settle()
        assert ev['req'][2] is not None, 'load B never issued after A'
        assert ev['req'][2] > ev['req'][1]

        yield from d.respond(ev['tag'][2], data=0x3300)
        yield from d.settle()
        assert (yield d.dut.warp_memory[0]) == 0

    events = run_scenario(stimulus)
    assert events['iresp'][2] is not None, 'load B never wrote back'


@pytest.mark.parametrize('entries', [1, 2])
def test_entry_buffer_pairs_held_fp_std_with_transiting_sta(entries):
    """A split-store address and its fp_std data offered on the same
    edge still pair up: the data port is backpressured while the address
    half is in transit and accepted on its allocation cycle."""

    def stimulus(d):
        ev = d.events
        yield d.dut.exec_req.bits.uop.eq(0)
        for name, value in split_sta_fields(1):
            yield getattr(d.dut.exec_req.bits.uop, name).eq(value)
        yield d.dut.exec_req.bits.wid.eq(0)
        for t in range(d.n_threads):
            yield d.dut.exec_req.bits.addr[t].eq(0x1000)
            yield d.dut.exec_req.bits.data[t].eq(0)
        yield d.dut.fp_std.bits.wid.eq(0)
        for t in range(d.n_threads):
            yield d.dut.fp_std.bits.data[t].eq(0x800D + t)
        yield d.dut.exec_req.valid.eq(1)
        yield d.dut.fp_std.valid.eq(1)
        yield from d.tick()

        # both drives are active: the STA fires into the buffer, but
        # nothing has allocated yet, so the data port must hold.
        assert (yield d.dut.exec_req.ready), 'STA refused with buffer room'
        assert not (yield d.dut.fp_std.ready), \
            'fp_std accepted before its STA allocated'

        # The port drive may clear (the beat is captured); fp_std holds
        # like the FP pipeline's level-based producer until the STA
        # allocates out of the buffer.
        yield d.dut.exec_req.valid.eq(0)
        for _ in range(4):
            if (yield d.dut.fp_std.ready):
                break
            yield from d.tick()
        assert (yield d.dut.fp_std.ready), 'fp_std never met its STA'
        yield d.dut.fp_std.valid.eq(0)
        yield from d.settle()

        assert ev['req'][1] is not None, 'completed store never issued'
        for t in range(4):
            assert ev['req_data'][(1, t)] == 0x800D + t

        yield from d.respond(ev['tag'][1])
        yield from d.settle()
        assert (yield d.dut.warp_memory[0]) == 0

    events = run_scenario(stimulus, entries=entries)
    assert 1 not in events['iresp'], 'stores must not write back'


def test_entry_buffer_amo_retries_until_warp_empties():
    """An AMO enters the buffer but cannot allocate while its warp is
    non-empty; it retries from the buffer and takes the fast path once
    the warp drains."""

    def stimulus(d):
        ev = d.events
        assert (yield from d.try_drive(load_fields(1), 0, 0x1000))
        assert ev['req'][1] is not None

        assert (yield from d.try_drive(amo_fields(2), 0, 0x1000, data=0xA5))
        yield from d.settle(4)
        assert 2 not in ev['req'], 'AMO allocated into a non-empty warp'
        assert (yield d.dut.warp_memory[0]) == 1, 'retry window invisible'

        yield from d.respond(ev['tag'][1], data=0xA100)
        yield from d.settle()
        assert ev['req'][2] is not None, 'AMO never admitted after the drain'

        yield from d.respond(ev['tag'][2])
        yield from d.settle()
        assert (yield d.dut.warp_memory[0]) == 0

    events = run_scenario(stimulus)
    assert 2 not in events['iresp'], 'AMO wrote back through the load path'


def test_entry_buffer_skid_slot_keeps_warp_memory_asserted():
    """A warp with zero resident LSQ entries whose request parks in the
    skid slot behind another warp's filter-stalled head must still keep
    warp_memory asserted on every cycle until it drains."""

    def stimulus(d):
        ev = d.events
        # Fill both LSQ slots of warp 1, then stall a third warp-1 load at
        # entry_buf.deq.
        assert (yield from d.try_drive(load_fields(1), 1, 0x1000))
        assert (yield from d.try_drive(load_fields(2), 1, 0x2000))
        assert (yield d.dut.warp_lsq_full[1]) == 1
        assert (yield from d.try_drive(load_fields(3), 1, 0x3000))
        assert 3 not in ev['req']

        # Warp 0 has zero resident LSQ entries; its load enters the skid
        # register while load 3 stays stalled at entry_buf.deq.
        assert (yield d.dut.warp_memory[0]) == 0
        assert (yield from d.try_drive(load_fields(4), 0, 0x4000))
        for _ in range(4):
            assert (yield d.dut.exec_req.ready) == 0, 'skid slot not full'
            assert (yield d.dut.warp_memory[0]) == 1, \
                'warp parked in skid slot read as drained'
            assert 4 not in ev['req'], 'skid load bypassed stalled head'
            yield from d.tick()

        # Freeing one slot of warp 1 unblocks load 3 and lets load 4 move
        # through deq and issue without warp_memory[0] ever glitching low.
        yield from d.respond(ev['tag'][1], data=0x1100)
        for _ in range(6):
            assert (yield d.dut.warp_memory[0]) == 1, \
                'warp_memory[0] glitched low during skid-to-LSQ handoff'
            yield from d.tick()
        assert ev['req'][3] is not None, 'load 3 never issued'
        assert ev['req'][4] is not None, 'load 4 never issued'

        yield from d.respond(ev['tag'][2], data=0x2200)
        yield from d.respond(ev['tag'][3], data=0x3300)
        yield from d.respond(ev['tag'][4], data=0x4400)
        yield from d.settle()
        assert (yield d.dut.warp_memory) == 0

    events = run_scenario(stimulus)
    for t in range(4):
        assert events['iresp_data'][(4, t)] == 0x4400 + t
        assert events['lanes'][(3, t)] == 1
        assert events['lanes'][(4, t)] == 1


def test_single_entry_full_only_at_allocation():
    def stimulus(d):
        req = d.dut.exec_req
        for name, value in load_fields(1):
            yield getattr(req.bits.uop, name).eq(value)
        yield req.bits.wid.eq(1)
        yield req.valid.eq(1)
        yield from d.step()
        assert (yield req.ready)
        assert (yield d.dut.warp_memory) == 0b10
        assert (yield d.dut.warp_lsq_full) == 0

        yield req.valid.eq(0)
        yield from d.step()
        assert (yield d.dut.warp_lsq_full) == 0b10
        yield from d.respond(d.events['tag'][1])
        yield from d.settle()
        assert (yield d.dut.warp_lsq_full) == 0

    run_scenario(stimulus, entries=1)
