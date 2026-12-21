"""Tiled GEMV with independent HBM stripe sets and a shared DDR scale path,
through the core and, for a multi-SLR image, through the wrapper."""
import random

import pytest
from amaranth import Elaboratable, Module
from amaranth.sim import Passive, Simulator

from troom.abi import (
    REG_USEFUL_MACS,
    SG1_DUAL_FLAG,
    SG1_DUAL_ROWS,
    SG1_QUAD_FLAG,
    STATUS_DONE,
    STATUS_ERROR,
    STATUS_QUIESCENT,
    WrapperError,
    command_field_shapes,
    pack_buffer,
    sg1_dual_stride,
    sg1_quad_stride,
)
from troom.consts import Format, Opcode, Status
from troom.core import Core
from troom.platforms.v80 import v80_hbm_read_topology, v80_hbm_pseudo_channel
from troom.stream import pack_stream_q8_0
from troom.types import HasTRoomParams
from troom.wrapper import TroomWrapper
from tests.roomsoc.interconnect.axi_helpers import AXIResponder
from tests.troom.model import hbm_stripe_split
from tests.troom.test_stream import make_tile
from tests.troom.test_stream_core import (
    R_BASE, R_DRAM, SGM_DRAM, act_regions, check_stream_results, core_params,
    load_act_program, send_cmd, smatmul_program,
)
from tests.troom.test_wrapper import (
    CMD_BASE, COMP_BASE, collect_writes, launch, mmio_read, wrap_cmd,
)


def test_dual_split():
    assert sg1_dual_stride(1024, 1024) == SG1_DUAL_FLAG | 6
    assert sg1_dual_stride(322, 32) == SG1_DUAL_FLAG | 2
    with pytest.raises(ValueError):
        sg1_dual_stride(80, 64)


def test_quad_map():
    assert [v80_hbm_pseudo_channel(i) for i in range(32)] == [
        *range(0, 32, 2), *range(1, 32, 2)]
    with pytest.raises(ValueError):
        sg1_quad_stride(240, 64)


@pytest.mark.parametrize('tiles,rows,split', [
    (2, 173, 0),
    (2, 241, 0),
    (4, 297, 0),
    (4, 401, 0),
    # The multi-SLR image: the tiles from ``split`` on sit across the
    # boundary, every path of theirs registered (``troom.slr``). The
    # results, the ports' reads and the rejected command are the same.
    (2, 173, 1),
    (4, 297, 2),
    (4, 401, 2),
])
# Both arbiters of the core's memory port (Core.pl_arbiter): the per-burst
# lock, and the in-order grant, whose slave answers reads in AR order as
# AXIResponder does.
@pytest.mark.parametrize('pl_arbiter', ['lock', 'in-order'])
def test_tiled_hbm_core(tiles, rows, split, pl_arbiter):
    params = core_params(data_width=512, n_outputs=5, hbm_tiles=tiles,
                         sg_pay_fifo=128, sg_credits=128, n_tmem_banks=8,
                         slr_split=split, pl_arbiter=pl_arbiter)
    topology = v80_hbm_read_topology(params, n_ports=2 * tiles, stripe_bytes=1024)
    primary, secondary = topology.payload_regions
    m = Module()
    core = m.submodules.core = Core(params, read_topology=topology)
    k = 64
    fmt = Format.Q8_0
    tile = make_tile(random.Random(9), k, rows, fmt, n_outputs=5)
    payload, scales = pack_stream_q8_0(tile['wsegs'], k, rows, 5)
    stride = (sg1_quad_stride if tiles == 4 else sg1_dual_stride)(rows, k)
    split = (stride & 1023) * SG1_DUAL_ROWS * k
    image = bytearray(R_DRAM + 4096)
    image[SGM_DRAM:SGM_DRAM + len(scales)] = scales
    program = load_act_program(*act_regions(image, tile['act'], params))
    for cmd in program:
        if 'dram_addr' in cmd:
            cmd['dram_addr'] += primary.start
    cmd = smatmul_program(fmt, k, rows, p_base=secondary.start,
                          m_base=primary.start + SGM_DRAM)
    cmd[2].update(w_stride=stride, w_base=secondary.start)
    # A rejected peer must produce one failure and no speculative reads.
    bad = dict(cmd[2], seq=16, w_base=secondary.start + 1)
    # Commit ACT on a legacy single-tile command. All tiles must see
    # the same bank on the following command without another load.
    single = dict(cmd[2], seq=14, w_stride=0, rows=80, r_base=R_BASE + 1024)
    program += cmd[:2] + [single, dict(cmd[3], seq=15)]
    extra_rows = 80
    if tiles == 4:
        # An H2 descriptor on H4 must use only the first two readers.
        # Both have enough data for an 80-row prefix at these shapes.
        dual = dict(cmd[2], seq=18, w_stride=sg1_dual_stride(160, k),
                    rows=160, r_base=R_BASE + 1024)
        program += [dual, dict(cmd[3], seq=19)]
        extra_rows += 160
    # Reject unsupported and conflicting modes before accessing any port.
    invalid = SG1_QUAD_FLAG | (SG1_DUAL_FLAG if tiles == 4 else 0)
    program += [dict(cmd[2], seq=23, w_stride=invalid | 1),
                dict(cmd[3], seq=24)]
    program += [bad, dict(cmd[3], seq=17)] + cmd[2:]
    width = (rows * 4 + 63) // 64 * 64
    program += [
        dict(opcode=Opcode.STORE_2D, seq=20, evt=5,
             dram_addr=primary.start + R_DRAM, tmem_addr=R_BASE,
             row_bytes=width, rows=1, dram_stride=0, tmem_stride=0),
        dict(opcode=Opcode.WAIT, seq=21, evt=5),
        dict(opcode=Opcode.END, seq=22),
    ]

    def attach(bus, data, size, base, latency):
        init = [int.from_bytes(data[i:i + size], 'little')
                for i in range(0, len(data), size)]
        ram = AXIResponder(addr_width=32, data_width=size * 8, depth=len(init),
                           init=init, id_width=params['id_width'], base_addr=base,
                           read_latency=latency)
        m.submodules += ram
        m.d.comb += bus.connect(ram.bus)
        return ram

    ddr = attach(core.bus, image, 64, primary.start, 2)
    ports = []
    for index in range(tiles):
        end = (index + 1) * split if index < tiles - 1 else len(payload)
        chunk = payload[index * split:end]
        for lane, data in enumerate(hbm_stripe_split(chunk, 2, 1024)):
            bus = core.aux_buses[f'hbm{2 * index + lane}']
            ports.append(attach(bus, data, 32, secondary.start // 2, 2 + index * 7))

    def tx():
        for _ in range(4):
            yield
        for command in program:
            yield from send_cmd(core.cmd, **command)

    def rx():
        yield core.resp.ready.eq(1)
        seen = []
        returned = [0] * len(ports)
        for _ in range(2000):
            for i, ram in enumerate(ports):
                if (yield ram.bus.r.valid) and (yield ram.bus.r.ready):
                    returned[i] += 32
            if (yield ddr.w_monitor.valid):
                off = (yield ddr.w_monitor.bits.addr) - primary.start
                image[off:off + 64] = (yield ddr.w_monitor.bits.data).to_bytes(64, 'little')
            if (yield core.resp.fire):
                seq = yield core.resp.bits.seq
                seen.append(seq)
                assert (yield core.resp.bits.status) == (
                    Status.BAD_ALIGN if seq == 16 else
                    Status.BAD_SHAPE if seq == 23 else Status.OK), seen
            if (yield core.done):
                break
            yield
        assert seen == [c['seq'] for c in program]
        assert all(returned) and sum(returned) == len(payload) + extra_rows * k
        assert (yield core.memory_idle)
        assert (yield core.useful_macs) == (rows + extra_rows) * k
        check_stream_results(image, fmt, k, rows, tile['wsegs'], tile['act'], width)

    sim = Simulator(m)
    sim.add_clock(1e-6)
    sim.add_sync_process(tx)
    sim.add_sync_process(rx)
    sim.run()


class TileWrapperTop(Elaboratable):
    """A tiled wrapper with DDR and every HBM port on a responder memory.

    The image is the DDR at ``mem_base``: the command buffer, the
    completion log, the scales and the activation, with the results
    stored back into it. Each tile's two HBM ports hold their stripes of
    the payload, at the offsets the reader issues.
    """

    def __init__(self, params, topology, image, payload, *, tiles, split):
        hp = HasTRoomParams(params)
        primary, secondary = topology.payload_regions
        self.params = params
        self.mem_base = primary.start
        self.mmio_base = 0

        def words(data, size):
            return [int.from_bytes(data[i:i + size], 'little')
                    for i in range(0, len(data), size)]

        self.wrapper = TroomWrapper(params,
                                    mem_base=primary.start,
                                    mem_size=len(image),
                                    mmio_base=0,
                                    read_topology=topology)
        self.ram = AXIResponder(addr_width=hp.addr_width,
                                data_width=hp.data_width,
                                id_width=hp.id_width,
                                depth=len(image) // hp.beat_bytes,
                                init=words(image, hp.beat_bytes),
                                base_addr=primary.start)
        self.ports = []
        for index in range(tiles):
            end = (index + 1) * split if index < tiles - 1 else len(payload)
            chunk = payload[index * split:end]
            for lane, data in enumerate(hbm_stripe_split(chunk, 2, 1024)):
                self.ports.append(
                    AXIResponder(addr_width=hp.addr_width,
                                 data_width=256,
                                 id_width=hp.id_width,
                                 depth=len(data) // 32,
                                 init=words(data, 32),
                                 base_addr=secondary.start // 2,
                                 read_latency=2 + index * 7))

    def elaborate(self, platform):
        m = Module()
        m.submodules.wrapper = self.wrapper
        m.submodules.ram = self.ram
        m.d.comb += self.wrapper.bus.connect(self.ram.bus)
        for index, bus in enumerate(self.wrapper.aux_buses.values()):
            m.submodules[f'port{index}'] = self.ports[index]
            m.d.comb += bus.connect(self.ports[index].bus)
        return m


def test_slr_rejects_out_of_range_tiles():
    for tiles, split in ((1, 1), (2, 2), (4, 5), (4, -1)):
        with pytest.raises(ValueError):
            Core(core_params(data_width=512, n_outputs=5, hbm_tiles=tiles,
                             slr_split=split))


def test_pl_arbiter_parameter_and_the_bound_it_puts_on_the_port(troom_overrides):
    """The core's read arbiter is the lock unless asked otherwise, and what
    it lets the port keep outstanding is what the wrapper's recovery
    counter is sized from: the grant FIFO's depth with the grants in
    order, a stream reader's tag queue under the lock."""
    if 'pl_arbiter' in troom_overrides:
        core = Core(core_params(sg_credits=128, pl_arbiter='round-robin'))
        assert core.pl_arbiter == troom_overrides['pl_arbiter']
        expected = (core.grant_depth if core.pl_arbiter == 'in-order'
                    else core.sreader.tag_depth)
        assert core.read_burst_bound == expected
        return

    with pytest.raises(ValueError):
        Core(core_params(pl_arbiter='round-robin'))
    lock = Core(core_params(sg_credits=128))
    in_order = Core(core_params(sg_credits=128, pl_arbiter='in-order'))
    assert lock.pl_arbiter == 'lock'
    assert in_order.pl_arbiter == 'in-order'
    assert in_order.read_burst_bound == in_order.grant_depth
    assert lock.read_burst_bound == lock.sreader.tag_depth
    assert lock.read_burst_bound > 31, \
        'under the lock one reader can keep more than 31 bursts out: the '\
        'wrapper counter used to be 5 bits'


@pytest.mark.parametrize('tiles,rows,split', [(4, 297, 0), (4, 297, 2), (2, 173, 1)])
@pytest.mark.parametrize('pl_arbiter', ['lock', 'in-order'])
def test_tiled_hbm_wrapper_relaunch(tiles, rows, split, pl_arbiter):
    """Watchdog between two successful launches: the second goes past
    the wrapper's REARM, which resets every tile. With tiles across an
    SLR each holds its own copy of that reset and releases it a cycle
    after the rest of the core; both launches compute the same results,
    read the same stripes and retire every command. Under the in-order
    arbiter the same abort drains a port whose reads were granted per
    burst: the wrapper's outstanding counter must count them all.
    """
    params = core_params(data_width=512, n_outputs=5, hbm_tiles=tiles,
                         sg_pay_fifo=128, sg_credits=128, n_tmem_banks=8,
                         slr_split=split, pl_arbiter=pl_arbiter)
    topology = v80_hbm_read_topology(params, n_ports=2 * tiles,
                                    stripe_bytes=1024)
    primary, secondary = topology.payload_regions
    k = 64
    fmt = Format.Q8_0
    tile = make_tile(random.Random(9), k, rows, fmt, n_outputs=5)
    payload, scales = pack_stream_q8_0(tile['wsegs'], k, rows, 5)
    stride = (sg1_quad_stride if tiles == 4 else sg1_dual_stride)(rows, k)
    split_bytes = (stride & 1023) * SG1_DUAL_ROWS * k
    image = bytearray(R_DRAM + 4096)
    image[SGM_DRAM:SGM_DRAM + len(scales)] = scales
    program = load_act_program(*act_regions(image, tile['act'], params))
    for cmd in program:
        if 'dram_addr' in cmd:
            cmd['dram_addr'] += primary.start
    cmd = smatmul_program(fmt, k, rows, p_base=secondary.start,
                          m_base=primary.start + SGM_DRAM)
    cmd[2].update(w_stride=stride, w_base=secondary.start)
    width = (rows * 4 + 63) // 64 * 64
    program += cmd + [
        dict(opcode=Opcode.STORE_2D, seq=14, evt=5,
             dram_addr=primary.start + R_DRAM, tmem_addr=R_BASE,
             row_bytes=width, rows=1, dram_stride=0, tmem_stride=0),
        dict(opcode=Opcode.WAIT, seq=15, evt=5),
        dict(opcode=Opcode.END, seq=16),
    ]
    descriptors = [
        dict(wrap_cmd(c['opcode'], c['seq'], c.get('evt', 0)),
             **{k: v for k, v in c.items() if k not in ('opcode', 'seq', 'evt')})
        for c in program
    ]
    buffer = pack_buffer(descriptors, command_field_shapes(HasTRoomParams(params)))
    image[CMD_BASE:CMD_BASE + len(buffer)] = buffer
    top = TileWrapperTop(params, topology, bytes(image), payload,
                         tiles=tiles, split=split_bytes)

    # Measure the first CHK edge on a good launch so the watchdog
    # can withdraw the next offer there, independent of fetch latency.
    check_cycles = []

    def monitor():
        yield Passive()
        ctrl = top.wrapper.ctrl
        stream = top.wrapper.core.stream
        cycle = 0
        aborted = False
        while True:
            if (yield ctrl.start):
                cycle = 0
            if not check_cycles and (yield stream.checking):
                check_cycles.append(cycle)
            if (yield ctrl.abort):
                if not aborted:
                    aborted = True
                    assert cycle == check_cycles[0]
                    assert (yield stream.checking)
                assert not (yield stream.start_ok)
                assert cycle < check_cycles[0] + 200, 'watchdog drain stuck'
            cycle += 1
            yield

    def main():
        expected = [(c['seq'], int(Status.OK)) for c in program]
        for submit in (0x31, 0x32, 0x33):
            abort = submit == 0x32
            result = yield from launch(top,
                                       image,
                                       submit_id=submit,
                                       cmd_base=CMD_BASE,
                                       count=len(program),
                                       comp_base=COMP_BASE,
                                       capacity=2 * len(program),
                                       max_cycles=check_cycles[0] if abort else 0)
            if abort:
                assert result['code'] == WrapperError.WATCHDOG
                assert result['status'] & (1 << STATUS_ERROR)
                assert result['status'] & (1 << STATUS_QUIESCENT)
                continue
            assert result['status'] & (1 << STATUS_DONE)
            assert not result['status'] & (1 << STATUS_ERROR)
            assert result['code'] == WrapperError.NONE
            assert result['completed'] == len(program)
            assert result['records'] == expected
            assert (yield from mmio_read(top, REG_USEFUL_MACS)) == rows * k
            check_stream_results(image, fmt, k, rows, tile['wsegs'],
                                 tile['act'], width)

    sim = Simulator(top)
    sim.add_clock(1e-6)
    sim.add_sync_process(monitor)
    sim.add_sync_process(main)
    sim.add_sync_process(collect_writes(top, image))
    sim.run()
