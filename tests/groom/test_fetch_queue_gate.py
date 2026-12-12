"""Warp 0 fills its dispatch queue with dependent divisions while the
other three warps run independent additions. They must make progress
without waiting for warp 0 to drain.
"""

from amaranth.sim import Passive, Simulator

from room.types import HasCoreParams  # noqa: F401  (import order: room before groom)

from groom.if_stage import WarpScheduler

from tests.groom.encoding import addi, csrrs, gpu_tmc, gpu_wspawn, jal, nop
from tests.groom.sim import GroomCoreSim, run_core_sim

CORE_PARAMS = {
    'is_groom': True,
    'xlen': 32,
    'flen': 32,
    'use_fpu': False,
    'vaddr_bits': 32,
    'io_regions': {},
    'fma_latency': 4,
    'n_cores': 1,
    'n_warps': 4,
    'n_threads': 4,
    'n_barriers': 4,
    'use_raster': False,
    'use_async_copy': False,
    'issue_params': {
        'queue_depth': 4,
    },
    'icache_params': dict(n_sets=8, n_ways=2, block_bytes=64),
    'dcache_params': dict(n_sets=8,
                          n_ways=2,
                          block_bytes=64,
                          row_bits=64,
                          n_mshrs=2,
                          n_iomshrs=2,
                          sdq_size=4,
                          rpq_size=4,
                          n_banks=2),
    'smem_params': dict(base=0x20000, size=0x4000, n_banks=4),
}

LWID = 0xcc3
WORKER = 0x40
DIVS = 24           # dependent divisions on the stalling warp
ADDS = 160          # dependent additions on each of the other warps
MARK = 31           # every warp ends by writing its warp id here


def div(rd, rs1, rs2):
    return 0x02004033 | (rs2 << 20) | (rs1 << 15) | (rd << 7)


def branch(funct3, rs1, rs2, offset):
    imm = offset & 0x1fff
    return (((imm >> 12) & 1) << 31) | (((imm >> 5) & 0x3f) << 25) | \
        (rs2 << 20) | (rs1 << 15) | (funct3 << 12) | \
        (((imm >> 1) & 0xf) << 8) | (((imm >> 11) & 1) << 7) | 0x63


def bne(rs1, rs2, offset):
    return branch(1, rs1, rs2, offset)


slow = [addi(7, 0, 1001), addi(8, 0, 3)] + [div(7, 7, 8) for _ in range(DIVS)]
fast = [addi(9, 0, 0)] + [addi(9, 9, 1) for _ in range(ADDS)]
# bne at WORKER + 12 sends every warp but warp 0 past the division chain
# (two set-ups plus DIVS instructions).
to_fast = 4 * len(slow)
tail = [addi(MARK, 5, 0), gpu_tmc(0)]     # mark, then park

PROGRAM = [
    addi(10, 0, WORKER),
    addi(11, 0, 4),
    gpu_wspawn(10, 11),
    jal(0, WORKER - 12),          # the spawner runs the worker too
] + [nop()] * ((WORKER - 16) // 4) + [
    csrrs(5, LWID),
    bne(5, 0, to_fast),
] + slow + fast + tail


def run():
    tb = GroomCoreSim(CORE_PARAMS, PROGRAM)
    events, done = [], {}

    def script():
        for _ in range(6000):
            yield
            if len(done) == 4:          # every warp has written its mark
                break

    # the writeback stream, and the cycle in which each warp writes its mark
    def monitor():
        cycle = 0
        wb = tb.core.core_debug.wb_debug
        yield Passive()
        while True:
            if (yield wb.valid):
                wid, ldst = (yield wb.bits.wid), (yield wb.bits.ldst)
                data = []
                for t in range(tb.core.n_threads):
                    data.append((yield wb.bits.data[t]))
                events.append((wid, ldst, tuple(data)))
                if ldst == MARK:
                    done.setdefault(wid, cycle)
            yield
            cycle += 1

    run_core_sim(tb, script, monitor)
    return events, done


def test_full_queue_does_not_block_other_warps():
    events, done = run()
    assert len(done) == 4

    def lane0(events, wid, reg):
        # lane 0 of every writeback to the register: one lane per warp is
        # active (the spawner boots with lane 0 and the spawn gives lane 0
        # to each new warp), and the other lanes of the debug stream carry
        # whatever the unit produced for inactive lanes
        return [e[2][0] for e in events if e[0] == wid and e[1] == reg]

    # x7 = 1001 set up, then 1001 / 3 ** k for k = 1 .. DIVS
    divided = [333, 111, 37, 12, 4, 1] + [0] * (DIVS - 6)
    assert lane0(events, 0, 7) == [1001] + divided
    for wid in range(4):      # warp 0 falls through to the additions afterwards
        assert lane0(events, wid, 9) == list(range(ADDS + 1))
        assert lane0(events, wid, MARK) == [wid]
    assert max(done[wid] for wid in (1, 2, 3)) < done[0]


def test_scheduler_waits_for_dispatch_queue_room():
    dut = WarpScheduler(CORE_PARAMS)
    sim = Simulator(dut)
    sim.add_clock(1e-6)

    def process():
        # Only warp 0 is active at reset. Other queues have room.
        yield dut.ifetch_req.ready.eq(1)
        yield dut.warp_room.eq(0b1110)
        for _ in range(5):
            yield
            assert not (yield dut.ifetch_req.valid)
        yield dut.warp_room.eq(0b1111)
        yield
        yield
        assert (yield dut.ifetch_req.valid)
        assert (yield dut.ifetch_req.bits.wid) == 0

    sim.add_sync_process(process)
    sim.run()
