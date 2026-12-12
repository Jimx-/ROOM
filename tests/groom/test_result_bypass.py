"""Directed tests for the groom result-time bypass.

Two coupled mechanisms:

* result-time (early) scoreboard wakeup for deterministic-latency
  producers -- integer ALU/JMP/CSR at their exec-request fire and the
  FMA family at FPUUnit stage ``num_stages - 2``, both one cycle before
  the writeback bus beat;
* writeback-bus forwarding into the register read, so a dependent
  released by the early wakeup can read the producer's value during the
  beat cycle, before the regfile write lands.

The integer harness mirrors ``groom/core.py`` (dispatcher, scoreboard,
regfile, register read, ALU exec unit, writeback arbitration) without
fetch, LSU or real CSRs; a fake ``csr_port.r_data`` reproduces the write
port's CSR read-data select.  The FP harness pairs the dispatcher with a
standalone ``FPPipeline``.

"""

import pytest
from amaranth import *
from amaranth.sim import Settle, Simulator

from room.consts import (CSRCommand, FUType, IssueQueueType, RegisterType,
                         UOpCode)
from room.types import HasCoreParams, MicroOp
from room.utils import Arbiter

from groom.dispatch import Dispatcher
from groom.ex_stage import ALUExecUnit
from groom.fp_pipeline import FPPipeline
from groom.fu import ExecResp, FPUUnit
from groom.id_stage import DecodeUnit
from groom.issue import Scoreboard
from groom.regfile import RegisterFile, RegisterRead

from roomsoc.interconnect.stream import Valid

TEST_PARAMS = {
    'is_groom': True,
    'xlen': 32,
    'flen': 32,
    'use_fpu': True,
    'vaddr_bits': 32,
    'io_regions': {},
    'fma_latency': 4,
    'n_cores': 1,
    'n_warps': 4,
    'n_threads': 4,
    'n_barriers': 4,
    'use_raster': False,
    'issue_params': {
        'queue_depth': 4,
    },
}

F32_2 = 0x40000000  # 2.0
F32_3 = 0x40400000  # 3.0
F32_6 = 0x40C00000  # 6.0
F32_8 = 0x41000000  # 8.0

CSR_DATA = [0x100 + 0x10 * t for t in range(4)]


def test_decode_integer_bypassable():
    dut = DecodeUnit(TEST_PARAMS.copy())
    sim = Simulator(dut)

    def process():
        for inst, expected in [
                (0x00100093, 1),  # addi
                (0x000010b7, 1),  # lui
                (0x000000ef, 1),  # jal
                (0xc00020f3, 1),  # csrrs
                (0x00002083, 0),  # lw
                (0x022080b3, 0),  # mul
                (0x0000006b, 0),  # GPU control
        ]:
            yield dut.in_uop.inst.eq(inst)
            yield Settle()
            assert (yield dut.out_uop.bypassable) == expected, hex(inst)

    sim.add_process(process)
    sim.run()


#
# Integer dispatch-to-writeback path (mirrors groom/core.py).
#


class IntBypassPath(HasCoreParams, Elaboratable):

    def __init__(self, params):
        super().__init__(params)

        self.dec_valid = Signal()
        self.dec_wid = Signal(range(self.n_warps))
        self.dec_uop = MicroOp(params)
        self.dec_ready = Signal()

        # Stands in for csr_port.r_data in the writeback data select.
        self.csr_r_data = Signal(self.n_threads * self.xlen)

        # Observation points.
        self.dis_fire = Signal()
        self.dis_uop_id = Signal(MicroOp.ID_WIDTH)
        self.exec_fire = Signal()
        self.exec_uop_id = Signal(MicroOp.ID_WIDTH)
        self.early_wakeup_valid = Signal()
        self.early_wakeup_ldst = Signal(5)
        self.wb_valid = Signal()
        self.wb_uop_id = Signal(MicroOp.ID_WIDTH)
        self.wb_ldst = Signal(5)
        self.wb_data = [Signal(self.xlen) for _ in range(self.n_threads)]

    def elaborate(self, platform):
        m = Module()

        dispatcher = m.submodules.dispatcher = Dispatcher(self.params)
        scoreboard = m.submodules.scoreboard = Scoreboard(is_float=False,
                                                          params=self.params)

        m.d.comb += [
            dispatcher.dec_valid.eq(self.dec_valid),
            dispatcher.dec_wid.eq(self.dec_wid),
            dispatcher.dec_uop.eq(self.dec_uop),
            self.dec_ready.eq(dispatcher.dec_ready),
            dispatcher.lsu_occupied.eq(0),
            scoreboard.dis_uop.eq(dispatcher.dis_uop),
            scoreboard.dis_wid.eq(dispatcher.dis_wid),
            scoreboard.sb_uop.eq(dispatcher.sb_uop),
            scoreboard.sb_wid.eq(dispatcher.sb_wid),
            dispatcher.head_ready.eq(scoreboard.head_ready),
        ]
        for i in range(self.n_warps):
            m.d.comb += scoreboard.head_uops[i].eq(dispatcher.head_uops[i])

        iregfile = m.submodules.iregfile = RegisterFile(
            rports=self.n_threads * 2,
            wports=self.n_threads,
            num_regs=32 * self.n_warps,
            data_width=self.xlen)

        iregread = m.submodules.iregread = RegisterRead(
            num_rports=self.n_threads * 2,
            rports_array=[2] * self.n_threads,
            reg_width=self.xlen,
            params=self.params)

        for irr_rp, rp in zip(iregread.read_ports, iregfile.read_ports):
            m.d.comb += irr_rp.connect(rp)

        dis_is_int = (dispatcher.dis_uop.iq_type &
                      (IssueQueueType.INT | IssueQueueType.MEM)) != 0

        m.d.comb += [
            iregread.dis_valid.eq(dispatcher.dis_valid & dis_is_int
                                  & scoreboard.dis_ready),
            iregread.dis_uop.eq(dispatcher.dis_uop),
            iregread.dis_wid.eq(dispatcher.dis_wid),
            scoreboard.dis_valid.eq(
                dispatcher.dis_valid
                & (~dis_is_int | iregread.dis_ready)),
            dispatcher.dis_ready.eq(
                scoreboard.dis_ready & (~dis_is_int | iregread.dis_ready)),
        ]

        exec_unit = m.submodules.exec_unit = ALUExecUnit(
            self.params, has_ifpu=False, has_raster=False)
        m.d.comb += [
            iregread.exec_req.connect(exec_unit.req),
            exec_unit.lsu_req.ready.eq(1),
        ]

        wb_arb = m.submodules.wb_arb = Arbiter(2, ExecResp, self.xlen,
                                               self.params)
        wb_req = Valid(ExecResp, self.xlen, self.params)
        m.d.comb += [
            wb_arb.inp[0].bits.eq(exec_unit.iresp.bits),
            wb_arb.inp[0].valid.eq(exec_unit.iresp.valid),
            wb_arb.inp[1].valid.eq(0),
            wb_req.eq(wb_arb.out),
            wb_arb.out.ready.eq(1),
            scoreboard.wakeup.valid.eq(
                wb_req.valid & wb_req.bits.uop.rf_wen()
                & (wb_req.bits.uop.dst_rtype == RegisterType.FIX)),
            scoreboard.wakeup.bits.wid.eq(wb_req.bits.wid),
            scoreboard.wakeup.bits.ldst.eq(wb_req.bits.uop.ldst),
        ]

        # The writeback data select, shared by the regfile write port and
        # the register-read bypass.
        wb_data = [
            Mux(wb_req.bits.uop.csr_cmd != CSRCommand.X,
                self.csr_r_data[i * self.xlen:(i + 1) * self.xlen],
                wb_req.bits.data[i]) for i in range(self.n_threads)
        ]

        for i, wp in enumerate(iregfile.write_ports):
            m.d.comb += [
                wp.valid.eq(wb_req.valid & wb_req.bits.uop.rf_wen()
                            & (wb_req.bits.uop.dst_rtype == RegisterType.FIX)
                            & wb_req.bits.uop.tmask[i]),
                wp.bits.addr.eq(Cat(wb_req.bits.uop.ldst, wb_req.bits.wid)),
                wp.bits.data.eq(wb_data[i]),
            ]

        m.d.comb += [
            scoreboard.early_wakeup.valid.eq(
                exec_unit.req.fire & exec_unit.req.bits.uop.bypassable
                & exec_unit.req.bits.uop.rf_wen()
                & (exec_unit.req.bits.uop.dst_rtype
                   == RegisterType.FIX)),
            scoreboard.early_wakeup.bits.wid.eq(
                exec_unit.req.bits.wid),
            scoreboard.early_wakeup.bits.ldst.eq(
                exec_unit.req.bits.uop.ldst),
            iregread.bypass.valid.eq(
                wb_req.valid & wb_req.bits.uop.rf_wen()),
            iregread.bypass.bits.eq(wb_req.bits),
        ]
        for i in range(self.n_threads):
            m.d.comb += iregread.bypass.bits.data[i].eq(wb_data[i])

        m.d.comb += [
            self.dis_fire.eq(dispatcher.dis_valid & dispatcher.dis_ready),
            self.dis_uop_id.eq(dispatcher.dis_uop.uop_id),
            self.exec_fire.eq(exec_unit.req.fire),
            self.exec_uop_id.eq(exec_unit.req.bits.uop.uop_id),
            self.wb_valid.eq(wb_req.valid),
            self.wb_uop_id.eq(wb_req.bits.uop.uop_id),
            self.wb_ldst.eq(wb_req.bits.uop.ldst),
        ]
        for i in range(self.n_threads):
            m.d.comb += self.wb_data[i].eq(wb_data[i])

        m.d.comb += [
            self.early_wakeup_valid.eq(scoreboard.early_wakeup.valid),
            self.early_wakeup_ldst.eq(
                scoreboard.early_wakeup.bits.ldst),
        ]

        return m


def int_fields(uop_id,
               dst=0,
               rs1=0,
               imm=0,
               tmask=0b1111,
               opcode=UOpCode.ADDI,
               fu_type=FUType.ALU,
               csr_cmd=CSRCommand.X):
    return [
        ('valid', 1),
        ('uop_id', uop_id),
        ('opcode', opcode),
        ('iq_type', IssueQueueType.INT),
        ('fu_type', fu_type),
        ('bypassable', 1),
        ('tmask', tmask),
        ('ldst', dst),
        ('ldst_valid', int(dst != 0)),
        ('dst_rtype', RegisterType.FIX if dst else RegisterType.X),
        ('lrs1', rs1),
        ('lrs1_rtype', RegisterType.FIX if rs1 else RegisterType.X),
        ('lrs2', 0),
        ('lrs2_rtype', RegisterType.X),
        ('lrs3', 0),
        ('lrs3_rtype', RegisterType.X),
        ('csr_addr', 0),
        ('csr_cmd', csr_cmd),
        ('imm_packed', (imm & 0xFFF) << 8),
    ]


def run_int_path(script, drain=16):
    dut = IntBypassPath(TEST_PARAMS.copy())
    sim = Simulator(dut)
    sim.add_clock(1e-6)

    events = []
    state = {'cycle': 0}

    def tick():
        cycle = state['cycle']
        if (yield dut.dis_fire):
            events.append((cycle, 'dis', (yield dut.dis_uop_id)))
        if (yield dut.exec_fire):
            events.append((cycle, 'exec', (yield dut.exec_uop_id)))
        if (yield dut.early_wakeup_valid):
            events.append((cycle, 'early', (yield dut.early_wakeup_ldst)))
        if (yield dut.wb_valid):
            data = []
            for t in range(4):
                data.append((yield dut.wb_data[t]))
            events.append(
                (cycle, 'wb', (yield dut.wb_uop_id), (yield dut.wb_ldst),
                 data))
        yield
        state['cycle'] += 1

    def send(fields, wid=0):
        for field, value in fields:
            yield getattr(dut.dec_uop, field).eq(value)
        yield dut.dec_wid.eq(wid)
        yield dut.dec_valid.eq(1)
        yield from tick()
        yield dut.dec_valid.eq(0)

    def process():
        csr = 0
        for t in reversed(range(4)):
            csr = (csr << 32) | CSR_DATA[t]
        yield dut.csr_r_data.eq(csr)
        yield dut.dec_valid.eq(0)
        for _ in range(2):
            yield from tick()
        yield from script(tick, send)
        for _ in range(drain):
            yield from tick()

    sim.add_sync_process(process)
    sim.run()
    return events


def cycles(events, kind, uop_id):
    return [e[0] for e in events if e[1] == kind and e[2] == uop_id]


def wb_of(events, uop_id):
    for e in events:
        if e[1] == 'wb' and e[2] == uop_id:
            return e
    return None


#
# Integer end-to-end scenarios.
#


def test_int_raw_dependent_dispatches_at_producer_beat():
    """A dependent decoded at producer_decode + 2 is released by the early
    wakeup and dispatches in the producer's beat cycle, reading the value
    off the writeback bus (the regfile write lands only at the end of
    that cycle)."""

    def script(tick, send):
        yield from send(int_fields(1, dst=5, imm=42))
        yield from tick()
        yield from send(int_fields(2, dst=6, rs1=5))

    events = run_int_path(script)

    # Producer: dispatch 4, exec request 5, beat 6 with 42.
    assert cycles(events, 'dis', 1) == [4]
    assert cycles(events, 'exec', 1) == [5]
    p_beat = wb_of(events, 1)
    assert p_beat[0] == 6 and p_beat[3] == 5
    assert p_beat[4] == [42] * 4

    dep = wb_of(events, 2)
    assert dep[4] == [42] * 4

    # Early wake fires with the exec request, one cycle before the
    # beat; the dependent dispatches in the beat cycle.
    assert cycles(events, 'early', 5) == [5]
    assert cycles(events, 'dis', 2) == [6]
    assert cycles(events, 'exec', 2) == [7]
    assert dep[0] == 8


def test_int_adjacent_dependent_reads_regfile():
    """A dependent decoded one cycle after the producer is granted before
    the early wake, so it re-arbitrates through the readiness hint and
    dispatches one cycle after the beat, reading the freshly written
    regfile (no bypass hit)."""

    def script(tick, send):
        yield from send(int_fields(1, dst=5, imm=42))
        yield from send(int_fields(2, dst=6, rs1=5))

    events = run_int_path(script)

    p_beat = wb_of(events, 1)
    assert p_beat[0] == 6 and p_beat[4] == [42] * 4

    dep = wb_of(events, 2)
    assert dep[4] == [42] * 4

    assert cycles(events, 'dis', 2) == [7]
    assert dep[0] == 9


def test_waw_dispatch_set_wins_over_wakeup_clear():
    """A same-warp writer dispatched in the producer's beat cycle collides
    with the producer's writeback wakeup: the dispatch set must win or
    the scoreboard forgets the in-flight destination. The reader behind
    it must then wait for the writer's own wakeup; with the latent
    clear-wins order it would leap one cycle after the producer's wakeup
    and read the producer's value."""

    def script(tick, send):
        # P: x5 = 11 at cycle 2.
        yield from send(int_fields(1, dst=5, imm=11))
        yield from tick()
        # W: x5 = 22, decoded so it dispatches in P's beat cycle.
        yield from send(int_fields(2, dst=5, imm=22))
        # R: x7 = x5 + 0, decoded before W's early wakeup.
        yield from send(int_fields(3, dst=7, rs1=5))

    events = run_int_path(script)

    p_beat = wb_of(events, 1)
    assert p_beat[0] == 6 and p_beat[4] == [11] * 4

    w_beat = wb_of(events, 2)
    assert w_beat[4] == [22] * 4

    r_beat = wb_of(events, 3)
    # The reader must observe the writer's value, never the producer's.
    assert r_beat[4] == [22] * 4

    # W dispatches exactly in P's beat cycle (the same-cycle WAW
    # window) and R follows at W's beat + 1.
    assert cycles(events, 'dis', 2) == [6]
    assert w_beat[0] == 8
    assert cycles(events, 'dis', 3) == [9]
    assert r_beat[0] == 11
    # With the lost set the reader would dispatch at cycle 7, one
    # cycle after P's wakeup, and read 11.
    assert 7 not in cycles(events, 'dis', 3)


def test_tmask_gates_bypass_lanes():
    """The bypass honours the producer's per-thread tmask exactly like
    the regfile write port: masked lanes read the old regfile value."""

    def script(tick, send):
        yield from send(int_fields(1, dst=5, imm=42, tmask=0b0101))
        yield from tick()
        yield from send(int_fields(2, dst=6, rs1=5))

    events = run_int_path(script)

    dep = wb_of(events, 2)
    assert dep[4] == [42, 0, 42, 0]

    assert cycles(events, 'dis', 2) == [6]


def test_bypass_forwards_csr_read_data():
    """A CSR-writing producer's register result is the CSR read data (the
    write port's select); the bypass must forward exactly the same data,
    not the ALU's computed result."""

    def script(tick, send):
        yield from send(
            int_fields(1,
                       dst=5,
                       opcode=UOpCode.CSRRW,
                       fu_type=FUType.CSR,
                       csr_cmd=CSRCommand.W))
        yield from tick()
        # D1 reads x5 at the earliest possible cycle.
        yield from send(int_fields(2, dst=6, rs1=5))
        for _ in range(3):
            yield from tick()
        # D2 reads x5 well after the writeback (regfile).
        yield from send(int_fields(3, dst=8, rs1=5))

    events = run_int_path(script)

    assert wb_of(events, 1)[4] == CSR_DATA

    d1 = wb_of(events, 2)
    assert d1[4] == CSR_DATA
    d2 = wb_of(events, 3)
    assert d2[4] == CSR_DATA

    # The early wake covers the CSR fu_type, and D1's dispatch in the
    # beat cycle can only see the CSR data through the bypass.
    assert cycles(events, 'early', 5) == [5]
    assert cycles(events, 'dis', 2) == [6]
    assert cycles(events, 'dis', 3) == [10]


#
# Scoreboard unit behaviour.
#


def apply_fields(uop, fields):
    for field, value in fields:
        yield getattr(uop, field).eq(value)


def run_scoreboard_release(port_name):
    """Writer dispatches in cycle 3 and sets x5; a reader takes over the
    dispatch port from cycle 4 and is blocked. The given wakeup port is
    pulsed during cycle 6; both ports must release the reader in cycle 8
    (one cycle for the busy clear, one for the registered validation)."""

    dut = Scoreboard(is_float=False, params=TEST_PARAMS.copy())
    sim = Simulator(dut)
    sim.add_clock(1e-6)

    events = []
    state = {'cycle': 0}

    def tick():
        cycle = state['cycle']
        if (yield dut.dis_valid) & (yield dut.dis_ready):
            events.append((cycle, 'dis', (yield dut.dis_uop.uop_id)))
        yield
        state['cycle'] += 1

    def process():
        for i in range(dut.n_warps):
            yield from apply_fields(dut.head_uops[i], int_fields(0))

        for _ in range(2):
            yield from tick()

        # Lookahead tracks the reader (x5 source, x6 destination) for the
        # whole test; matching the dispatchee's destination is what keeps
        # it from refiring once released (no back-pressure here).
        yield from apply_fields(dut.sb_uop, int_fields(9, dst=6, rs1=5))
        yield dut.sb_wid.eq(0)

        # Writer presented in cycle 2, fires in cycle 3, sets x5.
        yield from apply_fields(dut.dis_uop, int_fields(1, dst=5))
        yield dut.dis_wid.eq(0)
        yield dut.dis_valid.eq(1)
        yield from tick()

        # Dispatchee becomes the reader from cycle 4 on; blocked by the
        # busy bit set in cycle 3. The reader's own destination keeps it
        # from refiring once released (the unit test has no back-pressure).
        yield from apply_fields(dut.dis_uop, int_fields(2, dst=6, rs1=5))
        for _ in range(3):
            yield from tick()

        # Wake pulse presented during cycle 6.
        port = getattr(dut, port_name)
        yield port.valid.eq(1)
        yield port.bits.wid.eq(0)
        yield port.bits.ldst.eq(5)
        yield from tick()
        yield port.valid.eq(0)
        for _ in range(6):
            yield from tick()

    sim.add_sync_process(process)
    sim.run()
    return events


@pytest.mark.parametrize('port', ['wakeup', 'early_wakeup'])
def test_scoreboard_wakeup_release_timing(port):
    events = run_scoreboard_release(port)
    assert cycles(events, 'dis', 1) == [3]
    assert cycles(events, 'dis', 2) == [8]


def test_scoreboard_same_cycle_set_vs_clear():
    """Dispatch wins a simultaneous wakeup until the new writer completes."""
    dut = Scoreboard(is_float=False, params=TEST_PARAMS.copy())
    sim = Simulator(dut)
    sim.add_clock(1e-6)

    events = []
    state = {'cycle': 0}

    def tick():
        cycle = state['cycle']
        if (yield dut.dis_valid) & (yield dut.dis_ready):
            events.append((cycle, 'dis', (yield dut.dis_uop.uop_id)))
        yield
        state['cycle'] += 1

    def process():
        for i in range(dut.n_warps):
            yield from apply_fields(dut.head_uops[i], int_fields(0))

        for _ in range(2):
            yield from tick()

        # Lookahead tracks the reader (x5 source, x6 destination) for the
        # whole test; matching the dispatchee's destination is what keeps
        # it from refiring once released (no back-pressure here).
        yield from apply_fields(dut.sb_uop, int_fields(9, dst=6, rs1=5))
        yield dut.sb_wid.eq(0)

        # Writer and bus wakeup presented together during cycle 2: both
        # land in the writer's fire cycle 3 (the same-cycle WAW window).
        yield from apply_fields(dut.dis_uop, int_fields(1, dst=5))
        yield dut.dis_wid.eq(0)
        yield dut.dis_valid.eq(1)
        yield dut.wakeup.valid.eq(1)
        yield dut.wakeup.bits.wid.eq(0)
        yield dut.wakeup.bits.ldst.eq(5)
        yield from tick()
        yield dut.wakeup.valid.eq(0)

        # The reader takes over the dispatch port from cycle 4. Its own
        # destination keeps it from refiring once released.
        yield from apply_fields(dut.dis_uop, int_fields(2, dst=6, rs1=5))
        yield from tick()
        yield from tick()

        # The writer's own (early) wake presented during cycle 5.
        yield dut.early_wakeup.valid.eq(1)
        yield dut.early_wakeup.bits.wid.eq(0)
        yield dut.early_wakeup.bits.ldst.eq(5)
        yield from tick()
        yield dut.early_wakeup.valid.eq(0)

        for _ in range(6):
            yield from tick()

    sim.add_sync_process(process)
    sim.run()

    assert cycles(events, 'dis', 1) == [3]

    # Set won: the reader stays blocked through the collision and is
    # released only by the later wake, presented during cycle 5.
    assert cycles(events, 'dis', 2) == [7]


#
# FPUUnit result-time wakeup.
#


def run_fpu_unit():
    params = TEST_PARAMS.copy()
    dut = FPUUnit(32, params)
    sim = Simulator(dut)
    sim.add_clock(1e-6)

    events = []
    state = {'cycle': 0}

    def tick():
        cycle = state['cycle']
        if (yield dut.req.valid) & (yield dut.req.ready):
            events.append((cycle, 'req', (yield dut.req.bits.uop.uop_id)))
        if (yield dut.early_wakeup.valid):
            events.append(
                (cycle, 'early', (yield dut.early_wakeup.bits.ldst)))
        if (yield dut.resp.valid) & (yield dut.resp.ready):
            events.append((cycle, 'resp', (yield dut.resp.bits.uop.uop_id)))
        yield
        state['cycle'] += 1

    def send(fields):
        yield from apply_fields(dut.req.bits.uop, fields)
        yield dut.req.bits.wid.eq(0)
        yield dut.req.valid.eq(1)
        yield from tick()
        yield dut.req.valid.eq(0)

    def fpu_fields(uop_id, dst, fu_type, opcode):
        return [
            ('valid', 1),
            ('uop_id', uop_id),
            ('opcode', opcode),
            ('fu_type', fu_type),
            ('fp_valid', 1),
            ('tmask', 0b1111),
            ('ldst', dst),
            ('ldst_valid', 1),
            ('dst_rtype',
             RegisterType.FLT if fu_type == FUType.FPU else RegisterType.FIX),
            ('lrs1', 1),
            ('lrs1_rtype', RegisterType.FLT),
            ('lrs2', 2),
            ('lrs2_rtype', RegisterType.FLT),
            ('lrs3', 0),
            ('lrs3_rtype', RegisterType.X),
            ('fp_in_tag', 0),
            ('fp_out_tag', 0),
        ]

    def process():
        yield dut.resp.ready.eq(1)
        yield dut.frm.eq(0)
        yield dut.req.valid.eq(0)
        for _ in range(2):
            yield from tick()

        # FMA-family producer: req fires in cycle 3, early wake one cycle
        # before its beat.
        yield from send(fpu_fields(1, 7, FUType.FPU, UOpCode.FMUL_S))
        yield from tick()
        # F2I producer rides the same pipeline but must not early-wake.
        yield from send(fpu_fields(2, 9, FUType.F2I, UOpCode.FCVT_X_S))
        for _ in range(12):
            yield from tick()

    sim.add_sync_process(process)
    sim.run()
    return events


def test_fpu_unit_early_wakeup_timing():
    events = run_fpu_unit()

    assert cycles(events, 'req', 1) == [3]
    assert cycles(events, 'resp', 1) == [7]
    assert cycles(events, 'req', 2) == [5]
    assert cycles(events, 'resp', 2) == [9]

    # The FMA announces its result from stage num_stages - 2: three
    # cycles after the request fire, one before the beat.
    assert cycles(events, 'early', 7) == [6]
    # The F2I uop never wakes.
    assert cycles(events, 'early', 9) == []
    assert [e for e in events if e[1] == 'early'] == [(6, 'early', 7)]


#
# FP end-to-end: dispatcher + FPPipeline.
#


class FPBypassPath(HasCoreParams, Elaboratable):

    def __init__(self, params):
        super().__init__(params)

        self.dec_valid = Signal()
        self.dec_wid = Signal(range(self.n_warps))
        self.dec_uop = MicroOp(params)
        self.dec_ready = Signal()

        self.fp = FPPipeline(params, sim_debug=True)

        self.dis_fire = Signal()
        self.dis_uop_id = Signal(MicroOp.ID_WIDTH)

    def elaborate(self, platform):
        m = Module()

        dispatcher = m.submodules.dispatcher = Dispatcher(self.params)
        m.submodules.fp_pipeline = self.fp

        m.d.comb += [
            dispatcher.dec_valid.eq(self.dec_valid),
            dispatcher.dec_wid.eq(self.dec_wid),
            dispatcher.dec_uop.eq(self.dec_uop),
            self.dec_ready.eq(dispatcher.dec_ready),
            dispatcher.lsu_occupied.eq(0),
            self.fp.dis_valid.eq(dispatcher.dis_valid),
            self.fp.dis_uop.eq(dispatcher.dis_uop),
            self.fp.dis_wid.eq(dispatcher.dis_wid),
            self.fp.sb_uop.eq(dispatcher.sb_uop),
            self.fp.sb_wid.eq(dispatcher.sb_wid),
            self.fp.int_dis_ready.eq(1),
            self.fp.int_sb_ready.eq(1),
            self.fp.mem_wb_port.valid.eq(0),
            self.fp.to_int.ready.eq(1),
            self.fp.to_lsu.ready.eq(1),
            dispatcher.head_ready.eq(self.fp.head_ready),
            dispatcher.dis_ready.eq(self.fp.sb_ready & self.fp.dis_ready),
        ]
        for i in range(self.n_warps):
            m.d.comb += self.fp.head_uops[i].eq(dispatcher.head_uops[i])

        m.d.comb += [
            self.dis_fire.eq(dispatcher.dis_valid & dispatcher.dis_ready),
            self.dis_uop_id.eq(dispatcher.dis_uop.uop_id),
        ]

        return m


def fp_fields(uop_id, dst=0, rs1=0, rs2=0, opcode=UOpCode.FMUL_S):
    return [
        ('valid', 1),
        ('uop_id', uop_id),
        ('opcode', opcode),
        ('iq_type', IssueQueueType.FP),
        ('fu_type', FUType.FPU),
        ('fp_valid', 1),
        ('tmask', 0b1111),
        ('ldst', dst),
        ('ldst_valid', int(dst != 0)),
        ('dst_rtype', RegisterType.FLT if dst else RegisterType.X),
        ('lrs1', rs1),
        ('lrs1_rtype', RegisterType.FLT if rs1 else RegisterType.X),
        ('lrs2', rs2),
        ('lrs2_rtype', RegisterType.FLT if rs2 else RegisterType.X),
        ('lrs3', 0),
        ('lrs3_rtype', RegisterType.X),
        ('imm_packed', 0),
    ]


def test_fp_dependent_dispatches_at_producer_beat():
    """FMUL f5 = f1*f2, then a dependent FADD f6 = f5+f1 decoded at
    producer_decode + 5 so its passthrough grant lands exactly at the FPU
    early-wakeup cycle: it dispatches in the FMUL's beat cycle
    and reads f5 off the FP writeback bus (the fregfile write lands at
    the end of that cycle)."""

    params = TEST_PARAMS.copy()
    dut = FPBypassPath(params)
    sim = Simulator(dut)
    sim.add_clock(1e-6)

    events = []
    state = {'cycle': 0}

    def tick():
        cycle = state['cycle']
        if (yield dut.dis_fire):
            events.append((cycle, 'dis', (yield dut.dis_uop_id)))
        wb = dut.fp.wb_debug
        if (yield wb.valid):
            data = []
            for t in range(4):
                data.append((yield wb.bits.data[t]))
            events.append(
                (cycle, 'wb', (yield wb.bits.uop_id), (yield wb.bits.ldst),
                 data))
        yield
        state['cycle'] += 1

    def send(fields, wid=0):
        for field, value in fields:
            yield getattr(dut.dec_uop, field).eq(value)
        yield dut.dec_wid.eq(wid)
        yield dut.dec_valid.eq(1)
        yield from tick()
        yield dut.dec_valid.eq(0)

    def preload(uop_id, freg, bits):
        fi = dut.fp.from_int
        yield fi.bits.uop.uop_id.eq(uop_id)
        yield fi.bits.uop.ldst.eq(freg)
        yield fi.bits.uop.ldst_valid.eq(1)
        yield fi.bits.uop.dst_rtype.eq(RegisterType.FLT)
        yield fi.bits.uop.tmask.eq(0b1111)
        yield fi.bits.wid.eq(0)
        for t in range(4):
            yield fi.bits.data[t].eq(bits)
        yield fi.valid.eq(1)
        yield from tick()
        yield fi.valid.eq(0)

    def process():
        yield dut.dec_valid.eq(0)
        for _ in range(2):
            yield from tick()

        yield from preload(100, 1, F32_2)
        yield from preload(101, 2, F32_3)

        yield from send(fp_fields(1, dst=5, rs1=1, rs2=2))
        for _ in range(4):
            yield from tick()
        yield from send(
            fp_fields(2, dst=6, rs1=5, rs2=1, opcode=UOpCode.FADD_S))

        for _ in range(20):
            yield from tick()

    sim.add_sync_process(process)
    sim.run()

    # Preloads landed.
    assert wb_of(events, 100)[4] == [F32_2] * 4
    assert wb_of(events, 101)[4] == [F32_3] * 4

    # FMUL: dispatch 6, beat 11 with 6.0.
    assert cycles(events, 'dis', 1) == [6]
    mul = wb_of(events, 1)
    assert mul[0] == 11 and mul[4] == [F32_6] * 4

    add = wb_of(events, 2)
    assert add[4] == [F32_8] * 4

    assert cycles(events, 'dis', 2) == [11]
    assert add[0] == 16
