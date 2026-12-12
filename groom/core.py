from amaranth import *
from amaranth import tracer
from amaranth.hdl.ast import ValueCastable

from groom.if_stage import IFStage, IFDebug
from groom.id_stage import DecodeStage, IDDebug
from groom.dispatch import Dispatcher
from groom.perf import CORE_EVENTS
from groom.issue import Scoreboard
from groom.regfile import RegisterFile, RegisterRead, WritebackDebug
from groom.ex_stage import ALUExecUnit, ExecDebug
from groom.fu import ExecResp
from groom.csr import CSRFile
from groom.lsu import LoadStoreUnit, LSUDebug, SharedMemoryDMACommit, SharedMemoryDMAReq
from groom.async_copy import AsyncCopyLaunch, AsyncCopyWait
from room.dcache import DCacheReq, DCacheResp
from groom.fp_pipeline import FPPipeline
from groom.raster import RasterRequest

from room.consts import *
from room.types import HasCoreParams
from room.utils import Arbiter

from roomsoc.interconnect import tilelink as tl
from roomsoc.interconnect.stream import Valid, Decoupled


class CoreDebug(HasCoreParams, ValueCastable):

    def __init__(self, params, name=None, src_loc_at=0):
        super().__init__(params)

        if name is None:
            name = tracer.get_var_name(depth=2 + src_loc_at, default=None)

        self.if_debug = Valid(IFDebug, params, name=f'{name}__if_debug')

        self.id_debug = Valid(IDDebug, params, name=f'{name}__id_debug')

        self.ex_debug = Valid(ExecDebug, params, name=f'{name}__ex_debug')
        if self.use_fpu:
            self.fp_ex_debug = Valid(ExecDebug,
                                     params,
                                     name=f'{name}__fp_ex_debug')

            self.fp_wb_debug = Valid(WritebackDebug,
                                     params,
                                     name=f'{name}__fp_wb_debug')

        self.mem_debug = Valid(LSUDebug, params, name=f'{name}__mem_debug')

        self.wb_debug = Valid(WritebackDebug, params, name=f'{name}__wb_debug')

    @ValueCastable.lowermethod
    def as_value(self):
        return Cat([
            self.if_debug, self.id_debug, self.ex_debug, self.mem_debug, self.
            wb_debug
        ] + [self.fp_ex_debug, self.fp_wb_debug] if self.use_fpu else [])

    def shape(self):
        return self.as_value().shape()

    def __len__(self):
        return len(Value.cast(self))

    def eq(self, rhs):
        return Value.cast(self).eq(Value.cast(rhs))


class Core(HasCoreParams, Elaboratable):

    def __init__(self,
                 params,
                 *,
                 ibus_source_width=8,
                 ibus_sink_width=4,
                 sim_debug=False):
        super().__init__(params)

        self.sim_debug = sim_debug
        if self.perf_counters:
            self.perf_events = Signal(len(CORE_EVENTS))

        self.reset_vector = Signal(32)
        self.busy = Signal()

        self.dcache_req = [
            Decoupled(DCacheReq, params, name=f'dcache_req{i}')
            for i in range(self.n_threads)
        ]

        self.dcache_resp = [
            Valid(DCacheResp, self.params, name=f'dcache_resp{i}')
            for i in range(self.n_threads)
        ]

        self.dcache_nack = [
            Valid(DCacheReq, self.params, name=f'dcache_nack{i}')
            for i in range(self.n_threads)
        ]

        if self.use_raster:
            self.raster_req = Decoupled(RasterRequest, self.params)

        if self.use_smem and self.use_async_copy:
            self.dma_req = Decoupled(SharedMemoryDMAReq, self.params)
            self.dma_commit = Decoupled(SharedMemoryDMACommit, self.params)

            core_bits = max(1, Shape.cast(range(self.n_cores)).width)
            self.copy_launch = Decoupled(AsyncCopyLaunch,
                                         self.params,
                                         core_id_width=core_bits)
            self.copy_wait = Decoupled(AsyncCopyWait, self.params)
            self.copy_ack_valid = Signal()
            self.copy_ack_wid = Signal(range(self.n_warps))
            self.copy_ack_reject = Signal()
            self.copy_wake_valid = Signal()
            self.copy_wake_wid = Signal(range(self.n_warps))
            self.copy_wake_stale = Signal()
            self.copy_wake_error = Signal()
            self.copy_wake_done = Signal()

        self.ibus = tl.Interface(data_width=64,
                                 addr_width=32,
                                 size_width=3,
                                 source_id_width=ibus_source_width,
                                 sink_id_width=ibus_sink_width)

        self.periph_buses = [self.ibus]

        if sim_debug:
            self.core_debug = CoreDebug(params)

    def elaborate(self, platform):
        m = Module()

        csr = m.submodules.csr = CSRFile(self.params, width=self.xlen)

        if self.use_fpu:
            fp_pipeline = m.submodules.fp_pipeline = FPPipeline(
                self.params, sim_debug=self.sim_debug)
            csr.add_csrs(fp_pipeline.iter_csrs())

            if self.sim_debug:
                m.d.comb += [
                    self.core_debug.fp_ex_debug.eq(fp_pipeline.ex_debug),
                    self.core_debug.fp_wb_debug.eq(fp_pipeline.wb_debug),
                ]

        #
        # Instruction fetch
        #
        if_stage = m.submodules.if_stage = IFStage(self.ibus,
                                                   self.params,
                                                   sim_debug=self.sim_debug)
        csr.add_csrs(if_stage.iter_csrs())
        m.d.comb += [
            if_stage.reset_vector.eq(self.reset_vector),
            self.busy.eq(if_stage.busy),
        ]

        if self.sim_debug:
            m.d.comb += self.core_debug.if_debug.eq(if_stage.if_debug)

        #
        # Decoding
        #

        dec_stage = m.submodules.decode_stage = DecodeStage(
            self.params, sim_debug=self.sim_debug)
        m.d.comb += [
            if_stage.fetch_packet.connect(dec_stage.fetch_packet),
            if_stage.stall_req.eq(dec_stage.stall_req),
        ]

        if self.sim_debug:
            m.d.comb += self.core_debug.id_debug.eq(dec_stage.id_debug)

        #
        # Dispatcher
        #

        dispatcher = m.submodules.dispatcher = Dispatcher(self.params)
        m.d.comb += [
            dispatcher.dec_valid.eq(dec_stage.valid),
            dispatcher.dec_uop.eq(dec_stage.uop),
            dispatcher.dec_wid.eq(dec_stage.wid),
            dec_stage.ready.eq(dispatcher.dec_ready),
            if_stage.warp_room.eq(dispatcher.warp_room),
        ]

        #
        # Issue
        #

        scoreboard = m.submodules.scoreboard = Scoreboard(is_float=False,
                                                          params=self.params)
        m.d.comb += [
            scoreboard.dis_uop.eq(dispatcher.dis_uop),
            scoreboard.dis_wid.eq(dispatcher.dis_wid),
            scoreboard.sb_uop.eq(dispatcher.sb_uop),
            scoreboard.sb_wid.eq(dispatcher.sb_wid),
        ]
        for i in range(self.n_warps):
            m.d.comb += scoreboard.head_uops[i].eq(dispatcher.head_uops[i])

        fp_sb_ready = fp_pipeline.sb_ready if self.use_fpu else Const(1)
        sb_ready = scoreboard.dis_ready & fp_sb_ready

        fp_head_ready = (fp_pipeline.head_ready if self.use_fpu else Const(
            -1, unsigned(self.n_warps)))

        m.d.comb += dispatcher.head_ready.eq(scoreboard.head_ready
                                             & fp_head_ready)

        if self.use_fpu:
            m.d.comb += [
                fp_pipeline.dis_valid.eq(dispatcher.dis_valid),
                fp_pipeline.dis_uop.eq(dispatcher.dis_uop),
                fp_pipeline.dis_wid.eq(dispatcher.dis_wid),
                fp_pipeline.sb_uop.eq(dispatcher.sb_uop),
                fp_pipeline.sb_wid.eq(dispatcher.sb_wid),
            ]
            for i in range(self.n_warps):
                m.d.comb += fp_pipeline.head_uops[i].eq(
                    dispatcher.head_uops[i])

        lsu = m.submodules.lsu = LoadStoreUnit(self.params,
                                               sim_debug=self.sim_debug)

        #
        # Register read
        #

        iregfile = m.submodules.iregfile = RegisterFile(
            rports=self.n_threads * 3,
            wports=self.n_threads,
            num_regs=32 * self.n_warps,
            data_width=self.xlen)

        iregread = m.submodules.iregread = RegisterRead(
            num_rports=self.n_threads * 3,
            rports_array=[3] * self.n_threads,
            reg_width=self.xlen,
            params=self.params)

        dis_is_fp = (dispatcher.dis_uop.iq_type & IssueQueueType.FP) != 0
        dis_is_int = (dispatcher.dis_uop.iq_type &
                      (IssueQueueType.INT | IssueQueueType.MEM)) != 0

        dis_is_lsu = dispatcher.dis_uop.fu_type_has(FUType.MEM)
        lsu_dis_ready = (~dis_is_lsu
                         | ~lsu.warp_lsq_full.bit_select(dispatcher.dis_wid, 1))
        fp_dis_ready = (~dis_is_fp | fp_pipeline.dis_ready
                        if self.use_fpu else Const(1))

        m.d.comb += [
            iregread.dis_valid.eq(dispatcher.dis_valid & dis_is_int
                                  & fp_dis_ready & sb_ready & lsu_dis_ready),
            iregread.dis_uop.eq(dispatcher.dis_uop),
            iregread.dis_wid.eq(dispatcher.dis_wid),
        ]

        dis_ready = (~dis_is_int | iregread.dis_ready) & lsu_dis_ready & fp_dis_ready
        m.d.comb += [
            scoreboard.dis_valid.eq(dispatcher.dis_valid & dis_ready & fp_sb_ready),
            dispatcher.dis_ready.eq(sb_ready & dis_ready),
        ]

        if self.use_fpu:
            m.d.comb += [
                fp_pipeline.int_dis_ready.eq(iregread.dis_ready
                                             & lsu_dis_ready),
                fp_pipeline.int_sb_ready.eq(scoreboard.dis_ready),
            ]

        if self.perf_counters:
            dispatched = dispatcher.dis_valid & dispatcher.dis_ready
            selected_blocked = dispatcher.dis_valid & ~dispatcher.dis_ready
            queued_unselected = ~dispatcher.dis_valid & dispatcher.candidate
            int_backpressure = dis_is_int & ~iregread.dis_ready
            fp_backpressure = (dis_is_fp & ~fp_pipeline.perf_regread_ready
                               if self.use_fpu else Const(0))

            m.d.comb += [
                dispatcher.int_head_ready.eq(scoreboard.head_ready),
                dispatcher.fp_head_ready.eq(fp_head_ready),
                self.perf_events.eq(Cat(
                    dispatched, selected_blocked, queued_unselected,
                    ~dispatcher.dis_valid & ~dispatcher.candidate,
                    *[queued_unselected & reason
                      for reason in dispatcher.pre_rejections],
                    selected_blocked & ~scoreboard.dis_ready,
                    selected_blocked & ~fp_sb_ready,
                    selected_blocked & ~lsu_dis_ready,
                    selected_blocked & (int_backpressure | fp_backpressure),
                    *[~dispatched & wait for wait in if_stage.perf_waits[:3]],
                    if_stage.perf_waits[3], self.busy,
                )),
            ]

        for irr_rp, rp in zip(iregread.read_ports, iregfile.read_ports):
            m.d.comb += irr_rp.connect(rp)

        #
        # Execute
        #

        exec_unit = m.submodules.exec_unit = ALUExecUnit(
            self.params,
            has_ifpu=self.use_fpu,
            has_raster=self.use_raster,
            has_copy=self.use_smem and self.use_async_copy,
            sim_debug=self.sim_debug)
        csr.add_csrs(exec_unit.iter_csrs())
        m.d.comb += [
            iregread.exec_req.connect(exec_unit.req),
            if_stage.br_res.eq(exec_unit.br_res),
            if_stage.warp_ctrl.eq(exec_unit.warp_ctrl),
        ]
        for stack_ptr, if_stack_ptr in zip(exec_unit.stack_ptrs,
                                           if_stage.stack_ptrs):
            m.d.comb += stack_ptr.eq(if_stack_ptr)

        if self.sim_debug:
            m.d.comb += self.core_debug.ex_debug.eq(exec_unit.exec_debug)

        csr_write_data = Signal(self.xlen)
        for w in reversed(range(self.n_threads)):
            with m.If(exec_unit.iresp.bits.uop.tmask[w]):
                m.d.comb += csr_write_data.eq(exec_unit.iresp.bits.data[w])

        csr_port = csr.access_port()
        m.d.comb += [
            csr_port.wid.eq(exec_unit.iresp.bits.wid),
            csr_port.tmask.eq(exec_unit.iresp.bits.uop.tmask),
            csr_port.addr.eq(exec_unit.iresp.bits.uop.csr_addr),
            csr_port.cmd.eq(exec_unit.iresp.bits.uop.csr_cmd
                            & ~Mux(exec_unit.iresp.valid, 0, CSRCommand.I)),
            csr_port.w_data.eq(csr_write_data),
        ]

        if self.use_fpu:
            m.d.comb += exec_unit.mem_fresp.connect(fp_pipeline.from_int)

        if self.use_raster:
            m.d.comb += exec_unit.raster_req.connect(self.raster_req)

        #
        # Load/store unit
        #
        m.d.comb += [
            exec_unit.lsu_req.connect(lsu.exec_req),
            if_stage.warp_memory.eq(lsu.warp_memory),
            dispatcher.lsu_occupied.eq(lsu.warp_lsq_full),
        ]

        for dcache_req, lsu_dcache_req in zip(self.dcache_req, lsu.dcache_req):
            m.d.comb += lsu_dcache_req.connect(dcache_req)
        for dcache_resp, lsu_dcache_resp in zip(self.dcache_resp,
                                                lsu.dcache_resp):
            m.d.comb += lsu_dcache_resp.eq(dcache_resp)
        for dcache_nack, lsu_dcache_nack in zip(self.dcache_nack,
                                                lsu.dcache_nack):
            m.d.comb += lsu_dcache_nack.eq(dcache_nack)

        if self.use_smem and self.use_async_copy:
            m.d.comb += [
                self.dma_req.connect(lsu.dma_req),
                lsu.dma_commit.connect(self.dma_commit),
                exec_unit.copy_launch.connect(self.copy_launch),
                exec_unit.copy_wait.connect(self.copy_wait),
                exec_unit.copy_ack_valid.eq(self.copy_ack_valid),
                exec_unit.copy_ack_wid.eq(self.copy_ack_wid),
                exec_unit.copy_ack_reject.eq(self.copy_ack_reject),
                exec_unit.copy_wake_valid.eq(self.copy_wake_valid),
                exec_unit.copy_wake_wid.eq(self.copy_wake_wid),
                exec_unit.copy_wake_stale.eq(self.copy_wake_stale),
                exec_unit.copy_wake_error.eq(self.copy_wake_error),
                exec_unit.copy_wake_done.eq(self.copy_wake_done),
                if_stage.warp_wake.eq(exec_unit.copy_warp_wake),
            ]

        if self.use_fpu:
            m.d.comb += [
                lsu.exec_fresp.connect(fp_pipeline.mem_wb_port),
                fp_pipeline.to_lsu.connect(lsu.fp_std),
            ]

        if self.sim_debug:
            m.d.comb += self.core_debug.mem_debug.eq(lsu.lsu_debug)

        #
        #
        # Writeback
        #

        wb_arb = m.submodules.wb_arb = Arbiter(2 + self.use_fpu, ExecResp,
                                               self.xlen, self.params)
        wb_req = Valid(ExecResp, self.xlen, self.params)
        m.d.comb += [
            wb_arb.inp[0].bits.eq(exec_unit.iresp.bits),
            wb_arb.inp[0].valid.eq(exec_unit.iresp.valid),
            lsu.exec_iresp.connect(wb_arb.inp[1]),
            wb_req.eq(wb_arb.out),
            wb_arb.out.ready.eq(1),
        ]
        if self.use_fpu:
            m.d.comb += fp_pipeline.to_int.connect(wb_arb.inp[2])

        m.d.comb += [
            scoreboard.wakeup.valid.eq(
                wb_req.valid & wb_req.bits.uop.rf_wen()
                & (wb_req.bits.uop.dst_rtype == RegisterType.FIX)),
            scoreboard.wakeup.bits.wid.eq(wb_req.bits.wid),
            scoreboard.wakeup.bits.ldst.eq(wb_req.bits.uop.ldst),
            # Result-time wakeup: deterministic-latency integer
            # producers (ALU/JMP/CSR) always win the writeback bus one
            # cycle after their exec request fires, so a dependent may
            # be released that early.
            scoreboard.early_wakeup.valid.eq(
                exec_unit.req.fire & exec_unit.req.bits.uop.bypassable
                & exec_unit.req.bits.uop.rf_wen()
                & (exec_unit.req.bits.uop.dst_rtype
                   == RegisterType.FIX)),
            scoreboard.early_wakeup.bits.wid.eq(
                exec_unit.req.bits.wid),
            scoreboard.early_wakeup.bits.ldst.eq(
                exec_unit.req.bits.uop.ldst),
            iregread.bypass.valid.eq(wb_req.valid & wb_req.bits.uop.rf_wen()),
            iregread.bypass.bits.eq(wb_req.bits),
        ]
        # Register write, forwarding and debug must see the same CSR data.
        for i, wp in enumerate(iregfile.write_ports):
            data = Mux(wb_req.bits.uop.csr_cmd != CSRCommand.X,
                       csr_port.r_data.word_select(i, self.xlen),
                       wb_req.bits.data[i])
            m.d.comb += [
                wp.valid.eq(scoreboard.wakeup.valid & wb_req.bits.uop.tmask[i]),
                wp.bits.addr.eq(Cat(wb_req.bits.uop.ldst, wb_req.bits.wid)),
                wp.bits.data.eq(data),
                iregread.bypass.bits.data[i].eq(data),
            ]
            if self.sim_debug:
                m.d.comb += self.core_debug.wb_debug.bits.data[i].eq(data)

        if self.sim_debug:
            m.d.comb += [
                self.core_debug.wb_debug.valid.eq(wb_req.valid),
                self.core_debug.wb_debug.bits.wid.eq(wb_req.bits.wid),
                self.core_debug.wb_debug.bits.uop_id.eq(
                    wb_req.bits.uop.uop_id),
                self.core_debug.wb_debug.bits.tmask.eq(wb_req.bits.uop.tmask),
                self.core_debug.wb_debug.bits.ldst.eq(wb_req.bits.uop.ldst),
            ]

        return m
