from amaranth import *
from amaranth import tracer
from amaranth.hdl.ast import ValueCastable

from groom.fu import ExecReq, ExecResp, ALUUnit, MultiplierUnit, AddrGenUnit, \
    GPUControlUnit, WGatherUnit, DivUnit, IntToFPUnit, FPUUnit, FDivUnit, \
    RasterUnit, AsyncCopyUnit
from groom.issue import IssueQueueWakeup
from groom.if_stage import BranchResolution, WarpControlReq
from groom.csr import AutoCSR
from groom.raster import RasterRequest
from groom.async_copy import AsyncCopyLaunch, AsyncCopyWait

from room.consts import *
from room.types import HasCoreParams, MicroOp
from room.utils import Arbiter, generate_imm

from roomsoc.interconnect.stream import Decoupled, Valid, Queue


class ExecDebug(HasCoreParams, ValueCastable):

    def __init__(self, params, name=None, src_loc_at=0):
        super().__init__(params)

        if name is None:
            name = tracer.get_var_name(depth=2 + src_loc_at, default=None)

        self.wid = Signal(range(self.n_warps), name=f'{name}__wid')
        self.uop_id = Signal(MicroOp.ID_WIDTH, name=f'{name}__uop_id')
        self.tmask = Signal(self.n_threads, name=f'{name}__tmask')
        self.opcode = Signal(UOpCode, name=f'{name}__opcode')

        self.lrs1 = Signal(range(32), name=f'{name}__lrs1')
        self.rs1_data = [
            Signal(self.xlen, name=f'{name}__rs1_data{w}')
            for w in range(self.n_threads)
        ]

        self.lrs2 = Signal(range(32), name=f'{name}__lrs2')
        self.rs2_data = [
            Signal(self.xlen, name=f'{name}__rs2_data{w}')
            for w in range(self.n_threads)
        ]
        self.lrs3 = Signal(range(32), name=f'{name}__lrs3')
        self.rs3_data = [
            Signal(self.xlen, name=f'{name}__rs3_data{w}')
            for w in range(self.n_threads)
        ]

    @ValueCastable.lowermethod
    def as_value(self):
        return Cat(self.wid, self.uop_id, self.tmask, self.opcode, self.lrs1,
                   *self.rs1_data, self.lrs2, *self.rs2_data, self.lrs3,
                   *self.rs3_data)

    def shape(self):
        return self.as_value().shape()

    def __len__(self):
        return len(Value.cast(self))

    def eq(self, rhs):
        return Value.cast(self).eq(Value.cast(rhs))


class ExecUnit(HasCoreParams, Elaboratable):

    def __init__(
        self,
        data_width,
        params,
        irf_write=False,
        frf_write=False,
        mem_irf_write=False,
        mem_frf_write=False,
        has_alu=False,
        has_mem=False,
        has_fpu=False,
        has_ifpu=False,
        has_gpu=False,
        has_raster=False,
        has_copy=False,
        sim_debug=False,
    ):
        super().__init__(params)

        self.data_width = data_width
        self.irf_write = irf_write
        self.frf_write = frf_write
        self.mem_irf_write = mem_irf_write
        self.mem_frf_write = mem_frf_write
        self.has_alu = has_alu
        self.has_mem = has_mem
        self.has_fpu = has_fpu
        self.has_ifpu = has_ifpu
        self.has_frm = has_ifpu or has_fpu
        self.has_gpu = has_gpu
        self.has_raster = has_raster
        self.has_copy = has_copy
        self.sim_debug = sim_debug

        self.req = Decoupled(ExecReq, data_width, params)

        if self.irf_write:
            self.iresp = Valid(ExecResp, self.data_width, params)

        if self.frf_write:
            self.fresp = Decoupled(ExecResp, self.data_width, params)

        if self.mem_irf_write:
            self.mem_iresp = Decoupled(ExecResp, self.data_width, params)

        if self.mem_frf_write:
            self.mem_fresp = Decoupled(ExecResp, self.data_width, params)

        if has_alu:
            self.br_res = Valid(BranchResolution, params)

        if self.has_frm:
            self.frm = Signal(RoundingMode)

        if has_gpu:
            self.warp_ctrl = Valid(WarpControlReq, params)

        if has_raster:
            self.raster_req = Decoupled(RasterRequest, params)

        if has_copy:
            core_bits = max(1, Shape.cast(range(self.n_cores)).width)
            self.copy_launch = Decoupled(AsyncCopyLaunch,
                                         params,
                                         core_id_width=core_bits)
            self.copy_wait = Decoupled(AsyncCopyWait, params)
            self.copy_ack_valid = Signal()
            self.copy_ack_wid = Signal(range(self.n_warps))
            self.copy_ack_reject = Signal()
            self.copy_wake_valid = Signal()
            self.copy_wake_wid = Signal(range(self.n_warps))
            self.copy_wake_stale = Signal()
            self.copy_wake_error = Signal()
            self.copy_wake_done = Signal()
            self.copy_warp_wake = Signal(self.n_warps)

        if has_mem:
            self.lsu_req = Decoupled(ExecResp, self.data_width, params)

        if sim_debug:
            self.exec_debug = Valid(ExecDebug, params)

    def elaborate(self, platform):
        m = Module()

        if self.sim_debug:
            m.d.comb += [
                self.exec_debug.valid.eq(self.req.fire),
                self.exec_debug.bits.wid.eq(self.req.bits.wid),
                self.exec_debug.bits.uop_id.eq(self.req.bits.uop.uop_id),
                self.exec_debug.bits.tmask.eq(self.req.bits.uop.tmask),
                self.exec_debug.bits.opcode.eq(self.req.bits.uop.opcode),
                self.exec_debug.bits.lrs1.eq(self.req.bits.uop.lrs1),
                self.exec_debug.bits.lrs2.eq(self.req.bits.uop.lrs2),
            ]

            for w in range(self.n_threads):
                m.d.comb += [
                    self.exec_debug.bits.rs1_data[w].eq(
                        self.req.bits.rs1_data[w]),
                    self.exec_debug.bits.rs2_data[w].eq(
                        self.req.bits.rs2_data[w]),
                ]

        return m


class ALUExecUnit(ExecUnit, AutoCSR):

    def __init__(self,
                 params,
                 has_ifpu=False,
                 has_raster=False,
                 has_copy=False,
                 sim_debug=False):
        super().__init__(params['xlen'],
                         params,
                         irf_write=True,
                         mem_frf_write=has_ifpu,
                         has_alu=True,
                         has_mem=True,
                         has_ifpu=has_ifpu,
                         has_gpu=True,
                         has_raster=has_raster,
                         has_copy=has_copy,
                         sim_debug=sim_debug)

        if has_raster:
            self._raster = RasterUnit(self.data_width, params)

        if has_copy:
            self._copy = AsyncCopyUnit(params)

        self.stack_ptrs = [
            Signal(range(self.ipdom_stack_depth + 1), name=f'stack_ptr{i}')
            for i in range(self.n_warps)
        ]

    def elaborate(self, platform):
        m = super().elaborate(platform)

        iresp_units = []
        alu = m.submodules.alu = ALUUnit(self.data_width,
                                         self.params,
                                         num_stages=1)
        iresp_units.append(alu)
        m.d.comb += [
            self.req.connect(alu.req),
            alu.req.valid.eq(self.req.valid
                             & ((self.req.bits.uop.fu_type == FUType.ALU)
                                | (self.req.bits.uop.fu_type == FUType.JMP)
                                | (self.req.bits.uop.fu_type == FUType.CSR))),
            self.br_res.eq(alu.br_res),
        ]

        gpu = m.submodules.gpu = GPUControlUnit(self.params)
        iresp_units.append(gpu)
        m.d.comb += [
            self.req.connect(gpu.req),
            gpu.req.valid.eq(self.req.valid
                             & (self.req.bits.uop.fu_type == FUType.GPU)
                             & (self.req.bits.uop.opcode != UOpCode.GPU_RAST)),
            self.warp_ctrl.eq(gpu.warp_ctrl),
        ]
        for gpu_stack_ptr, stack_ptr in zip(gpu.stack_ptrs, self.stack_ptrs):
            m.d.comb += gpu_stack_ptr.eq(stack_ptr)

        wgather = m.submodules.wgather = WGatherUnit(self.params)
        iresp_units.append(wgather)
        m.d.comb += [
            self.req.connect(wgather.req),
            wgather.req.valid.eq(
                self.req.valid
                & (self.req.bits.uop.fu_type == FUType.WGATHER)),
        ]

        imul = m.submodules.imul = MultiplierUnit(self.data_width, 3,
                                                  self.params)
        imul_queue = m.submodules.imul_queue = Queue(6,
                                                     ExecResp,
                                                     self.data_width,
                                                     self.params,
                                                     flow=True)
        imul_busy = Signal()

        imul_resp_busy = 0
        for iu in iresp_units:
            imul_resp_busy |= iu.resp.valid

        m.d.comb += [
            self.req.connect(imul.req),
            imul.req.valid.eq(self.req.valid
                              & (self.req.bits.uop.fu_type == FUType.MUL)
                              & ~imul_busy),
            imul.resp.connect(imul_queue.enq),
            imul_queue.deq.ready.eq(~imul_resp_busy),
            imul_busy.eq(imul_queue.count.any()),
        ]
        iresp_units.append(imul_queue)

        ifpu_busy = Signal()
        if self.has_ifpu:
            ifpu = m.submodules.ifpu = IntToFPUnit(self.data_width, 2,
                                                   self.params)
            m.d.comb += [
                self.req.connect(ifpu.req),
                ifpu.req.valid.eq(self.req.valid
                                  & self.req.bits.uop.fu_type_has(FUType.I2F)
                                  & ~ifpu_busy),
            ]

            ifpu_q = m.submodules.ifpu_q = Queue(5,
                                                 ExecResp,
                                                 self.data_width,
                                                 self.params,
                                                 flow=True)

            m.d.comb += [
                ifpu.resp.connect(ifpu_q.enq),
                ifpu_q.deq.connect(self.mem_fresp),
                ifpu_busy.eq(ifpu_q.count.any()),
            ]

        agu = m.submodules.agu = AddrGenUnit(self.params)

        m.d.comb += [
            agu.req.bits.eq(self.req.bits),
            agu.req.valid.eq(self.req.valid
                             & self.req.bits.uop.fu_type_has(FUType.MEM)),
            self.lsu_req.valid.eq(agu.resp.valid),
            self.lsu_req.bits.eq(agu.resp.bits),
        ]

        div = m.submodules.div = DivUnit(self.data_width, self.params)
        div_busy = Signal()

        div_resp_busy = 0
        for iu in iresp_units:
            if isinstance(iu, Queue):
                div_resp_busy |= iu.deq.valid
            else:
                div_resp_busy |= iu.resp.valid

        m.d.comb += [
            self.req.connect(div.req),
            div.req.valid.eq(self.req.valid
                             & (self.req.bits.uop.fu_type == FUType.DIV)),
            div.resp.ready.eq(~div_resp_busy),
            div_busy.eq(~div.req.ready),
        ]
        iresp_units.append(div)

        if self.has_raster:
            raster = m.submodules.raster = self._raster
            raster_busy = Signal()

            raster_resp_busy = 0
            for iu in iresp_units:
                if isinstance(iu, Queue):
                    raster_resp_busy |= iu.deq.valid
                else:
                    raster_resp_busy |= iu.resp.valid

            m.d.comb += [
                self.req.connect(raster.req),
                raster.req.valid.eq(
                    self.req.valid
                    & (self.req.bits.uop.fu_type == FUType.GPU)
                    & (self.req.bits.uop.opcode == UOpCode.GPU_RAST)),
                raster.raster_req.connect(self.raster_req),
                raster.resp.ready.eq(~raster_resp_busy),
                raster_busy.eq(~raster.req.ready),
            ]
            iresp_units.append(raster)

        if self.has_copy:
            copy = m.submodules.copy = self._copy
            copy_busy = Signal()

            copy_resp_busy = 0
            for iu in iresp_units:
                if isinstance(iu, Queue):
                    copy_resp_busy |= iu.deq.valid
                else:
                    copy_resp_busy |= iu.resp.valid

            m.d.comb += [
                self.req.connect(copy.req),
                copy.req.valid.eq(self.req.valid
                                  &
                                  (self.req.bits.uop.fu_type == FUType.COPY)),
                copy.copy_launch.connect(self.copy_launch),
                copy.copy_wait.connect(self.copy_wait),
                copy.copy_ack_valid.eq(self.copy_ack_valid),
                copy.copy_ack_wid.eq(self.copy_ack_wid),
                copy.copy_ack_reject.eq(self.copy_ack_reject),
                copy.copy_wake_valid.eq(self.copy_wake_valid),
                copy.copy_wake_wid.eq(self.copy_wake_wid),
                copy.copy_wake_stale.eq(self.copy_wake_stale),
                copy.copy_wake_error.eq(self.copy_wake_error),
                copy.copy_wake_done.eq(self.copy_wake_done),
                self.copy_warp_wake.eq(copy.warp_wake),
                copy.resp.ready.eq(~copy_resp_busy),
                copy_busy.eq(~copy.req.ready),
            ]
            iresp_units.append(copy)

        for iu in reversed(iresp_units):
            if isinstance(iu, Queue):
                with m.If(iu.deq.valid):
                    m.d.comb += [
                        self.iresp.valid.eq(1),
                        self.iresp.bits.eq(iu.deq.bits),
                    ]
            else:
                with m.If(iu.resp.valid):
                    m.d.comb += [
                        self.iresp.valid.eq(1),
                        self.iresp.bits.eq(iu.resp.bits),
                    ]

        m.d.comb += [
            self.iresp.bits.uop.csr_addr.eq(
                generate_imm(alu.resp.bits.uop.imm_packed, ImmSel.I)),
            self.iresp.bits.uop.csr_cmd.eq(
                Mux(alu.resp.valid, alu.resp.bits.uop.csr_cmd, CSRCommand.X)),
            self.req.ready.eq(1),
        ]
        with m.If(self.req.bits.uop.fu_type == FUType.MUL):
            m.d.comb += self.req.ready.eq(~imul_busy)
        with m.Elif(self.req.bits.uop.fu_type_has(FUType.I2F)):
            m.d.comb += self.req.ready.eq(~ifpu_busy)
        with m.Elif(self.req.bits.uop.fu_type == FUType.DIV):
            m.d.comb += self.req.ready.eq(~div_busy)
        with m.Elif(self.req.bits.uop.fu_type_has(FUType.MEM)):
            m.d.comb += self.req.ready.eq(self.lsu_req.ready)
        if self.has_raster:
            with m.Elif((self.req.bits.uop.fu_type == FUType.GPU)
                        & (self.req.bits.uop.opcode == UOpCode.GPU_RAST)):
                m.d.comb += self.req.ready.eq(~raster_busy)
        if self.has_copy:
            with m.Elif(self.req.bits.uop.fu_type == FUType.COPY):
                m.d.comb += self.req.ready.eq(~copy_busy)

        return m


class FPUExecUnit(ExecUnit):

    def __init__(self, params, sim_debug=False, name=None):
        super().__init__(params['flen'],
                         params,
                         has_fpu=True,
                         frf_write=True,
                         mem_irf_write=True,
                         sim_debug=sim_debug)
        self.name = name

        self.early_wakeup = Valid(IssueQueueWakeup, self.n_warps)

    def elaborate(self, platform):
        m = super().elaborate(platform)

        if self.sim_debug:
            m.d.comb += self.exec_debug.bits.lrs3.eq(self.req.bits.uop.lrs3)
            for w in range(self.n_threads):
                m.d.comb += self.exec_debug.bits.rs3_data[w].eq(
                    self.req.bits.rs3_data[w])

        fu_units = []

        fpu = m.submodules.fpu = FPUUnit(self.data_width, self.params)

        m.d.comb += [
            self.early_wakeup.eq(fpu.early_wakeup),
            self.req.connect(fpu.req),
            fpu.frm.eq(self.frm),
            fpu.req.valid.eq(self.req.valid & self.req.ready
                             & (self.req.bits.uop.fu_type_has(FUType.FPU)
                                | self.req.bits.uop.fu_type_has(FUType.F2I))),
        ]

        fu_units.append(fpu)

        fdiv = m.submodules.fdiv = FDivUnit(self.data_width, self.params)
        fdiv_busy = Signal()
        fdiv_resp_busy = 0
        for fu in fu_units:
            fdiv_resp_busy |= fu.resp.valid

        m.d.comb += [
            self.req.connect(fdiv.req),
            fdiv.frm.eq(self.frm),
            fdiv.req.valid.eq(self.req.valid
                              & self.req.bits.uop.fu_type_has(FUType.FDIV)),
            fdiv.resp.ready.eq(~fdiv_resp_busy),
            fdiv_busy.eq(~fdiv.req.ready),
        ]

        fu_units.append(fdiv)

        fpiu_busy = Signal()
        fpiu_q = m.submodules.fpiu_q = Queue(6,
                                             ExecResp,
                                             self.data_width,
                                             self.params,
                                             flow=True)
        m.d.comb += [
            fpiu_q.enq.bits.eq(fpu.resp.bits),
            fpiu_q.enq.valid.eq(fpu.resp.valid
                                & fpu.resp.bits.uop.fu_type_has(FUType.F2I)
                                & (fpu.resp.bits.uop.opcode != UOpCode.STA)),
        ]

        fp_stq = m.submodules.fp_stq = Queue(3,
                                             ExecResp,
                                             self.data_width,
                                             self.params,
                                             flow=True)

        m.d.comb += [
            fp_stq.enq.bits.uop.eq(self.req.bits.uop),
            fp_stq.enq.bits.wid.eq(self.req.bits.wid),
            Cat(*fp_stq.enq.bits.data).eq(Cat(*self.req.bits.rs2_data)),
            fp_stq.enq.valid.eq(self.req.valid & self.req.ready
                                & (self.req.bits.uop.opcode == UOpCode.STA)),
        ]

        resp_arb = m.submodules.resp_arb = Arbiter(2, ExecResp,
                                                   self.data_width,
                                                   self.params)

        m.d.comb += [
            fpiu_q.deq.connect(resp_arb.inp[0]),
            fp_stq.deq.connect(resp_arb.inp[1]),
            resp_arb.out.connect(self.mem_iresp),
            fpiu_busy.eq(fpiu_q.count.any() | fp_stq.count.any()),
        ]

        fresp_valid = 0
        for fu in reversed(fu_units):
            fresp_valid |= fu.resp.valid

            with m.If(fu.resp.valid):
                m.d.comb += [
                    Cat(*self.fresp.bits.data).eq(Cat(*fu.resp.bits.data)),
                    self.fresp.bits.uop.eq(fu.resp.bits.uop),
                    self.fresp.bits.wid.eq(fu.resp.bits.wid),
                    self.fresp.bits.fflags_valid.eq(fu.resp.bits.fflags_valid),
                    Cat(*self.fresp.bits.fflags).eq(Cat(*fu.resp.bits.fflags)),
                ]

        m.d.comb += [
            self.fresp.valid.eq(
                fresp_valid
                & ~(fpu.resp.valid & fpu.resp.bits.uop.fu_type_has(FUType.F2I))),
            self.req.ready.eq(1),
        ]
        with m.If(self.req.bits.uop.fu_type_has(FUType.FDIV)):
            m.d.comb += self.req.ready.eq(~fdiv_busy)
        with m.Elif(self.req.bits.uop.fu_type_has(FUType.F2I)):
            m.d.comb += self.req.ready.eq(~fpiu_busy)

        return m
