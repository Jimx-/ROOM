from amaranth import *
from amaranth import tracer
from amaranth.hdl.ast import ValueCastable
from amaranth.utils import log2_int

from groom.issue import IssueQueueWakeup
from groom.if_stage import BranchResolution, WarpControlReq
from groom.raster import RasterRequest, Fragment
from groom.csr import AutoCSR, ThreadLocalCSR, BankedCSR, CSRAccess
import groom.csrnames as gpucsrnames

from room.consts import *
from room.types import HasCoreParams, MicroOp
from room.alu import ALU, Multiplier, IntDiv
from room.fpu import (HasFPUParams, FPUOperator, FPFormat, IntFormat, FType,
                      FPUFMA, FPUDivSqrtMulti, FPUCastMulti, FPUComp)
from room.utils import (generate_imm, generate_imm_type, generate_imm_rm, Pipe,
                        sign_extend)

from roomsoc.interconnect.stream import Valid, Decoupled


class ExecReq(HasCoreParams, ValueCastable):

    def __init__(self, data_width, params, name=None, src_loc_at=0):
        super().__init__(params)

        if name is None:
            name = tracer.get_var_name(depth=2 + src_loc_at, default=None)

        self.wid = Signal(range(self.n_warps), name=f'{name}_wid')
        self.uop = MicroOp(params, name=f'{name}_uop')

        self.rs1_data = [
            Signal(data_width, name=f'{name}_rs1_data{t}')
            for t in range(self.n_threads)
        ]
        self.rs2_data = [
            Signal(data_width, name=f'{name}_rs2_data{t}')
            for t in range(self.n_threads)
        ]
        self.rs3_data = [
            Signal(data_width, name=f'{name}_rs3_data{t}')
            for t in range(self.n_threads)
        ]

    @ValueCastable.lowermethod
    def as_value(self):
        return Cat(self.wid, self.uop, *self.rs1_data, *self.rs2_data,
                   *self.rs3_data)

    def shape(self):
        return self.as_value().shape()

    def __len__(self):
        return len(Value.cast(self))

    def eq(self, rhs):
        return Value.cast(self).eq(Value.cast(rhs))


class ExecResp(HasCoreParams, ValueCastable):

    def __init__(self, data_width, params, name=None, src_loc_at=0):
        super().__init__(params)

        if name is None:
            name = tracer.get_var_name(depth=2 + src_loc_at, default=None)

        self.wid = Signal(range(self.n_warps), name=f'{name}_wid')
        self.uop = MicroOp(params, name=f'{name}_uop')

        self.data = [
            Signal(data_width, name=f'{name}_data{t}')
            for t in range(self.n_threads)
        ]
        self.addr = [
            Signal(32, name=f'{name}_addr{t}') for t in range(self.n_threads)
        ]

        self.fflags_valid = Signal(name=f'{name}__flags_valid')
        self.fflags = [
            Signal(5, name=f'{name}__fflags{t}') for t in range(self.n_threads)
        ]

    @ValueCastable.lowermethod
    def as_value(self):
        return Cat(self.wid, self.uop, *self.data, *self.addr,
                   self.fflags_valid, *self.fflags)

    def shape(self):
        return self.as_value().shape()

    def __len__(self):
        return len(Value.cast(self))

    def eq(self, rhs):
        return Value.cast(self).eq(Value.cast(rhs))


class FunctionalUnit(HasCoreParams, Elaboratable):

    def __init__(self,
                 data_width,
                 params,
                 is_alu=False,
                 needs_frm=False,
                 is_gpu=False,
                 is_raster=False):
        super().__init__(params)

        self.req = Decoupled(ExecReq, data_width, params)
        self.resp = Decoupled(ExecResp, data_width, params)

        if is_alu:
            self.br_res = Valid(BranchResolution, params)

        if needs_frm:
            self.frm = Signal(RoundingMode)

        if is_gpu:
            self.warp_ctrl = Valid(WarpControlReq, params)

        if is_raster:
            self.raster_req = Decoupled(RasterRequest, params)


class PipelinedFunctionalUnit(FunctionalUnit):

    def __init__(self,
                 num_stages,
                 data_width,
                 params,
                 is_alu=False,
                 needs_frm=False,
                 is_gpu=False):
        self.params = params
        self.num_stages = num_stages

        super().__init__(data_width,
                         params,
                         is_alu=is_alu,
                         needs_frm=needs_frm,
                         is_gpu=is_gpu)

    def elaborate(self, platform):
        m = Module()

        m.d.comb += self.req.ready.eq(1)

        if self.num_stages > 0:
            self.valids = Signal(self.num_stages)
            self.wids = [
                Signal(range(self.n_warps), name=f's{i}_wid')
                for i in range(self.num_stages)
            ]
            self.uops = [
                MicroOp(self.params, name=f's{i}_uop')
                for i in range(self.num_stages)
            ]

            m.d.sync += [
                self.valids[0].eq(self.req.valid),
                self.wids[0].eq(self.req.bits.wid),
                self.uops[0].eq(self.req.bits.uop),
            ]

            for i in range(1, self.num_stages):
                m.d.sync += [
                    self.valids[i].eq(self.valids[i - 1]),
                    self.wids[i].eq(self.wids[i - 1]),
                    self.uops[i].eq(self.uops[i - 1]),
                ]

            m.d.comb += [
                self.resp.valid.eq(self.valids[self.num_stages - 1]),
                self.resp.bits.wid.eq(self.wids[self.num_stages - 1]),
                self.resp.bits.uop.eq(self.uops[self.num_stages - 1]),
            ]
        else:
            m.d.comb += [
                self.resp.valid.eq(self.req.valid),
                self.resp.bits.wid.eq(self.req.bits.wid),
                self.resp.bits.uop.eq(self.req.bits.uop),
            ]

        return m


class ALUUnit(PipelinedFunctionalUnit):

    def __init__(self, data_width, params, num_stages=1):
        super().__init__(num_stages, data_width, params, is_alu=True)

    def elaborate(self, platform):
        m = super().elaborate(platform)

        uop = self.req.bits.uop

        #
        # Operands
        #

        imm = generate_imm(uop.imm_packed, uop.imm_sel)
        if self.xlen == 64:
            imm = Cat(imm, Repl(imm[31], 32))

        opa_data = [
            Signal(self.xlen, name=f'opa_data{i}')
            for i in range(self.n_threads)
        ]
        opb_data = [
            Signal(self.xlen, name=f'opb_data{i}')
            for i in range(self.n_threads)
        ]

        for i in range(self.n_threads):
            opa_data_shl = Signal(self.xlen, name=f'opa_data_shl{i}')
            if self.use_zba:
                m.d.comb += opa_data_shl.eq(
                    Mux(uop.opa_is_uw, self.req.bits.rs1_data[i][:32],
                        self.req.bits.rs1_data[i]) << uop.opa_shamt)

            m.d.comb += opa_data[i].eq(
                Mux(
                    uop.opa_sel == OpA.RS1, self.req.bits.rs1_data[i],
                    Mux(uop.opa_sel == OpA.PC, uop.pc,
                        Mux(uop.opa_sel == OpA.RS1SHL, opa_data_shl, 0))))

            with m.Switch(uop.opb_sel):
                with m.Case(OpB.IMM):
                    m.d.comb += opb_data[i].eq(imm)
                with m.Case(OpB.IMMC):
                    m.d.comb += opb_data[i].eq(self.req.bits.uop.lrs1)
                with m.Case(OpB.RS2):
                    m.d.comb += opb_data[i].eq(self.req.bits.rs2_data[i])
                with m.Case(OpB.NEXT):
                    m.d.comb += opb_data[i].eq(4)

                if self.use_zbs:
                    with m.Case(OpB.RS2OH):
                        m.d.comb += opb_data[i].eq(
                            1 << self.req.bits.rs2_data[i]
                            [:log2_int(self.xlen)])
                    with m.Case(OpB.IMMOH):
                        m.d.comb += opb_data[i].eq(
                            1 << imm[:log2_int(self.xlen)])

        #
        # ALU
        #

        alus = []
        for i in range(self.n_threads):
            alu = ALU(self.xlen,
                      use_zbb=self.use_zbb,
                      use_zbs=self.use_zbs,
                      use_zicond=self.use_zicond)
            setattr(m.submodules, f'alu{i}', alu)
            m.d.comb += [
                alu.in1.eq(opa_data[i]),
                alu.in2.eq(opb_data[i]),
                alu.fn.eq(uop.alu_fn),
                alu.dw.eq(uop.alu_dw),
            ]
            alus.append(alu)

        #
        # Branch unit
        #

        br_res = Valid(BranchResolution, self.params)

        br_eq = Signal()
        br_ltu = Signal()
        br_lt = Signal()
        jalr_rs1_data = Signal(self.xlen)

        for w in reversed(range(self.n_threads)):
            with m.If(uop.tmask[w]):
                rs1 = self.req.bits.rs1_data[w]
                rs2 = self.req.bits.rs2_data[w]

                m.d.comb += [
                    br_eq.eq(rs1 == rs2),
                    br_ltu.eq(rs1.as_unsigned() < rs2.as_unsigned()),
                    br_lt.eq((~(rs1[self.xlen - 1] ^ rs2[self.xlen - 1])
                              & br_ltu)
                             | (rs1[self.xlen - 1] & ~rs2[self.xlen - 1])),
                    jalr_rs1_data.eq(rs1),
                ]

        pc_sel = Signal(PCSel)

        with m.Switch(uop.br_type):

            with m.Case(BranchType.NE):
                m.d.comb += pc_sel.eq(Mux(~br_eq, PCSel.BRJMP,
                                          PCSel.PC_PLUS_4))
            with m.Case(BranchType.EQ):
                m.d.comb += pc_sel.eq(Mux(br_eq, PCSel.BRJMP, PCSel.PC_PLUS_4))
            with m.Case(BranchType.GE):
                m.d.comb += pc_sel.eq(Mux(~br_lt, PCSel.BRJMP,
                                          PCSel.PC_PLUS_4))
            with m.Case(BranchType.GEU):
                m.d.comb += pc_sel.eq(
                    Mux(~br_ltu, PCSel.BRJMP, PCSel.PC_PLUS_4))
            with m.Case(BranchType.LT):
                m.d.comb += pc_sel.eq(Mux(br_lt, PCSel.BRJMP, PCSel.PC_PLUS_4))
            with m.Case(BranchType.LTU):
                m.d.comb += pc_sel.eq(Mux(br_ltu, PCSel.BRJMP,
                                          PCSel.PC_PLUS_4))
            with m.Case(BranchType.J):
                m.d.comb += pc_sel.eq(PCSel.BRJMP)
            with m.Case(BranchType.JR):
                m.d.comb += pc_sel.eq(PCSel.JALR)

        br_taken = self.req.valid & (uop.is_br | uop.is_jal
                                     | uop.is_jalr) & (pc_sel
                                                       != PCSel.PC_PLUS_4)

        is_br = self.req.valid & uop.is_br
        is_jal = self.req.valid & uop.is_jal
        is_jalr = self.req.valid & uop.is_jalr
        target_offset = imm[0:22].as_signed()

        jalr_target = Signal(32)
        br_target = Signal(32)

        m.d.comb += [
            jalr_target.eq(jalr_rs1_data + target_offset),
            br_target.eq(uop.pc + target_offset),
            br_res.valid.eq(is_br | is_jal | is_jalr),
            br_res.bits.wid.eq(self.req.bits.wid),
            br_res.bits.taken.eq(br_taken),
            br_res.bits.target.eq(Mux(is_jalr, jalr_target, br_target)),
        ]

        #
        # Output
        #

        data = [[
            Signal(self.xlen, name=f's{i}_data{w}')
            for w in range(self.n_threads)
        ] for i in range(self.num_stages)]

        br_res_stages = [
            Valid(BranchResolution, self.params, name=f's{i}_br_res')
            for i in range(self.num_stages)
        ]

        for w in range(self.n_threads):
            m.d.sync += [
                data[0][w].eq(alus[w].out),
                br_res_stages[0].eq(br_res),
            ]

            for i in range(1, self.num_stages):
                m.d.sync += [
                    data[i][w].eq(data[i - 1][w]),
                    br_res_stages[i].eq(br_res_stages[w]),
                ]

            m.d.comb += [
                self.resp.bits.data[w].eq(data[self.num_stages - 1][w]),
                self.br_res.eq(br_res_stages[self.num_stages - 1]),
            ]

        return m


class MultiplierUnit(PipelinedFunctionalUnit):

    def __init__(self, width, latency, params):
        self.width = width
        self.latency = latency

        super().__init__(latency, width, params)

    def elaborate(self, platform):
        m = super().elaborate(platform)

        for w in range(self.n_threads):
            mul = Multiplier(self.width, self.latency)
            setattr(m.submodules, f'mul{w}', mul)

            m.d.comb += [
                mul.req.bits.fn.eq(self.req.bits.uop.alu_fn),
                mul.req.bits.dw.eq(self.req.bits.uop.alu_dw),
                mul.req.bits.in1.eq(self.req.bits.rs1_data[w]),
                mul.req.bits.in2.eq(self.req.bits.rs2_data[w]),
                mul.req.valid.eq(self.req.valid),
                self.resp.bits.data[w].eq(mul.resp_data),
            ]

        return m


class AddrGenUnit(PipelinedFunctionalUnit):

    def __init__(self, params):
        super().__init__(0, params['xlen'], params)

    def elaborate(self, platform):
        m = super().elaborate(platform)

        for w in range(self.n_threads):
            sum = self.req.bits.rs1_data[w].as_signed(
            ) + self.req.bits.uop.imm_packed[8:20].as_signed()

            m.d.comb += [
                self.resp.bits.addr[w].eq(sum),
                self.resp.bits.data[w].eq(self.req.bits.rs2_data[w]),
            ]

        return m


class GPUControlUnit(PipelinedFunctionalUnit):

    def __init__(self, params):
        super().__init__(1, params['xlen'], params, is_gpu=True)
        self.stack_ptrs = [
            Signal(range(self.ipdom_stack_depth + 1), name=f'stack_ptr{i}')
            for i in range(self.n_warps)
        ]

    def elaborate(self, platform):
        m = super().elaborate(platform)

        uop = self.req.bits.uop

        taken_mask = Signal(self.n_threads)
        not_taken_mask = Signal(self.n_threads)
        for w in range(self.n_threads):
            taken = self.req.bits.rs2_data[w].any()
            m.d.comb += [
                taken_mask[w].eq(uop.tmask[w] & taken),
                not_taken_mask[w].eq(uop.tmask[w] & ~taken),
            ]

        warp_ctrl = Valid(WarpControlReq, self.params)
        m.d.comb += warp_ctrl.bits.wid.eq(self.req.bits.wid)

        with m.If(self.req.valid):
            with m.Switch(uop.opcode):
                with m.Case(UOpCode.GPU_TMC):
                    m.d.comb += [
                        warp_ctrl.valid.eq(1),
                        warp_ctrl.bits.tmc.valid.eq(1),
                    ]

                    for w in reversed(range(self.n_threads)):
                        with m.If(uop.tmask[w]):
                            m.d.comb += warp_ctrl.bits.tmc.mask.eq(
                                self.req.bits.rs2_data[w])

                with m.Case(UOpCode.GPU_PRED):
                    m.d.comb += [
                        warp_ctrl.valid.eq(1),
                        warp_ctrl.bits.tmc.valid.eq(1),
                        warp_ctrl.bits.tmc.mask.eq(
                            Mux(taken_mask.any(), taken_mask, uop.tmask)),
                    ]

                with m.Case(UOpCode.GPU_WSPAWN):
                    m.d.comb += [
                        warp_ctrl.valid.eq(1),
                        warp_ctrl.bits.wspawn.valid.eq(1),
                    ]

                    for w in reversed(range(self.n_threads)):
                        with m.If(uop.tmask[w]):
                            for i in range(self.n_warps):
                                m.d.comb += warp_ctrl.bits.wspawn.mask[i].eq(
                                    i < self.req.bits.rs2_data[w])

                            m.d.comb += warp_ctrl.bits.wspawn.pc.eq(
                                self.req.bits.rs1_data[w].as_signed() +
                                self.req.bits.uop.imm_packed[8:20].as_signed())

                with m.Case(UOpCode.GPU_SPLIT):
                    m.d.comb += [
                        warp_ctrl.valid.eq(1),
                        warp_ctrl.bits.split.valid.eq(1),
                        warp_ctrl.bits.split.diverged.eq(
                            taken_mask.any() & not_taken_mask.any()),
                        warp_ctrl.bits.split.then_mask.eq(taken_mask),
                        warp_ctrl.bits.split.else_mask.eq(not_taken_mask),
                        warp_ctrl.bits.split.pc.eq(uop.pc + 4),
                    ]

                with m.Case(UOpCode.GPU_JOIN):
                    m.d.comb += [
                        warp_ctrl.valid.eq(1),
                        warp_ctrl.bits.join.valid.eq(1),
                    ]

                    for w in reversed(range(self.n_threads)):
                        with m.If(uop.tmask[w]):
                            m.d.comb += warp_ctrl.bits.join.stack_ptr.eq(
                                self.req.bits.rs1_data[w])

                with m.Case(UOpCode.GPU_BARRIER):
                    m.d.comb += [
                        warp_ctrl.valid.eq(1),
                        warp_ctrl.bits.barrier.valid.eq(1),
                    ]

                    for w in reversed(range(self.n_threads)):
                        with m.If(uop.tmask[w]):
                            m.d.comb += [
                                warp_ctrl.bits.barrier.id.eq(
                                    self.req.bits.rs1_data[w]),
                                warp_ctrl.bits.barrier.count.eq(
                                    self.req.bits.rs2_data[w] - 1),
                            ]

        #
        # Output
        #

        stack_ptr = Signal(range(self.ipdom_stack_depth + 1))
        m.d.sync += stack_ptr.eq(Array(self.stack_ptrs)[self.req.bits.wid])
        with m.If(self.resp.bits.uop.opcode == UOpCode.GPU_SPLIT):
            for w in range(self.n_threads):
                m.d.comb += self.resp.bits.data[w].eq(stack_ptr)

        warp_ctrl_pipe = m.submodules.warp_ctrl_pipe = Pipe(
            len(warp_ctrl.bits), depth=self.num_stages)
        m.d.comb += [
            warp_ctrl_pipe.in_data.eq(warp_ctrl.bits),
            warp_ctrl_pipe.in_valid.eq(warp_ctrl.valid),
            self.warp_ctrl.eq(warp_ctrl_pipe.out),
        ]

        return m


class WGatherUnit(PipelinedFunctionalUnit):
    """Warp lane gather: scatters one lane's rs1/rs2/rs3 across its group of
    four lanes. The source lane of each group (lower 2 bits == wg_src_lane)
    keeps its rd: the response tmask is rewritten to ~wg_src_mask, forcing
    writes on every non-source lane regardless of the incoming active mask.
    When the nominal source lane is inactive, the warp's last active lane is
    gathered instead."""

    def __init__(self, params):
        super().__init__(1, params['xlen'], params)

    def elaborate(self, platform):
        m = super().elaborate(platform)

        uop = self.req.bits.uop
        wg_src_lane = uop.imm_packed[13:15]

        last_tid = Signal(range(self.n_threads))
        for w in range(self.n_threads):
            with m.If(uop.tmask[w]):
                m.d.comb += last_tid.eq(w)

        rs1 = Array(self.req.bits.rs1_data)
        rs2 = Array(self.req.bits.rs2_data)
        rs3 = Array(self.req.bits.rs3_data)

        wg_src_mask = Signal(self.n_threads)
        data = [
            Signal(self.xlen, name=f's0_data{w}')
            for w in range(self.n_threads)
        ]
        resp_tmask = Signal(self.n_threads)

        m.d.sync += resp_tmask.eq(~wg_src_mask)

        for w in range(self.n_threads):
            nominal = Signal(range(self.n_threads), name=f'wgather_nominal{w}')
            src_lane = Signal(range(self.n_threads), name=f'wgather_src{w}')

            m.d.comb += [
                nominal.eq((w & ~3) | wg_src_lane),
                src_lane.eq(
                    Mux(uop.tmask.bit_select(nominal, 1), nominal, last_tid)),
                wg_src_mask[w].eq((w & 3) == wg_src_lane),
            ]

            offset = (w - wg_src_lane) & 3
            with m.Switch(offset):
                with m.Case(1):
                    m.d.sync += data[w].eq(rs1[src_lane])
                with m.Case(2):
                    m.d.sync += data[w].eq(rs2[src_lane])
                with m.Case(3):
                    m.d.sync += data[w].eq(rs3[src_lane])
                with m.Default():
                    m.d.sync += data[w].eq(0)

            m.d.comb += self.resp.bits.data[w].eq(data[w])

        m.d.comb += self.resp.bits.uop.tmask.eq(resp_tmask)

        return m


class IterativeFunctionalUnit(FunctionalUnit):

    def __init__(self, data_width, params, is_raster=False, needs_frm=False):
        self.params = params

        super().__init__(data_width,
                         params,
                         is_raster=is_raster,
                         needs_frm=needs_frm)

    def elaborate(self, platform):
        m = Module()

        wid = Signal(range(self.n_warps))
        uop = MicroOp(self.params)

        with m.If(self.req.fire):
            m.d.sync += [
                wid.eq(self.req.bits.wid),
                uop.eq(self.req.bits.uop),
            ]

        m.d.comb += [
            self.resp.bits.wid.eq(wid),
            self.resp.bits.uop.eq(uop),
        ]

        return m


class DivUnit(IterativeFunctionalUnit):

    def __init__(self, width, params):
        self.width = width

        super().__init__(width, params)

    def elaborate(self, platform):
        m = super().elaborate(platform)

        tmask_valid = Signal()
        tmask = Signal(self.n_threads)

        with m.If(self.req.fire):
            m.d.sync += [
                tmask.eq(self.req.bits.uop.tmask),
                tmask_valid.eq(1),
            ]
        with m.Elif(self.resp.fire):
            m.d.sync += [
                tmask.eq(0),
                tmask_valid.eq(0),
            ]
        m.d.comb += self.req.ready.eq(~tmask_valid)

        div_resp_valid = Signal(self.n_threads)
        for w in range(self.n_threads):
            div = IntDiv(self.width)
            setattr(m.submodules, f'div{w}', div)

            m.d.comb += [
                div.req.bits.fn.eq(self.req.bits.uop.alu_fn),
                div.req.bits.dw.eq(self.req.bits.uop.alu_dw),
                div.req.bits.in1.eq(self.req.bits.rs1_data[w]),
                div.req.bits.in2.eq(self.req.bits.rs2_data[w]),
                div.req.valid.eq(self.req.fire & self.req.bits.uop.tmask[w]),
                self.resp.bits.data[w].eq(div.resp.bits),
                div_resp_valid[w].eq(div.resp.valid),
                div.resp.ready.eq(~tmask_valid | self.resp.fire),
            ]

        m.d.comb += self.resp.valid.eq(tmask_valid
                                       & ((tmask & div_resp_valid) == tmask))

        return m


class IntToFPUnit(PipelinedFunctionalUnit, HasFPUParams):

    def __init__(self, width, latency, params):
        self.width = width
        self.latency = latency

        super().__init__(latency, width, params, needs_frm=True)

    def elaborate(self, platform):
        m = super().elaborate(platform)

        cast_en = Signal()
        fli_en = Signal()

        with m.Switch(self.req.bits.uop.opcode):
            with m.Case(UOpCode.FCVT_S_X, UOpCode.FCVT_D_X, UOpCode.FCVT_H_X):
                m.d.comb += cast_en.eq(1)

            if self.use_zfa:
                with m.Case(UOpCode.FLI_S, UOpCode.FLI_D, UOpCode.FLI_H):
                    m.d.comb += [
                        cast_en.eq(1),
                        fli_en.eq(1),
                    ]

        typ = generate_imm_type(self.req.bits.uop.imm_packed)
        fli_idx = self.req.bits.uop.imm_packed[3:8]
        inst_rm = generate_imm_rm(self.req.bits.uop.imm_packed)
        fp_rm = Mux(inst_rm == 7, self.frm, inst_rm)

        for w in range(self.n_threads):
            in_pipe = Pipe(width=len(self.req.bits.rs1_data[w]),
                           depth=self.latency)
            setattr(m.submodules, f'in_pipe{w}', in_pipe)
            m.d.comb += [
                in_pipe.in_valid.eq(self.req.valid),
                in_pipe.in_data.eq(self.req.bits.rs1_data[w]),
            ]

            ifpu = FPUCastMulti(self.flen,
                                self.float_types[-1][0],
                                latency=self.latency,
                                use_zfa=self.use_zfa)
            setattr(m.submodules, f'ifpu{w}', ifpu)

            m.d.comb += [
                ifpu.inp.valid.eq(self.req.valid & cast_en),
                ifpu.inp.bits.fn.eq(
                    Mux(fli_en, FPUOperator.FLI, FPUOperator.I2F)),
                ifpu.inp.bits.fn_mod.eq(typ[0]),
                ifpu.inp.bits.rm.eq(fp_rm),
                ifpu.inp.bits.in1.eq(
                    Mux(fli_en, fli_idx, self.req.bits.rs1_data[w])),
                ifpu.inp.bits.dst_fmt.eq(
                    self.tag_to_format(self.req.bits.uop.fp_out_tag)),
                ifpu.inp.bits.int_fmt.eq(Cat(typ[1], 1)),
                self.resp.bits.data[w].eq(
                    self.nan_box(
                        Mux(ifpu.out.valid, ifpu.out.bits.data,
                            in_pipe.out.bits), self.resp.bits.uop.fp_out_tag)),
                self.resp.bits.fflags_valid.eq(ifpu.out.valid),
                self.resp.bits.fflags[w].eq(ifpu.out.bits.status),
            ]

        return m


class FPUUnit(PipelinedFunctionalUnit, HasFPUParams):

    def __init__(self, width, params):
        self.width = width

        super().__init__(params['fma_latency'], width, params, needs_frm=True)

        # Result-time wakeup: fires when the uop sits in the second-to-last
        # pipeline stage, one cycle before its result reaches the FP
        # writeback bus. Only FPU-typed results ride that bus at fixed
        # latency (F2I diverts to the integer domain, FDIV holds), so the
        # wake is exact.
        self.early_wakeup = Valid(IssueQueueWakeup, self.n_warps)

    def elaborate(self, platform):
        m = super().elaborate(platform)

        if self.num_stages >= 2:
            stage = self.num_stages - 2
            uop = self.uops[stage]
            m.d.comb += [
                self.early_wakeup.valid.eq(
                    self.valids[stage] & uop.fu_type_has(FUType.FPU)
                    & uop.rf_wen()
                    & (uop.dst_rtype == RegisterType.FLT)),
                self.early_wakeup.bits.wid.eq(self.wids[stage]),
                self.early_wakeup.bits.ldst.eq(uop.ldst),
            ]

        fma_en = Signal()
        cast_en = Signal()
        cmp_en = Signal()

        fma_op = Signal(FPUOperator)
        fma_op_mod = Signal()

        fmt_in = Signal(FPFormat)
        fmt_out = Signal(FPFormat)
        fmt_int = Signal(2)
        m.d.comb += [
            fmt_in.eq(self.tag_to_format(self.req.bits.uop.fp_in_tag)),
            fmt_out.eq(self.tag_to_format(self.req.bits.uop.fp_out_tag)),
        ]

        swap32 = Signal()

        fp_rm = Mux(
            generate_imm_rm(self.req.bits.uop.imm_packed) == 7, self.frm,
            generate_imm_rm(self.req.bits.uop.imm_packed))

        with m.Switch(self.req.bits.uop.opcode):
            with m.Case(UOpCode.FADD_S, UOpCode.FADD_D, UOpCode.FADD_H):
                m.d.comb += [
                    fma_en.eq(1),
                    fma_op.eq(FPUOperator.ADD),
                    swap32.eq(1),
                ]

            with m.Case(UOpCode.FSUB_S, UOpCode.FSUB_D, UOpCode.FSUB_H):
                m.d.comb += [
                    fma_en.eq(1),
                    fma_op.eq(FPUOperator.ADD),
                    fma_op_mod.eq(1),
                    swap32.eq(1),
                ]

            with m.Case(UOpCode.FMUL_S, UOpCode.FMUL_D, UOpCode.FMUL_H):
                m.d.comb += [
                    fma_en.eq(1),
                    fma_op.eq(FPUOperator.MUL),
                ]

            with m.Case(UOpCode.FMADD_S, UOpCode.FMADD_D, UOpCode.FMADD_H):
                m.d.comb += [
                    fma_en.eq(1),
                    fma_op.eq(FPUOperator.FMADD),
                ]

            with m.Case(UOpCode.FMSUB_S, UOpCode.FMSUB_D, UOpCode.FMSUB_H):
                m.d.comb += [
                    fma_en.eq(1),
                    fma_op.eq(FPUOperator.FMADD),
                    fma_op_mod.eq(1),
                ]

            with m.Case(UOpCode.FNMSUB_S, UOpCode.FNMSUB_D, UOpCode.FNMSUB_H):
                m.d.comb += [
                    fma_en.eq(1),
                    fma_op.eq(FPUOperator.FNMSUB),
                ]

            with m.Case(UOpCode.FNMADD_S, UOpCode.FNMADD_D, UOpCode.FNMADD_H):
                m.d.comb += [
                    fma_en.eq(1),
                    fma_op.eq(FPUOperator.FNMSUB),
                    fma_op_mod.eq(1),
                ]

            with m.Case(UOpCode.FCVT_X_S, UOpCode.FCVT_X_D, UOpCode.FCVT_X_H):
                typ = generate_imm_type(self.req.bits.uop.imm_packed)

                m.d.comb += [
                    cast_en.eq(1),
                    fma_op.eq(FPUOperator.F2I),
                    fma_op_mod.eq(typ[0]),
                    fmt_int.eq(Cat(typ[1], 1)),
                ]

            if self.use_zfa:
                with m.Case(UOpCode.FCVTMOD_W_D):
                    m.d.comb += [
                        cast_en.eq(1),
                        fma_op.eq(FPUOperator.MODF2I),
                        fmt_int.eq(IntFormat.INT32),
                    ]

                with m.Case(UOpCode.FROUND_S, UOpCode.FROUND_D,
                            UOpCode.FROUND_H):
                    m.d.comb += [
                        cast_en.eq(1),
                        fma_op.eq(FPUOperator.ROUND),
                        fmt_int.eq(IntFormat.INT32),
                    ]

                with m.Case(UOpCode.FROUNDNX_S, UOpCode.FROUNDNX_D,
                            UOpCode.FROUNDNX_H):
                    m.d.comb += [
                        cast_en.eq(1),
                        fma_op.eq(FPUOperator.ROUND),
                        fma_op_mod.eq(1),
                        fmt_int.eq(IntFormat.INT32),
                    ]

            with m.Case(UOpCode.FCVT_D_S, UOpCode.FCVT_S_D, UOpCode.FCVT_H_S,
                        UOpCode.FCVT_S_H, UOpCode.FCVT_D_H, UOpCode.FCVT_H_D):
                m.d.comb += [
                    cast_en.eq(1),
                    fma_op.eq(FPUOperator.F2F),
                ]

            with m.Case(UOpCode.FSGNJ_S, UOpCode.FSGNJ_D, UOpCode.FSGNJ_H):
                m.d.comb += [
                    cmp_en.eq(1),
                    fma_op.eq(FPUOperator.SGNJ),
                ]

            with m.Case(UOpCode.FMINMAX_S, UOpCode.FMINMAX_D,
                        UOpCode.FMINMAX_H):
                m.d.comb += [
                    cmp_en.eq(1),
                    fma_op.eq(FPUOperator.MINMAX),
                ]

            with m.Case(UOpCode.CMPR_S, UOpCode.CMPR_D, UOpCode.CMPR_H):
                m.d.comb += [
                    cmp_en.eq(1),
                    fma_op.eq(FPUOperator.CMP),
                ]

            with m.Case(UOpCode.FCLASS_S, UOpCode.FCLASS_D, UOpCode.FCLASS_H):
                m.d.comb += [
                    cmp_en.eq(1),
                    fma_op.eq(FPUOperator.CLASSIFY),
                ]

        for w in range(self.n_threads):
            in_pipe = Pipe(width=len(self.req.bits.rs1_data[w]),
                           depth=self.fma_latency)
            setattr(m.submodules, f'in_pipe{w}', in_pipe)
            m.d.comb += [
                in_pipe.in_valid.eq(self.req.valid),
                in_pipe.in_data.eq(self.req.bits.rs1_data[w]),
            ]

            def set_fu_input(inp, exact_type=None):
                in2 = self.unbox(self.req.bits.rs2_data[w],
                                 self.req.bits.uop.fp_in_tag, exact_type)
                m.d.comb += [
                    inp.bits.in1.eq(
                        self.unbox(self.req.bits.rs1_data[w],
                                   self.req.bits.uop.fp_in_tag, exact_type)),
                    inp.bits.in2.eq(in2),
                    inp.bits.in3.eq(
                        self.unbox(self.req.bits.rs3_data[w],
                                   self.req.bits.uop.fp_in_tag, exact_type)),
                    inp.bits.fn.eq(fma_op),
                    inp.bits.fn_mod.eq(fma_op_mod),
                    inp.bits.rm.eq(fp_rm),
                    inp.bits.src_fmt.eq(fmt_in),
                    inp.bits.dst_fmt.eq(fmt_out),
                    inp.bits.int_fmt.eq(fmt_int),
                ]

                with m.If(swap32):
                    m.d.comb += inp.bits.in3.eq(in2)

            sfma = FPUFMA(32, FPFormat.S, latency=self.fma_latency)
            setattr(m.submodules, f'sfma{w}', sfma)
            set_fu_input(sfma.inp)
            m.d.comb += sfma.inp.valid.eq(self.req.valid & fma_en
                                          & (fmt_out == FPFormat.S))

            if self.use_zfh:
                hfma = FPUFMA(16, FPFormat.H, latency=self.fma_latency)
                setattr(m.submodules, f'hfma{w}', hfma)
                set_fu_input(hfma.inp, FType.FP16)
                m.d.comb += hfma.inp.valid.eq(self.req.valid & fma_en
                                              & (fmt_out == FPFormat.H))

            fpiu = FPUCastMulti(32,
                                FPFormat.S,
                                latency=self.fma_latency,
                                use_zfa=self.use_zfa)
            setattr(m.submodules, f'fpiu{w}', fpiu)
            set_fu_input(fpiu.inp)
            m.d.comb += fpiu.inp.valid.eq(self.req.valid & cast_en)

            scmp = FPUComp(32,
                           FPFormat.S,
                           latency=self.fma_latency,
                           use_zfa=self.use_zfa)
            setattr(m.submodules, f'scmp{w}', scmp)
            set_fu_input(scmp.inp)
            m.d.comb += scmp.inp.valid.eq(self.req.valid & cmp_en
                                          & (fmt_in == FPFormat.S))

            if self.use_zfh:
                hcmp = FPUComp(16,
                               FPFormat.H,
                               latency=self.fma_latency,
                               use_zfa=self.use_zfa)
                setattr(m.submodules, f'hcmp{w}', hcmp)
                set_fu_input(hcmp.inp, FType.FP16)
                m.d.comb += hcmp.inp.valid.eq(self.req.valid & cmp_en
                                              & (fmt_in == FPFormat.H))

            fmv_data = Signal.like(in_pipe.out.bits)
            m.d.comb += [
                fmv_data.eq(
                    Mux(
                        self.use_zfh
                        & (self.resp.bits.uop.fp_in_tag == self.type_tag.H),
                        sign_extend(in_pipe.out.bits[:16], len(fmv_data)),
                        Mux(self.resp.bits.uop.fp_single,
                            sign_extend(in_pipe.out.bits[:32], len(fmv_data)),
                            in_pipe.out.bits))),
                self.resp.bits.data[w].eq(fmv_data),
            ]
            with m.If(sfma.out.valid):
                m.d.comb += [
                    self.resp.bits.data[w].eq(
                        self.nan_box(sfma.out.bits.data, self.type_tag.S)),
                    self.resp.bits.fflags[w].eq(sfma.out.bits.status),
                ]
            with m.Elif(fpiu.out.valid):
                m.d.comb += [
                    self.resp.bits.data[w].eq(fpiu.out.bits.data),
                    self.resp.bits.fflags[w].eq(fpiu.out.bits.status),
                ]

            with m.Elif(scmp.out.valid):
                m.d.comb += [
                    self.resp.bits.data[w].eq(
                        self.nan_box(
                            scmp.out.bits.data,
                            Mux(self.resp.bits.uop.fu_type_has(FUType.F2I),
                                self.type_tag.I, self.type_tag.S))),
                    self.resp.bits.fflags[w].eq(scmp.out.bits.status),
                ]
            if self.use_zfh:
                with m.Elif(hfma.out.valid):
                    m.d.comb += [
                        self.resp.bits.data[w].eq(
                            self.nan_box(hfma.out.bits.data, self.type_tag.H)),
                        self.resp.bits.fflags[w].eq(hfma.out.bits.status),
                    ]
                with m.Elif(hcmp.out.valid):
                    m.d.comb += [
                        self.resp.bits.data[w].eq(
                            self.nan_box(
                                hcmp.out.bits.data,
                                Mux(self.resp.bits.uop.fu_type_has(FUType.F2I),
                                    self.type_tag.I, self.type_tag.H))),
                        self.resp.bits.fflags[w].eq(hcmp.out.bits.status),
                    ]

        m.d.comb += self.resp.bits.fflags_valid.eq(self.resp.valid)

        return m


class FDivUnit(IterativeFunctionalUnit, HasFPUParams):

    def __init__(self, width, params):
        self.width = width

        super().__init__(width, params, needs_frm=True)

    def elaborate(self, platform):
        m = super().elaborate(platform)

        fp_rm = Mux(
            generate_imm_rm(self.req.bits.uop.imm_packed) == 7, self.frm,
            generate_imm_rm(self.req.bits.uop.imm_packed))

        tmask_valid = Signal()
        tmask = Signal(self.n_threads)

        with m.If(self.req.fire):
            m.d.sync += [
                tmask.eq(self.req.bits.uop.tmask),
                tmask_valid.eq(1),
            ]
        with m.Elif(self.resp.fire):
            m.d.sync += [
                tmask.eq(0),
                tmask_valid.eq(0),
            ]
        m.d.comb += self.req.ready.eq(~tmask_valid)

        div_resp_valid = Signal(self.n_threads)
        for w in range(self.n_threads):
            fdiv = FPUDivSqrtMulti()
            setattr(m.submodules, f'fdiv{w}', fdiv)

            m.d.comb += [
                fdiv.a.eq(
                    self.unbox(self.req.bits.rs1_data[w],
                               self.req.bits.uop.fp_in_tag)),
                fdiv.b.eq(
                    self.unbox(self.req.bits.rs2_data[w],
                               self.req.bits.uop.fp_in_tag)),
                fdiv.is_sqrt.eq((self.req.bits.uop.opcode == UOpCode.FSQRT_S)
                                | (self.req.bits.uop.opcode == UOpCode.FSQRT_D)
                                |
                                (self.req.bits.uop.opcode == UOpCode.FSQRT_H)),
                fdiv.fmt.eq(self.tag_to_format(self.req.bits.uop.fp_in_tag)),
                fdiv.rm.eq(fp_rm),
                fdiv.in_valid.eq(self.req.fire & self.req.bits.uop.tmask[w]),
                self.resp.bits.data[w].eq(
                    self.nan_box(fdiv.out.bits.data,
                                 self.resp.bits.uop.fp_out_tag)),
                self.resp.bits.fflags[w].eq(fdiv.out.bits.status),
                div_resp_valid[w].eq(fdiv.out.valid),
                fdiv.out.ready.eq(~tmask_valid | self.resp.fire),
            ]

        m.d.comb += [
            self.resp.valid.eq(tmask_valid
                               & ((tmask & div_resp_valid) == tmask)),
            self.resp.bits.fflags_valid.eq(self.resp.valid),
        ]

        return m


class RasterUnit(IterativeFunctionalUnit, AutoCSR):

    def __init__(self, width, params):
        super().__init__(width, params, is_raster=True)

        self.rastpos = BankedCSR(ThreadLocalCSR, gpucsrnames.rastpos,
                                 [('value', 32, CSRAccess.RO)], params)
        self.rastpid = BankedCSR(ThreadLocalCSR, gpucsrnames.rastpid,
                                 [('value', 32, CSRAccess.RO)], params)
        self.rastbca = BankedCSR(ThreadLocalCSR, gpucsrnames.rastbca,
                                 [('value', 32, CSRAccess.RO)], params)
        self.rastbcb = BankedCSR(ThreadLocalCSR, gpucsrnames.rastbcb,
                                 [('value', 32, CSRAccess.RO)], params)
        self.rastbcc = BankedCSR(ThreadLocalCSR, gpucsrnames.rastbcc,
                                 [('value', 32, CSRAccess.RO)], params)
        self.rastmask = BankedCSR(ThreadLocalCSR, gpucsrnames.rastmask,
                                  [('value', 4, CSRAccess.RO)], params)

    def elaborate(self, platform):
        m = super().elaborate(platform)

        wid = Signal(range(self.n_warps))
        tmask = Signal(self.n_threads)
        fragments = [[
            Fragment(name=f'fragment{w}_{t}') for t in range(self.n_threads)
        ] for w in range(self.n_warps)]

        for w in range(self.n_warps):
            for t in range(self.n_threads):
                m.d.comb += [
                    self.rastpos.warps[w].r[t][:16].eq(fragments[w][t].x),
                    self.rastpos.warps[w].r[t][16:].eq(fragments[w][t].y),
                    self.rastpid.warps[w].r[t].eq(fragments[w][t].pid),
                    self.rastbca.warps[w].r[t].eq(
                        fragments[w][t].barycentric.x),
                    self.rastbcb.warps[w].r[t].eq(
                        fragments[w][t].barycentric.y),
                    self.rastbcc.warps[w].r[t].eq(
                        fragments[w][t].barycentric.z),
                    self.rastmask.warps[w].r[t].eq(fragments[w][t].mask),
                ]

        with m.FSM():
            with m.State('IDLE'):
                m.d.comb += self.req.ready.eq(1)

                with m.If(self.req.fire):
                    m.d.sync += [
                        wid.eq(self.req.bits.wid),
                        tmask.eq(self.req.bits.uop.tmask),
                    ]
                    m.next = 'ACT'

            with m.State('ACT'):
                m.d.comb += [
                    self.raster_req.valid.eq(1),
                    self.raster_req.bits.tmask.eq(tmask),
                ]

                with m.If(self.raster_req.ready):
                    with m.Switch(wid):
                        for w in range(self.n_warps):
                            with m.Case(w):
                                for frag, resp in zip(
                                        fragments[w],
                                        self.raster_req.bits.resp):
                                    m.d.sync += frag.eq(resp.bits)

                    for t in range(self.n_threads):
                        m.d.sync += self.resp.bits.data[t].eq(
                            self.raster_req.bits.resp[t].valid),

                    m.next = 'ACK'

            with m.State('ACK'):
                m.d.comb += self.resp.valid.eq(1)

                with m.If(self.resp.ready):
                    m.next = 'IDLE'

        return m


class AsyncCopyUnit(IterativeFunctionalUnit):
    """Execution unit for asynchronous-copy launch and token instructions.

    A launch reads two warp-packed register vectors built by wgather: rs1
    carries the launch words (destination offset, meta, source, length) in
    lanes 0..3 and rs2 the pitched-2D geometry (ignored for 1D). Lane
    values are consumed regardless of the active mask, matching the
    gather's forced-write packing; the destination operand reaches the
    command untruncated so the engine's bounds checks see every bit.
    Token instructions read one uniform operand from the lowest active
    lane. The issuing warp parks at decode and is released by the
    cluster's launch acknowledgement or completion wake; an empty active
    mask makes every copy instruction a no-op that offers nothing on the
    cluster ports. Waits park per warp: each waiting warp keeps its own
    parked bit, so completions for several waiters cannot be lost, and
    the launch acknowledgement carries a reject status that becomes the
    instruction's result.
    """

    def __init__(self, params):
        # Deferred to break the fu -> async_copy -> lsu -> fu import
        # cycle regardless of which module loads first.
        from groom.async_copy import AsyncCopyLaunch, AsyncCopyWait

        super().__init__(params['xlen'], params)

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

        self.warp_wake = Signal(self.n_warps)

    def elaborate(self, platform):
        m = super().elaborate(platform)

        uop = self.req.bits.uop

        # meta word (rs1 lane 1): [3:0] token id, [4] generation,
        # [5] mode (0 = 1D linear, 1 = pitched 2D), [6] completion target
        # (transaction barrier; unsupported, must be zero), [7] receiver
        # mode (broadcast), [11:8] barrier identity (only with [6]),
        # [31:12] reserved, must be zero.
        meta = self.req.bits.rs1_data[1]
        meta_drop = (meta[12:] != 0) | meta[6]

        # Token word (rs1 lane 1): [3:0] token id, [4] generation.
        token = Signal(32)
        for w in reversed(range(self.n_threads)):
            with m.If(uop.tmask[w]):
                m.d.comb += token.eq(self.req.bits.rs1_data[w])

        # One parked bit per warp: a warp can hold at most one
        # outstanding wait (it stops fetching when parked), and distinct
        # warps' completions wake through independent bits, so a second
        # waiter can never overwrite the first one's wake tracking.
        park_tab = Signal(self.n_warps)

        stat_stale = Signal()
        stat_error = Signal()
        stat_done = Signal()

        # Snapshot of the in-flight request: the ports may present a new
        # request as soon as this one is accepted.
        op_active = Signal()
        op_query = Signal()
        op_launch = Signal()
        op_wid = Signal(range(self.n_warps))
        op_reject = Signal()
        op_drop = Signal()

        with m.If(self.req.fire):
            m.d.sync += [
                op_active.eq(uop.tmask.any()),
                op_query.eq(uop.opcode == UOpCode.GPU_COPY_STAT),
                op_launch.eq(uop.opcode == UOpCode.GPU_COPY_ISSUE),
                op_wid.eq(self.req.bits.wid),
                op_drop.eq((uop.opcode == UOpCode.GPU_COPY_ISSUE)
                           & meta_drop),
            ]

        # An immediately answered wait (stale, retained, or a completion
        # landing in the fire cycle itself) is answered combinationally
        # and must release the scheduler park in that same cycle: the
        # parked-wait registration only lands one cycle later, so the
        # normal wake decode would miss it.
        wait_answer_pulse = Signal()
        m.d.comb += wait_answer_pulse.eq(0)

        wake_hit = Signal()
        m.d.comb += wake_hit.eq(self.copy_wake_valid
                                & park_tab.bit_select(self.copy_wake_wid, 1))

        for w in range(self.n_warps):
            m.d.comb += self.warp_wake[w].eq(
                (self.copy_ack_valid & (self.copy_ack_wid == w))
                | (wake_hit & (self.copy_wake_wid == w))
                | (wait_answer_pulse & (op_wid == w)))

        with m.If(wake_hit):
            m.d.sync += park_tab.bit_select(self.copy_wake_wid, 1).eq(0)

        with m.FSM():
            with m.State('IDLE'):
                m.d.comb += self.req.ready.eq(1)

                with m.If(self.req.fire):
                    with m.Switch(uop.opcode):
                        with m.Case(UOpCode.GPU_COPY_ISSUE):
                            m.d.sync += [
                                self.copy_launch.bits.cmd.id.eq(meta[:4]),
                                self.copy_launch.bits.cmd.src_addr.eq(
                                    self.req.bits.rs1_data[2][:32]),
                                self.copy_launch.bits.cmd.dst_offset.eq(
                                    self.req.bits.rs1_data[0][:32]),
                                self.copy_launch.bits.cmd.nbytes.eq(
                                    self.req.bits.rs1_data[3][:16]),
                                self.copy_launch.bits.cmd.mode.eq(meta[5]),
                                self.copy_launch.bits.cmd.bcast.eq(meta[7]),
                                self.copy_launch.bits.cmd.src_base.eq(
                                    self.req.bits.rs2_data[0][:32]),
                                self.copy_launch.bits.cmd.row_count.eq(
                                    self.req.bits.rs2_data[1][16:]),
                                self.copy_launch.bits.cmd.row_bytes.eq(
                                    self.req.bits.rs2_data[1][:16]),
                                self.copy_launch.bits.cmd.g_stride.eq(
                                    self.req.bits.rs2_data[2][16:]),
                                self.copy_launch.bits.cmd.s_stride.eq(
                                    self.req.bits.rs2_data[2][:16]),
                                self.copy_launch.bits.gen.eq(meta[4]),
                                self.copy_launch.bits.wid.eq(
                                    self.req.bits.wid),
                            ]
                            m.next = 'LAUNCH'
                        with m.Case(UOpCode.GPU_COPY_WAIT,
                                    UOpCode.GPU_COPY_STAT):
                            m.d.sync += [
                                self.copy_wait.bits.id.eq(token[:4]),
                                self.copy_wait.bits.gen.eq(token[4]),
                                self.copy_wait.bits.query.eq(
                                    uop.opcode == UOpCode.GPU_COPY_STAT),
                                self.copy_wait.bits.wid.eq(self.req.bits.wid),
                            ]
                            m.next = 'WAIT'

            with m.State('LAUNCH'):
                # An empty active mask drops the command without ever
                # offering it; the warp never parked, so nothing must be
                # acknowledged. A launch selecting an unimplemented
                # completion target or nonzero reserved meta bits is
                # dropped the same way — no command is offered, the
                # result is the rejection code, and the park the decode
                # took must be released in this cycle. Otherwise the
                # offer stays stable until the cluster accepts it, and
                # the acknowledgement (which pulses in the accept or
                # drop cycle itself) carries the launch's reject status.
                m.d.comb += self.copy_launch.valid.eq(op_active & ~op_drop)
                with m.If(~op_active | op_drop):
                    m.d.sync += op_reject.eq(op_drop)
                    with m.If(op_drop & op_active):
                        m.d.comb += wait_answer_pulse.eq(1)
                    m.next = 'RESP'
                with m.Elif(self.copy_launch.fire):
                    m.d.sync += op_reject.eq(self.copy_ack_valid
                                             & self.copy_ack_reject
                                             & (self.copy_ack_wid == op_wid))
                    m.next = 'RESP'

            with m.State('WAIT'):
                m.d.comb += self.copy_wait.valid.eq(op_active)
                # Queries and stale waits are answered combinationally in
                # the fire cycle itself, so their result must be captured
                # now; a parked wait registers its warp and leaves via
                # RESP, to be woken through the parked-wait table.
                answered = (self.copy_wake_valid
                            & (self.copy_wake_wid == op_wid))
                with m.If(~op_active):
                    m.next = 'RESP'
                with m.Elif(self.copy_wait.fire):
                    with m.If(op_query | answered):
                        m.d.sync += [
                            stat_stale.eq(~op_query | self.copy_wake_stale),
                            stat_error.eq(self.copy_wake_error),
                            stat_done.eq(self.copy_wake_done),
                        ]
                        with m.If(~op_query):
                            m.d.comb += wait_answer_pulse.eq(1)
                        m.next = 'RESP'
                    with m.Else():
                        m.d.sync += park_tab.bit_select(op_wid, 1).eq(1)
                        m.next = 'RESP'

            with m.State('RESP'):
                m.d.comb += self.resp.valid.eq(1)
                for t in range(self.n_threads):
                    m.d.comb += self.resp.bits.data[t].eq(
                        Mux(op_query, Cat(stat_done, stat_error, stat_stale),
                            Mux(op_launch, op_reject, 0)))
                with m.If(self.resp.fire):
                    m.next = 'IDLE'

        return m
