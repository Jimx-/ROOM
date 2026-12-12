from amaranth import *
from amaranth import tracer
from amaranth.hdl.ast import ValueCastable

from groom.fu import ExecReq, ExecResp

from room.consts import *
from room.types import HasCoreParams, MicroOp
from room.regfile import RFReadPort, RFWritePort, RegReadDecoder as CommonDecoder, FPRegReadDecoder

from roomsoc.interconnect.stream import Decoupled, SkidBuffer, Valid


class WritebackDebug(HasCoreParams, ValueCastable):

    def __init__(self, params, name=None, src_loc_at=0):
        super().__init__(params)

        if name is None:
            name = tracer.get_var_name(depth=2 + src_loc_at, default=None)

        self.wid = Signal(range(self.n_warps), name=f'{name}__wid')
        self.uop_id = Signal(MicroOp.ID_WIDTH, name=f'{name}__uop_id')
        self.tmask = Signal(self.n_threads, name=f'{name}__tmask')
        self.ldst = Signal(range(32), name=f'{name}__pdst')
        self.data = [
            Signal(self.xlen, name=f'{name}__data{w}')
            for w in range(self.n_threads)
        ]

    @ValueCastable.lowermethod
    def as_value(self):
        return Cat(self.wid, self.uop_id, self.tmask, self.ldst, *self.data)

    def shape(self):
        return self.as_value().shape()

    def __len__(self):
        return len(Value.cast(self))

    def eq(self, rhs):
        return Value.cast(self).eq(Value.cast(rhs))


class RegisterFile(Elaboratable):

    def __init__(self, rports, wports, num_regs=32, data_width=32):
        self.num_regs = num_regs
        addr_width = Shape.cast(range(num_regs)).width
        self.data_width = data_width

        self.read_ports = [
            RFReadPort(addr_width, self.data_width, name=f'read_port{i}')
            for i in range(rports)
        ]

        self.write_ports = [
            Decoupled(RFWritePort,
                      addr_width,
                      self.data_width,
                      name=f'write_port{i}') for i in range(wports)
        ]

    def elaborate(self, platform):
        m = Module()

        n_rports = len(self.read_ports)
        n_wports = len(self.write_ports)

        for i, wport in enumerate(self.write_ports):
            rp_base = i * n_rports // n_wports

            m.d.comb += wport.ready.eq(1)

            mem1 = Memory(width=self.data_width, depth=self.num_regs)
            mem1_rport = mem1.read_port(domain='comb')
            setattr(m.submodules, f'mem_read_port{rp_base}', mem1_rport)
            mem1_wport = mem1.write_port()
            setattr(m.submodules, f'mem1_write_port{i}', mem1_wport)

            m.d.comb += [
                mem1_rport.addr.eq(self.read_ports[rp_base].addr),
                self.read_ports[rp_base].data.eq(mem1_rport.data),
                mem1_wport.addr.eq(wport.bits.addr),
                mem1_wport.data.eq(wport.bits.data),
                mem1_wport.en.eq(wport.valid),
            ]

            mem2 = Memory(width=self.data_width, depth=self.num_regs)
            mem2_rport = mem2.read_port(domain='comb')
            setattr(m.submodules, f'mem_read_port{rp_base + 1}', mem2_rport)
            mem2_wport = mem2.write_port()
            setattr(m.submodules, f'mem2_write_port{i}', mem2_wport)

            m.d.comb += [
                mem2_rport.addr.eq(self.read_ports[rp_base + 1].addr),
                self.read_ports[rp_base + 1].data.eq(mem2_rport.data),
                mem2_wport.addr.eq(wport.bits.addr),
                mem2_wport.data.eq(wport.bits.data),
                mem2_wport.en.eq(wport.valid),
            ]

            if n_rports == n_wports * 3 or n_rports == n_wports * 4:
                mem3 = Memory(width=self.data_width, depth=self.num_regs)
                mem3_rport = mem3.read_port(domain='comb')
                setattr(m.submodules, f'mem_read_port{rp_base + 2}',
                        mem3_rport)
                mem3_wport = mem3.write_port()
                setattr(m.submodules, f'mem3_write_port{i}', mem3_wport)

                m.d.comb += [
                    mem3_rport.addr.eq(self.read_ports[rp_base + 2].addr),
                    self.read_ports[rp_base + 2].data.eq(mem3_rport.data),
                    mem3_wport.addr.eq(wport.bits.addr),
                    mem3_wport.data.eq(wport.bits.data),
                    mem3_wport.en.eq(wport.valid),
                ]

                if n_rports == n_wports * 4:
                    mem4 = Memory(width=self.data_width, depth=self.num_regs)
                    mem4_rport = mem4.read_port(domain='comb')
                    setattr(m.submodules, f'mem_read_port{rp_base + 3}',
                            mem4_rport)
                    mem4_wport = mem4.write_port()
                    setattr(m.submodules, f'mem4_write_port{i}', mem4_wport)

                    m.d.comb += [
                        mem4_rport.addr.eq(self.read_ports[rp_base + 3].addr),
                        self.read_ports[rp_base + 3].data.eq(mem4_rport.data),
                        mem4_wport.addr.eq(wport.bits.addr),
                        mem4_wport.data.eq(wport.bits.data),
                        mem4_wport.en.eq(wport.valid),
                    ]

        return m


class RegReadDecoder(Elaboratable):

    def __init__(self, params):
        self.params = params

        self.dis_uop = MicroOp(params)
        self.dis_valid = Signal()

        self.rrd_uop = MicroOp(params)
        self.rrd_valid = Signal()

    def elaborate(self, platform):
        m = Module()

        decoder = m.submodules.decoder = CommonDecoder(self.params)
        m.d.comb += [
            decoder.iss_uop.eq(self.dis_uop),
            decoder.iss_valid.eq(self.dis_valid),
        ]

        fp_decoder = m.submodules.fp_decoder = FPRegReadDecoder(self.params)
        m.d.comb += [
            fp_decoder.iss_uop.eq(self.dis_uop),
            fp_decoder.iss_valid.eq(self.dis_valid),
            self.rrd_uop.eq(
                Mux(
                    self.dis_uop.fp_valid & ~self.dis_uop.uses_ldq
                    & ~self.dis_uop.uses_stq, fp_decoder.rrd_uop,
                    decoder.rrd_uop)),
            self.rrd_valid.eq(self.dis_valid),
        ]

        return m


class RegisterRead(HasCoreParams, Elaboratable):

    def __init__(self, num_rports, rports_array, reg_width, params):
        super().__init__(params)

        self.rports_array = rports_array
        self.data_width = reg_width

        self.dis_valid = Signal()
        self.dis_wid = Signal(range(self.n_warps))
        self.dis_uop = MicroOp(params)
        self.dis_ready = Signal()

        self.read_ports = [
            RFReadPort(Shape.cast(range(32 * self.n_warps)).width,
                       self.data_width,
                       name=f'read_port{i}') for i in range(num_rports)
        ]

        self.exec_req = Decoupled(ExecReq, reg_width, self.params)

        # In-flight writeback forwarded into the register read: lets a
        # dependent released by the early wakeup read the producer's value
        # off the writeback bus in the cycle before the regfile write
        # lands. Driven from the core's writeback bus; the per-thread
        # tmask gates each lane exactly like the regfile write port.
        self.bypass = Valid(ExecResp, reg_width, self.params)

    def elaborate(self, platform):
        m = Module()

        dec = m.submodules.decoder = RegReadDecoder(self.params)
        m.d.comb += [
            dec.dis_uop.eq(self.dis_uop),
            dec.dis_valid.eq(self.dis_valid),
        ]
        rrd_uop = dec.rrd_uop
        rrd_wid = self.dis_wid
        rrd_req = ExecReq(self.data_width, self.params)
        m.d.comb += [rrd_req.uop.eq(rrd_uop), rrd_req.wid.eq(rrd_wid)]

        sources = [
            (rrd_uop.lrs1, rrd_uop.lrs1_rtype, rrd_req.rs1_data),
            (rrd_uop.lrs2, rrd_uop.lrs2_rtype, rrd_req.rs2_data),
            (rrd_uop.lrs3, rrd_uop.lrs3_rtype, rrd_req.rs3_data),
        ]
        byp = self.bypass
        same_warp = byp.valid & (byp.bits.wid == rrd_wid)
        idx = 0
        for t, nrps in enumerate(self.rports_array):
            for i, (reg, rtype, data) in enumerate(sources[:nrps]):
                port = self.read_ports[idx + i]
                zero = (reg == 0) & (rtype == RegisterType.FIX)
                forward = (same_warp & byp.bits.uop.tmask[t]
                           & (byp.bits.uop.ldst == reg)
                           & (byp.bits.uop.dst_rtype == rtype))
                m.d.comb += [
                    port.addr.eq(Cat(reg, rrd_wid)),
                    data[t].eq(Mux(zero, 0, Mux(forward, byp.bits.data[t], port.data))),
                ]
            idx += nrps

        out_buf = m.submodules.out_buf = SkidBuffer(ExecReq, self.data_width,
                                                    self.params)
        m.d.comb += [
            out_buf.enq.bits.eq(rrd_req),
            out_buf.enq.valid.eq(dec.rrd_valid),
            self.dis_ready.eq(out_buf.enq.ready),
            out_buf.deq.connect(self.exec_req),
        ]

        return m
