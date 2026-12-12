from amaranth import *

from room.consts import FUType
from room.types import HasCoreParams, MicroOp

from roomsoc.interconnect.stream import Queue


class Dispatcher(HasCoreParams, Elaboratable):

    def __init__(self, params):
        super().__init__(params)

        self.dec_valid = Signal()
        self.dec_wid = Signal(range(self.n_warps))
        self.dec_uop = MicroOp(params)
        self.dec_ready = Signal()

        self.dis_valid = Signal()
        self.dis_wid = Signal(range(self.n_warps))
        self.dis_uop = MicroOp(params)
        self.dis_ready = Signal()

        self.sb_wid = Signal(range(self.n_warps))
        self.sb_uop = MicroOp(params)

        # Per-warp queue heads that will occupy the output buffers after
        # the next edge, exported for scoreboard readiness hints.
        self.head_uops = [
            MicroOp(params, name=f'head_uop{i}') for i in range(self.n_warps)
        ]

        # Registered per-warp readiness hints gate arbitration requests.
        # Passthrough grants are checked by the existing sb_uop lookahead.
        self.head_ready = Signal(self.n_warps)
        if self.perf_counters:
            self.int_head_ready = Signal(self.n_warps)
            self.fp_head_ready = Signal(self.n_warps)
            self.candidate = Signal()
            self.pre_rejections = Signal(3)

        # Tell the scheduler which warps can accept another instruction.
        self.warp_room = Signal(self.n_warps)

        self.lsu_occupied = Signal(self.n_warps)

    def elaborate(self, platform):
        m = Module()

        dec_fire = self.dec_valid & self.dec_ready
        dis_fire = self.dis_valid & self.dis_ready

        requests = Signal(self.n_warps)
        deq_uops = [
            MicroOp(self.params, name=f'deq_uop{i}')
            for i in range(self.n_warps)
        ]

        q_out_buffer = [
            MicroOp(self.params, name=f'q_out_buffer{i}')
            for i in range(self.n_warps)
        ]

        can_passthrough = Signal()
        if self.perf_counters:
            candidates = Signal(self.n_warps)
            int_reject = Signal(self.n_warps)
            fp_reject = Signal(self.n_warps)
            mem_reject = Signal(self.n_warps)

        for i in range(self.n_warps):
            queue = Queue(self.issue_queue_depth,
                          MicroOp,
                          self.params,
                          flow=False)
            setattr(m.submodules, f'queue{i}', queue)

            out_valid = Signal()

            writing = dec_fire & (self.dec_wid == i)
            reading = dis_fire & (self.dis_wid == i)

            going_empty = ~out_valid | (reading & ~queue.count.any())
            with m.If(writing):
                m.d.comb += can_passthrough.eq(going_empty)

            m.d.comb += [
                self.warp_room[i].eq(queue.enq.ready),
                queue.enq.bits.eq(self.dec_uop),
                queue.enq.valid.eq(writing & ~going_empty),
                queue.deq.ready.eq(reading),
                deq_uops[i].eq(queue.deq.bits),
            ]

            # Export the head that will occupy q_out_buffer after the next
            # edge; the scoreboard registers its readiness hint from it.
            with m.If(writing & going_empty):
                m.d.comb += self.head_uops[i].eq(self.dec_uop)
            with m.Elif(reading):
                m.d.comb += self.head_uops[i].eq(deq_uops[i])
            with m.Else():
                m.d.comb += self.head_uops[i].eq(q_out_buffer[i])

            head_valid = Mux(reading, queue.deq.valid, out_valid)
            # Queue arbitration sees the existing head. Decode passthrough
            # checks its own memory eligibility below.
            head_is_lsu = Mux(reading, deq_uops[i].fu_type_has(FUType.MEM),
                              q_out_buffer[i].fu_type_has(FUType.MEM))
            mem_blocked = head_is_lsu & self.lsu_occupied[i]
            if self.perf_counters:
                m.d.comb += [
                    candidates[i].eq(head_valid),
                    int_reject[i].eq(head_valid & ~self.int_head_ready[i]),
                    fp_reject[i].eq(head_valid & ~self.fp_head_ready[i]),
                    mem_reject[i].eq(head_valid & mem_blocked),
                ]

            m.d.comb += requests[i].eq(
                head_valid & ~mem_blocked & self.head_ready[i])

            with m.If(self.dec_wid == i):
                m.d.comb += self.dec_ready.eq(queue.enq.ready)

            with m.If(writing & going_empty):
                m.d.sync += [
                    q_out_buffer[i].eq(self.dec_uop),
                    out_valid.eq(1),
                ]
            with m.Elif(reading):
                m.d.sync += [
                    q_out_buffer[i].eq(queue.deq.bits),
                    out_valid.eq(queue.deq.valid),
                ]

        dis_grant_n = Signal.like(self.dis_wid)
        dis_valid_n = Signal()
        m.d.comb += dis_grant_n.eq(self.dis_wid)
        with m.Switch(self.dis_wid):
            for i in range(self.n_warps):
                with m.Case(i):
                    m.d.comb += dis_valid_n.eq(requests[i])

                    for pred in reversed(range(i)):
                        with m.If(requests[pred]):
                            m.d.comb += [
                                dis_grant_n.eq(pred),
                                dis_valid_n.eq(1),
                            ]
                    for succ in reversed(range(i + 1, self.n_warps)):
                        with m.If(requests[succ]):
                            m.d.comb += [
                                dis_grant_n.eq(succ),
                                dis_valid_n.eq(1),
                            ]

        dec_mem_blocked = (self.dec_uop.fu_type_has(FUType.MEM)
                           & self.lsu_occupied.bit_select(self.dec_wid, 1))
        bypass_candidate = dec_fire & can_passthrough
        if self.perf_counters:
            m.d.sync += [
                self.candidate.eq(candidates.any() | bypass_candidate),
                self.pre_rejections.eq(Cat(
                    int_reject.any(), fp_reject.any(),
                    mem_reject.any() | (bypass_candidate & dec_mem_blocked))),
            ]

        with m.If(bypass_candidate & ~dec_mem_blocked):
            # Let incoming uop pass through
            m.d.comb += [
                dis_valid_n.eq(1),
                self.sb_wid.eq(self.dec_wid),
                self.sb_uop.eq(self.dec_uop),
            ]
        with m.Else():
            # Normal RR arbitration
            for i in range(self.n_warps):
                with m.If(dis_grant_n == i):

                    m.d.comb += [
                        self.sb_wid.eq(i),
                        self.sb_uop.eq(q_out_buffer[i]),
                    ]

                    with m.If(dis_fire & (self.dis_wid == i)):
                        m.d.comb += self.sb_uop.eq(deq_uops[i])

        m.d.sync += [
            self.dis_valid.eq(dis_valid_n),
            self.dis_wid.eq(self.sb_wid),
            self.dis_uop.eq(self.sb_uop),
        ]

        return m
