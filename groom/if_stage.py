from amaranth import *
from amaranth.hdl.rec import DIR_FANOUT

from groom.csr import AutoCSR, CSR, BankedCSR, CSRAccess
import groom.csrnames as gpucsrnames

from room.types import HasCoreParams, MicroOp
from room.icache import ICache

from roomsoc.interconnect.stream import Valid, Decoupled


class IFDebug(HasCoreParams, Record):

    def __init__(self, params, name=None, src_loc_at=0):
        HasCoreParams.__init__(self, params)

        Record.__init__(self, [
            ('wid', range(self.n_warps)),
            ('uop_id', MicroOp.ID_WIDTH),
            ('tmask', self.n_threads),
            ('pc', 32),
            ('inst', 32),
        ],
                        name=name,
                        src_loc_at=1 + src_loc_at)


class IFetchReq(HasCoreParams, Record):

    def __init__(self, params, name=None, src_loc_at=0):
        HasCoreParams.__init__(self, params)

        Record.__init__(self, [
            ('wid', range(self.n_warps), DIR_FANOUT),
            ('pc', 32, DIR_FANOUT),
            ('tmask', self.n_threads, DIR_FANOUT),
        ],
                        name=name,
                        src_loc_at=1 + src_loc_at)


class WarpStallReq(HasCoreParams, Record):

    def __init__(self, params, name=None, src_loc_at=0):
        HasCoreParams.__init__(self, params)

        Record.__init__(self, [
            ('wid', range(self.n_warps), DIR_FANOUT),
            ('stall', 1, DIR_FANOUT),
            ('copy', 1, DIR_FANOUT),
        ],
                        name=name,
                        src_loc_at=1 + src_loc_at)


class WarpControlReq(HasCoreParams, Record):

    def __init__(self, params, name=None, src_loc_at=0):
        HasCoreParams.__init__(self, params)

        Record.__init__(self, [
            ('wid', range(self.n_warps), DIR_FANOUT),
            ('tmc', [
                ('valid', 1, DIR_FANOUT),
                ('mask', self.n_threads, DIR_FANOUT),
            ]),
            ('wspawn', [
                ('valid', 1, DIR_FANOUT),
                ('mask', self.n_warps, DIR_FANOUT),
                ('pc', 32, DIR_FANOUT),
            ]),
            ('split', [
                ('valid', 1, DIR_FANOUT),
                ('diverged', 1, DIR_FANOUT),
                ('then_mask', self.n_threads, DIR_FANOUT),
                ('else_mask', self.n_threads, DIR_FANOUT),
                ('pc', 32, DIR_FANOUT),
            ]),
            ('join', [
                ('valid', 1, DIR_FANOUT),
                ('stack_ptr', range(self.ipdom_stack_depth + 1), DIR_FANOUT),
            ]),
            ('barrier', [
                ('valid', 1, DIR_FANOUT),
                ('id', range(self.n_barriers), DIR_FANOUT),
                ('count', range(self.n_warps), DIR_FANOUT),
            ]),
        ],
                        name=name,
                        src_loc_at=1 + src_loc_at)


class BranchResolution(HasCoreParams, Record):

    def __init__(self, params, name=None, src_loc_at=0):
        HasCoreParams.__init__(self, params)

        Record.__init__(self, [
            ('wid', range(self.n_warps), DIR_FANOUT),
            ('taken', 1, DIR_FANOUT),
            ('target', 32, DIR_FANOUT),
        ],
                        name=name,
                        src_loc_at=1 + src_loc_at)


class IPDomStack(HasCoreParams, Elaboratable):

    def __init__(self, params):
        super().__init__(params)

        self.layout = [
            ('pc', 32),
            ('mask', self.n_threads),
        ]

        self.w_data1 = Record(self.layout)
        self.w_data2 = Record(self.layout)
        self.w_en = Signal()
        self.w_ptr = Signal(range(self.ipdom_stack_depth + 1))

        self.r_data = Record(self.layout)
        self.r_index = Signal()
        self.r_en = Signal()
        self.join_ptr = Signal(range(self.ipdom_stack_depth + 1))
        self.join_active = Signal()

    def elaborate(self, platform):
        m = Module()

        mem = Memory(depth=self.ipdom_stack_depth, width=2 * len(self.r_data))
        r_ptr = Signal(range(self.ipdom_stack_depth + 1))
        index = Array(
            Signal(name=f'index{i}') for i in range(self.ipdom_stack_depth))

        with m.If(self.w_en):
            m.d.sync += [
                index[self.w_ptr].eq(0),
                r_ptr.eq(self.w_ptr),
                self.w_ptr.eq(self.w_ptr + 1),
            ]
        with m.Elif(self.r_en & self.join_active):
            m.d.sync += [
                index[r_ptr].eq(1),
                self.w_ptr.eq(self.w_ptr - index[r_ptr]),
                r_ptr.eq(r_ptr - index[r_ptr]),
            ]

        m.d.comb += [
            self.r_index.eq(index[r_ptr]),
            self.join_active.eq(self.join_ptr != self.w_ptr),
        ]

        rport = m.submodules.rport = mem.read_port(domain='comb')
        m.d.comb += [
            rport.addr.eq(r_ptr),
            self.r_data.eq(
                Mux(self.r_index, rport.data[len(self.r_data):],
                    rport.data[:len(self.r_data)])),
        ]

        wport = m.submodules.wport = mem.write_port()
        m.d.comb += [
            wport.addr.eq(self.w_ptr),
            wport.data.eq(Cat(self.w_data1, self.w_data2)),
            wport.en.eq(self.w_en),
        ]

        return m


class WarpScheduler(HasCoreParams, AutoCSR, Elaboratable):

    def __init__(self, params):
        super().__init__(params)

        self.reset_vector = Signal(32)

        self.ifetch_req = Decoupled(IFetchReq, params)

        self.stall_req = Valid(WarpStallReq, params)
        self.br_res = Valid(BranchResolution, params)
        self.warp_ctrl = Valid(WarpControlReq, params)
        self.warp_memory = Signal(self.n_warps)
        self.warp_wake = Signal(self.n_warps)
        self.warp_room = Signal(self.n_warps)
        self.stack_ptrs = [
            Signal(range(self.ipdom_stack_depth + 1), name=f'stack_ptr{i}')
            for i in range(self.n_warps)
        ]

        self.tmask = BankedCSR(CSR, gpucsrnames.tmask,
                               [('value', self.n_threads, CSRAccess.RO)],
                               params)

        self.busy = Signal()
        if self.perf_counters:
            self.perf_waits = Signal(4)

    def elaborate(self, platform):
        m = Module()

        reset = Signal(reset=1)
        reset_d1 = Signal(reset_less=True)
        m.d.sync += [
            reset.eq(0),
            reset_d1.eq(reset),
        ]

        req_stall = (self.ifetch_req.valid & ~self.ifetch_req.ready) | reset

        active_warps = Signal(self.n_warps, reset=1)
        stalled_warps = Signal(self.n_warps)
        ready_warps = Signal(self.n_warps)
        copy_warps = Signal(self.n_warps)
        barrier_masks = Array(
            Signal(self.n_warps, name=f'barrier_mask{i}')
            for i in range(self.n_barriers))
        barrier_waiting = Signal(self.n_warps)
        barrier_ids = Array(
            Signal(range(self.n_barriers), name=f'barrier_id{i}')
            for i in range(self.n_warps))
        barrier_counts = Array(
            Signal(range(self.n_warps), name=f'barrier_count{i}')
            for i in range(self.n_warps))

        barrier_ready_wid = Signal(range(self.n_warps))
        barrier_ready = Signal()
        for i in reversed(range(self.n_warps)):
            with m.If(barrier_waiting[i] & ~self.warp_memory[i]):
                m.d.comb += [
                    barrier_ready_wid.eq(i),
                    barrier_ready.eq(1),
                ]

        incoming_barrier = (self.warp_ctrl.valid
                            & self.warp_ctrl.bits.barrier.valid)
        barrier_bypass = Signal()
        m.d.comb += barrier_bypass.eq(
            incoming_barrier & ~barrier_ready
            & ~self.warp_memory.bit_select(self.warp_ctrl.bits.wid, 1))

        barrier_arrival_valid = Signal()
        barrier_arrival_wid = Signal(range(self.n_warps))
        barrier_arrival_id = Signal(range(self.n_barriers))
        barrier_arrival_count = Signal(range(self.n_warps))
        with m.If(barrier_ready):
            m.d.comb += [
                barrier_arrival_valid.eq(1),
                barrier_arrival_wid.eq(barrier_ready_wid),
                barrier_arrival_id.eq(barrier_ids[barrier_ready_wid]),
                barrier_arrival_count.eq(barrier_counts[barrier_ready_wid]),
            ]
        with m.Elif(barrier_bypass):
            m.d.comb += [
                barrier_arrival_valid.eq(1),
                barrier_arrival_wid.eq(self.warp_ctrl.bits.wid),
                barrier_arrival_id.eq(self.warp_ctrl.bits.barrier.id),
                barrier_arrival_count.eq(self.warp_ctrl.bits.barrier.count),
            ]

        # Deferred wspawn: hold the request until every warp except the
        # spawner is inactive, then apply it. A target that parks after
        # the request cannot erase the spawn, and the spawner stops
        # fetching until its request is applied.
        wspawn_pend_valid = Signal(reset=0)
        wspawn_pend_mask = Signal(self.n_warps)
        wspawn_pend_pc = Signal(32)
        wspawn_pend_wid = Signal(range(self.n_warps))
        wspawn_pend_warp = Signal(self.n_warps)
        wspawn_apply = Signal()
        wspawn_hold = Signal(self.n_warps)
        m.d.comb += [
            wspawn_pend_warp.eq(0),
            wspawn_pend_warp.bit_select(wspawn_pend_wid, 1).eq(1),
            wspawn_apply.eq(wspawn_pend_valid
                            & ~(active_warps & ~wspawn_pend_warp).any()),
            wspawn_hold.eq(
                Repl(wspawn_pend_valid, self.n_warps)
                & wspawn_pend_warp),
        ]

        with m.If(wspawn_apply):
            m.d.sync += active_warps.eq(active_warps | wspawn_pend_mask)
        with m.Elif(self.warp_ctrl.valid & self.warp_ctrl.bits.tmc.valid):
            with m.Switch(self.warp_ctrl.bits.wid):
                for w in range(self.n_warps):
                    with m.Case(w):
                        m.d.sync += active_warps[w].eq(
                            self.warp_ctrl.bits.tmc.mask.any())

        with m.If(self.warp_ctrl.valid & self.warp_ctrl.bits.wspawn.valid):
            m.d.sync += [
                wspawn_pend_valid.eq(1),
                wspawn_pend_mask.eq(self.warp_ctrl.bits.wspawn.mask),
                wspawn_pend_pc.eq(self.warp_ctrl.bits.wspawn.pc),
                wspawn_pend_wid.eq(self.warp_ctrl.bits.wid),
            ]
        with m.Elif(wspawn_apply):
            m.d.sync += wspawn_pend_valid.eq(0)

        barrier_stall_mask = 0
        for b in range(self.n_barriers):
            barrier_stall_mask |= barrier_masks[b]

        if self.perf_counters:
            barrier_warps = barrier_stall_mask | barrier_waiting
            active = active_warps.any()
            m.d.comb += self.perf_waits.eq(Cat(
                active & ~(active_warps & ~copy_warps).any(),
                active & ~(active_warps & ~barrier_warps).any(),
                active & ~(active_warps & ~(copy_warps | barrier_warps)).any(),
                ~active,
            ))

        # Picking a warp with a full dispatch queue would stall F2.
        # No other instruction can fill its queue between pick and decode.
        m.d.comb += ready_warps.eq(
            (active_warps
             & ~(stalled_warps | barrier_stall_mask | wspawn_hold)
             & ~copy_warps)
            & self.warp_room)

        schedule_wid = Signal(range(self.n_warps))
        schedule_valid = Signal()
        for i in reversed(range(self.n_warps)):
            with m.If(ready_warps[i]):
                m.d.comb += [
                    schedule_wid.eq(i),
                    schedule_valid.eq(1),
                ]

        wspawn_valid = Signal(self.n_warps)
        wspawn_pc = [
            Signal(32, name=f'wspawn_pc{i}') for i in range(self.n_warps)
        ]

        thread_masks = Array(
            Signal(self.n_threads, name=f'thread_mask{i}', reset=int(i == 0))
            for i in range(self.n_warps))
        warp_pcs = Array(
            Signal(32, name=f'warp_pcs{i}') for i in range(self.n_warps))

        for w in range(self.n_warps):
            m.d.comb += self.tmask.warps[w].r.eq(thread_masks[w])

        with m.If(reset_d1 & ~reset):
            m.d.comb += [
                wspawn_valid.eq(1),
                wspawn_pc[0].eq(self.reset_vector),
            ]
            m.d.sync += warp_pcs[0].eq(self.reset_vector)
        with m.Elif(wspawn_apply):
            m.d.comb += [
                wspawn_valid.eq(wspawn_pend_mask & ~wspawn_pend_warp),
                Cat(*wspawn_pc).eq(Repl(wspawn_pend_pc, self.n_warps)),
            ]

            for w in range(self.n_warps):
                with m.If(wspawn_valid[w]):
                    m.d.sync += [
                        warp_pcs[w].eq(wspawn_pc[w]),
                        thread_masks[w].eq(1),
                    ]

        with m.If(self.warp_ctrl.valid & self.warp_ctrl.bits.tmc.valid):
            with m.Switch(self.warp_ctrl.bits.wid):
                for i in range(self.n_warps):
                    with m.Case(i):
                        m.d.sync += [
                            thread_masks[i].eq(self.warp_ctrl.bits.tmc.mask),
                            stalled_warps[i].eq(0),
                        ]

        # A busy incoming warp waits for its LSU to drain. If a queued warp is
        # admitted this cycle, preserve the incoming request for a later cycle
        # so that only one barrier mask update occurs at a time.
        with m.If(incoming_barrier & ~barrier_bypass):
            with m.Switch(self.warp_ctrl.bits.wid):
                for i in range(self.n_warps):
                    with m.Case(i):
                        m.d.sync += [
                            barrier_waiting[i].eq(1),
                            barrier_ids[i].eq(self.warp_ctrl.bits.barrier.id),
                            barrier_counts[i].eq(
                                self.warp_ctrl.bits.barrier.count),
                        ]

        with m.If(barrier_arrival_valid):
            active_barrier_count = 0
            for arrived in barrier_masks[barrier_arrival_id]:
                active_barrier_count += arrived

            with m.Switch(barrier_arrival_wid):
                for i in range(self.n_warps):
                    with m.Case(i):
                        m.d.sync += [
                            barrier_waiting[i].eq(0),
                            stalled_warps[i].eq(0),
                        ]

                        with m.If(
                                active_barrier_count == barrier_arrival_count):
                            m.d.sync += barrier_masks[barrier_arrival_id].eq(0)
                        with m.Else():
                            m.d.sync += barrier_masks[barrier_arrival_id][
                                i].eq(1)

        with m.If(self.warp_ctrl.valid & self.warp_ctrl.bits.split.valid):
            with m.Switch(self.warp_ctrl.bits.wid):
                for i in range(self.n_warps):
                    with m.Case(i):
                        m.d.sync += stalled_warps[i].eq(0)

                        with m.If(self.warp_ctrl.bits.split.diverged):
                            m.d.sync += thread_masks[i].eq(
                                self.warp_ctrl.bits.split.then_mask)

        with m.If(self.br_res.valid):
            with m.Switch(self.br_res.bits.wid):
                for i in range(self.n_warps):
                    with m.Case(i):
                        with m.If(self.br_res.bits.taken):
                            m.d.sync += warp_pcs[i].eq(self.br_res.bits.target)
                        m.d.sync += stalled_warps[i].eq(0)

        with m.If(schedule_valid & ~req_stall):
            for i in range(self.n_warps):
                with m.If(schedule_wid == i):
                    m.d.sync += stalled_warps[i].eq(1)

        with m.If(self.ifetch_req.fire):
            m.d.sync += warp_pcs[self.ifetch_req.bits.wid].eq(
                self.ifetch_req.bits.pc + 4)

        with m.If(self.stall_req.valid):
            for i in range(self.n_warps):
                with m.If(self.stall_req.bits.wid == i):
                    m.d.sync += stalled_warps[i].eq(self.stall_req.bits.stall)
                    # An asynchronous-copy instruction parks its warp
                    # until the cluster wakes it; only a wake may clear
                    # the park.
                    with m.If(self.stall_req.bits.stall
                              & self.stall_req.bits.copy):
                        m.d.sync += copy_warps[i].eq(1)

        for i in range(self.n_warps):
            with m.If(self.warp_wake[i]):
                m.d.sync += copy_warps[i].eq(0)
                # The wake releases a parked warp without disturbing a
                # warp stalled for any other reason.
                with m.If(copy_warps[i]):
                    m.d.sync += stalled_warps[i].eq(0)

        #
        # IPDom stack
        #

        for w in range(self.n_warps):
            stack = IPDomStack(self.params)
            setattr(m.submodules, f'ipdom{w}', stack)

            m.d.comb += [
                stack.w_en.eq(self.warp_ctrl.valid
                              & self.warp_ctrl.bits.split.valid
                              & self.warp_ctrl.bits.split.diverged
                              & (self.warp_ctrl.bits.wid == w)),
                stack.w_data1.pc.eq(self.warp_ctrl.bits.split.pc),
                stack.w_data1.mask.eq(self.warp_ctrl.bits.split.else_mask),
                stack.w_data2.mask.eq(thread_masks[w]),
                self.stack_ptrs[w].eq(stack.w_ptr),
            ]

            join = (self.warp_ctrl.valid
                    & self.warp_ctrl.bits.join.valid
                    & (self.warp_ctrl.bits.wid == w))
            m.d.comb += [
                stack.r_en.eq(join),
                stack.join_ptr.eq(self.warp_ctrl.bits.join.stack_ptr),
            ]
            with m.If(join):
                m.d.sync += stalled_warps[w].eq(0)
                with m.If(stack.join_active):
                    m.d.sync += thread_masks[w].eq(stack.r_data.mask)

                    with m.If(~stack.r_index):
                        m.d.sync += warp_pcs[w].eq(stack.r_data.pc)

        #
        # Output
        #

        with m.If(~req_stall):
            m.d.sync += [
                self.ifetch_req.valid.eq(schedule_valid),
                self.ifetch_req.bits.wid.eq(schedule_wid),
            ]

            for i in range(self.n_warps):
                with m.If(schedule_wid == i):
                    m.d.sync += [
                        self.ifetch_req.bits.pc.eq(
                            Mux(wspawn_valid[i], wspawn_pc[i], warp_pcs[i])),
                        self.ifetch_req.bits.tmask.eq(
                            Mux(wspawn_valid[i], 1, thread_masks[i])),
                    ]

        m.d.comb += self.busy.eq(active_warps.any() | self.warp_memory.any()
                                 | copy_warps.any())

        return m


class FetchBundle(HasCoreParams):

    def __init__(self, params, name=None, src_loc_at=0):
        super().__init__(params)

        if name is None:
            name = tracer.get_var_name(depth=2 + src_loc_at, default=None)

        self.wid = Signal(range(self.n_warps))
        self.uop = MicroOp(params, name=f'{name}_uop')

    def eq(self, rhs):
        ret = [
            self.uop.eq(rhs.uop),
            self.wid.eq(rhs.wid),
        ]

        return ret


class IFStage(HasCoreParams, AutoCSR, Elaboratable):

    def __init__(self, ibus, params, sim_debug=False):
        super().__init__(params)

        self.ibus = ibus
        self.sim_debug = sim_debug

        self.reset_vector = Signal(32)

        self.fetch_packet = Decoupled(FetchBundle, params)

        self.stall_req = Valid(WarpStallReq, params)
        self.br_res = Valid(BranchResolution, params)
        self.warp_ctrl = Valid(WarpControlReq, params)
        self.warp_memory = Signal(self.n_warps)
        self.warp_wake = Signal(self.n_warps)
        self.warp_room = Signal(self.n_warps)
        self.stack_ptrs = [
            Signal(range(self.ipdom_stack_depth + 1), name=f'stack_ptr{i}')
            for i in range(self.n_warps)
        ]

        self._warp_sched = WarpScheduler(self.params)

        self.busy = Signal()
        if self.perf_counters:
            self.perf_waits = Signal(4)

        if sim_debug:
            self.if_debug = Valid(IFDebug, params)

    def elaborate(self, platform):
        m = Module()

        icache = m.submodules.icache = ICache(self.ibus, self.params)

        warp_sched = m.submodules.warp_sched = self._warp_sched
        m.d.comb += [
            warp_sched.reset_vector.eq(self.reset_vector),
            warp_sched.stall_req.eq(self.stall_req),
            warp_sched.br_res.eq(self.br_res),
            warp_sched.warp_ctrl.eq(self.warp_ctrl),
            warp_sched.warp_memory.eq(self.warp_memory),
            warp_sched.warp_wake.eq(self.warp_wake),
            warp_sched.warp_room.eq(self.warp_room),
            self.busy.eq(warp_sched.busy),
        ]
        if self.perf_counters:
            m.d.comb += self.perf_waits.eq(warp_sched.perf_waits)

        for stack_ptr, sched_stack_ptr in zip(self.stack_ptrs,
                                              warp_sched.stack_ptrs):
            m.d.comb += stack_ptr.eq(sched_stack_ptr)

        #
        # F0 - Next PC select
        #

        s0_valid = Signal()
        s0_vpc = Signal(32)
        s0_wid = Signal(range(self.n_warps))
        s0_tmask = Signal(self.n_threads)
        m.d.comb += [
            s0_valid.eq(warp_sched.ifetch_req.valid),
            s0_vpc.eq(warp_sched.ifetch_req.bits.pc),
            s0_wid.eq(warp_sched.ifetch_req.bits.wid),
            s0_tmask.eq(warp_sched.ifetch_req.bits.tmask),
            warp_sched.ifetch_req.ready.eq(1),
            icache.req.bits.addr.eq(s0_vpc),
            icache.req.valid.eq(s0_valid),
        ]

        #
        # F1 - ICache Access
        #

        s1_vpc = Signal.like(s0_vpc)
        s1_wid = Signal.like(s0_wid)
        s1_tmask = Signal.like(s0_tmask)
        s1_valid = Signal()
        f1_clear = Signal()

        m.d.sync += [
            s1_vpc.eq(s0_vpc),
            s1_wid.eq(s0_wid),
            s1_tmask.eq(s0_tmask),
            s1_valid.eq(s0_valid),
        ]

        s1_ppc = s1_vpc

        m.d.comb += [
            icache.s1_paddr.eq(s1_ppc),
            icache.s1_kill.eq(f1_clear),
        ]

        #
        # F2 - ICache Response
        #

        s2_vpc = Signal.like(s1_vpc)
        s2_wid = Signal.like(s1_wid)
        s2_tmask = Signal.like(s1_tmask)
        s2_valid = Signal()
        s2_ppc = Signal.like(s1_ppc)

        m.d.sync += [
            s2_vpc.eq(s1_vpc),
            s2_wid.eq(s1_wid),
            s2_tmask.eq(s1_tmask),
            s2_valid.eq(s1_valid & ~f1_clear),
            s2_ppc.eq(s1_ppc),
        ]

        with m.If((s2_valid & ~icache.resp.valid)
                  | (s2_valid & icache.resp.valid & ~self.fetch_packet.ready)):
            m.d.comb += [
                s0_valid.eq(1),
                s0_vpc.eq(s2_vpc),
                s0_wid.eq(s2_wid),
                s0_tmask.eq(s2_tmask),
                warp_sched.ifetch_req.ready.eq(0),
            ]

        m.d.comb += [
            self.fetch_packet.valid.eq(s2_valid & icache.resp.valid),
            self.fetch_packet.bits.uop.valid.eq(1),
            self.fetch_packet.bits.uop.inst.eq(icache.resp.bits.data),
            self.fetch_packet.bits.uop.pc.eq(s2_vpc),
            self.fetch_packet.bits.uop.tmask.eq(s2_tmask),
            self.fetch_packet.bits.wid.eq(s2_wid),
        ]

        if self.sim_debug:
            id_counter = Array(
                Signal(MicroOp.ID_WIDTH, name=f'id_counter{w}')
                for w in range(self.n_warps))
            m.d.comb += [
                self.fetch_packet.bits.uop.uop_id.eq(id_counter[s2_wid]),
                self.if_debug.valid.eq(self.fetch_packet.fire),
                self.if_debug.bits.wid.eq(s2_wid),
                self.if_debug.bits.uop_id.eq(
                    self.fetch_packet.bits.uop.uop_id),
                self.if_debug.bits.tmask.eq(self.fetch_packet.bits.uop.tmask),
                self.if_debug.bits.pc.eq(self.fetch_packet.bits.uop.pc),
                self.if_debug.bits.inst.eq(self.fetch_packet.bits.uop.inst),
            ]

            with m.If(self.fetch_packet.fire):
                m.d.sync += id_counter[self.fetch_packet.bits.wid].eq(
                    id_counter[self.fetch_packet.bits.wid] + 1)

        return m
