"""Streaming troom accelerator core.

DMA, StreamGemv, its per-lane FP32 epilogue, activation loading, vector/reduction
and V-window building share TMEM and the AXI master. SMATMUL streams SG1 weights
from DDR; SQUANTIZE loads the activation RAM. Retired MATMUL/QUANTIZE encodings
complete with BAD_OPCODE. Command issue is asynchronous with in-order completion,
level-held WAIT/SIGNAL events, and END draining all earlier commands.
"""

from amaranth import *
from amaranth.hdl.rec import Direction, Record

from troom.consts import (
    Format,
    Opcode,
    Source,
    Status,
    VecOp,
    VEC_ELEMENTWISE,
    VEC_REDUCTIONS,
)
from troom.types import (
    DMA_DESC_FIELDS,
    DmaDescriptor,
    HasTRoomParams,
    dma_desc_layout,
)

from troom.abi import (PV_EARLY_WEIGHTS_FLAG, SG1_STRIPE_FLAG,
                       SG1_DUAL_FLAG, SG1_QUAD_FLAG, sg1_tile_offsets)
from troom.dma import DMA
from troom.epilogue import Epilogue
from troom.quantize import ActLoader
from troom.slr import SlrCrossing, SlrTile
from troom.stream import StreamAxiReader, StreamGemv, StreamMultiPortReader
from troom.tmem import TMEM
from troom.vector import VectorUnit
from troom.vbuild import VBuildUnit

from roomsoc.interconnect.axi import AXIInterface
from roomsoc.interconnect.axi.axi_full import AXIArbiter, AXIInOrderArbiter
from roomsoc.interconnect.stream import Decoupled, Queue


class Command(HasTRoomParams, Record):
    """Host-to-engine command record.

    ``evt`` selects the completion event for ``WAIT``/``SIGNAL`` and
    the asynchronous completion event set by engine commands when their
    work finishes (including error completions, so a following ``WAIT``
    cannot deadlock on a failed transfer). The 2D descriptor fields are
    carried flat (amaranth directional records cannot nest) and are
    meaningful for ``LOAD_2D``/``STORE_2D``; ``rows`` also serves as
    the matmul row count, while the matmul and activation-load fields
    name their own regions. ``VECTOR``/``REDUCE`` select their
    sub-operation in ``vec_op``, their element count in ``k``, and
    their regions in ``a_base`` (and ``b_base`` for the binary
    elementwise ops), writing results to ``r_base``.
    """

    def __init__(self, params, name=None, src_loc_at=0):
        HasTRoomParams.__init__(self, params)
        Record.__init__(self,
                        [
                            ('opcode', Opcode, Direction.FANOUT),
                            ('evt', self.evt_bits, Direction.FANOUT),
                            ('seq', self.seq_bits, Direction.FANOUT),
                            ('fmt', Format, Direction.FANOUT),
                            ('vec_op', VecOp, Direction.FANOUT),
                            ('k', self.lg_act_k + 1, Direction.FANOUT),
                            ('w_base', self.addr_width, Direction.FANOUT),
                            ('w_stride', 32, Direction.FANOUT),
                            ('r_base', self.tmem_addr_width, Direction.FANOUT),
                            ('a_base', self.tmem_addr_width, Direction.FANOUT),
                            ('m_base', self.tmem_addr_width, Direction.FANOUT),
                        ] + [(name, width, Direction.FANOUT)
                             for name, width in dma_desc_layout(self)],
                        name=name,
                        src_loc_at=src_loc_at + 1)


class Completion(HasTRoomParams, Record):
    """Engine-to-host completion record."""

    def __init__(self, params, name=None, src_loc_at=0):
        HasTRoomParams.__init__(self, params)
        Record.__init__(self, [
            ('seq', self.seq_bits, Direction.FANOUT),
            ('status', Status, Direction.FANOUT),
        ],
                        name=name,
                        src_loc_at=src_loc_at + 1)


# Completion results are indexed by source; the engines complete
# their commands in acceptance order.
ENGINE_SOURCES = (Source.DMA, Source.ACT, Source.VEC, Source.VBUILD)


class Core(HasTRoomParams, Elaboratable):
    """troom engine: command sequencer, DMA, TMEM, and matrix path.

    ``cmd`` accepts commands in issue order; every command produces one
    completion record on ``resp`` in issue order. Engine commands are
    issued into asynchronous queues and complete only when their work
    finishes. ``SIGNAL`` sets an event flag, ``WAIT`` blocks until its
    event flag is set and then clears it, and ``END`` completes the
    sequence after draining all earlier commands, after which ``done``
    stays asserted and further commands are back-pressured until
    reset.

    ``mem_base``/``mem_size`` bound every DRAM address the DMA issues
    (see ``troom.dma``); descriptors whose 2D extent leaves the window
    complete with ``BAD_RANGE`` without bus traffic.

    With ``hbm_tiles`` every tile after the first validates the same
    descriptor against its own regions and all enabled tiles issue
    together or not at all. ``slr_split`` names the first tile placed in
    another SLR than the shared logic (``troom.slr``): such an image
    registers every path between those tiles and the rest. 0, the
    default, is a single-SLR board and leaves the netlist as it was.
    """

    def __init__(self,
                 params,
                 *,
                 mem_base=0,
                 mem_size=None,
                 read_topology=None, dma_secondary_window=None):
        super().__init__(params)
        self.split_responses = read_topology is not None

        self.dma_secondary_window = dma_secondary_window
        self.mem_base = mem_base
        self.mem_size = mem_size

        self.cmd = Decoupled(Command, self.params)
        self.resp = Decoupled(Completion, self.params)

        self.bus = AXIInterface(data_width=self.data_width,
                                addr_width=self.addr_width,
                                id_width=self.id_width)

        self.tiles = self.params.get('hbm_tiles', 1)
        self.slr_split = self.params.get('slr_split', 0)
        if not 0 <= self.slr_split < self.tiles:
            raise ValueError('slr_split must leave tile 0 with the shared '
                             'logic: 0 to hbm_tiles - 1')

        # How the read side of the core's memory port is arbitrated
        # (``core_arb``). 'lock' (AXIArbiter) keeps the port with a
        # master until none of its reads is outstanding, which is right
        # for any slave. 'in-order' (AXIInOrderArbiter) grants every
        # burst round-robin and routes the responses in grant order: on
        # a tiled image each tile's walker issues a train of one-beat
        # payload requests, and under the lock the train holds the port
        # for its whole length, so the tiles serialize at every command
        # start. It needs the one ID every master of this port drives
        # (the tensor DMA and the stream readers drive 0) and a slave
        # that keeps it.
        self.pl_arbiter = self.params.get('pl_arbiter', 'lock')
        if self.pl_arbiter not in ('lock', 'in-order'):
            raise ValueError(f"pl_arbiter {self.pl_arbiter!r} must be "
                             f"'lock' or 'in-order'")
        # The bursts the port may keep outstanding: the grant FIFO's depth.
        # Four-tile replay peaked at 136 outstanding bursts.
        self.grant_depth = 256
        sliced = bool(self.slr_split)

        if self.tiles != 1:
            if (self.tiles not in (2, 4) or read_topology is None
                    or not read_topology.striped or self.n_outputs != 5
                    or self.data_width != 512 or self.act_banks != 2):
                raise ValueError('tiled HBM needs five lanes, 512 bits and two ACT banks')
            read_topology, *others = read_topology.hbm_tiles(self.tiles)
        self.stream = StreamGemv(self.params,
                                 mem_base=mem_base,
                                 mem_size=mem_size,
                                 read_topology=read_topology,
                                 accept_slice=sliced)
        self.peers = []
        # The tiles in another SLR, by index, with what they cross through.
        self.crossings = {}
        if self.tiles != 1:
            for index, other in enumerate(others, 1):
                peer = StreamGemv(params,
                                  mem_base=mem_base,
                                  mem_size=mem_size,
                                  read_topology=other,
                                  accept_slice=sliced)
                reader = StreamMultiPortReader(params, other)
                self.peers.append((peer, reader))
                if index >= self.slr_split and sliced:
                    self.crossings[index] = SlrCrossing(
                        params, peer, reader, index=index, leader=self.stream)
        if self.split_responses:
            self.sreader = StreamMultiPortReader(self.params, read_topology)
            self.aux_buses = dict(self.sreader.aux_buses)
            for index, (_, reader) in enumerate(self.peers, 1):
                cross = self.crossings.get(index)
                self.aux_buses.update(cross.aux_buses if cross
                                      else reader.aux_buses)
        else:
            self.sreader = StreamAxiReader(self.params)
            self.aux_buses = {}

        # The read bursts the core can keep outstanding on ``bus``, which
        # the wrapper's recovery counter has to be able to count: with
        # the grants in order no more than the grant FIFO holds (an entry
        # per burst, from its AR to its last R); under the lock no more
        # than the deepest master's own window, a stream reader's tag
        # queue, which admits every request it may have at once.
        readers = getattr(self.sreader, 'readers', (self.sreader,))
        lock_window = max([self.dma_max_outstanding]
                          + [reader.tag_depth for reader in readers])
        self.read_burst_bound = (self.grant_depth
                                 if self.pl_arbiter == 'in-order'
                                 else lock_window)

        # Recovery stops new engine issue while already-issued DMA drains.
        self.halt = Signal()
        self.memory_idle = Signal()
        self.busy = Signal()
        self.done = Signal()

        # Observation counters; each attaches with the module that
        # generates it.
        self.cycle_count = Signal(48)
        self.cmds_done = Signal(32)
        self.dram_bytes = Signal(48)
        self.dma_stalls = Signal(48)
        self.tmem_conflicts = Signal(48)
        self.useful_macs = Signal(48)
        self.array_starve = Signal(48)
        # G3 observation hook: both ACT RAM writers valid at once --
        # an illegal state under the serialized emission (each source
        # sits behind its own WAIT) that the priority mux nevertheless
        # handles (ActLoader first). Timing-cold; the core-level tests
        # watch it never pulse.
        self.act_wr_conflict = Signal()
        # Cycle-breakdown window (M3b): the matrix unit's launch/drain
        # split with its output-credit stalls, and the FP32 epilogue's
        # activity, sink backpressure, record acceptance, and per-lane
        # FPU issue totals.
        self.mm_credit_stalls = Signal(48)
        self.mm_run_cycles = Signal(48)
        self.mm_drain_cycles = Signal(48)
        self.epi_records = Signal(48)
        self.epi_active_cycles = Signal(48)
        self.epi_stalls = Signal(48)
        self.epi_cast_ops = Signal(48)
        self.epi_mul_ops = Signal(48)
        self.epi_add_ops = Signal(48)
        # D1 VBUILD phase-counter window (2026-11-12): the builder
        # unit's observation counters, snapshotted per launch like the
        # windows above. Nothing but the counters is attached; the
        # builder's functional paths are untouched.
        self.vb_tiles = Signal(48)
        self.vb_rows = Signal(48)
        self.vb_beats = Signal(48)
        self.vb_active_cycles = Signal(48)
        self.vb_run_cycles = Signal(48)
        self.vb_fill_cycles = Signal(48)
        self.vb_fill_wait_cycles = Signal(48)
        self.vb_gather_cycles = Signal(48)
        self.vb_prefetch_cycles = Signal(48)
        self.vb_scale_cycles = Signal(48)
        self.vb_quant_cycles = Signal(48)
        self.vb_drain_cycles = Signal(48)
        self.vb_drain_wait_cycles = Signal(48)
        self.vb_dispatch_cycles = Signal(48)
        self.vb_dead_blocks = Signal(48)
        self.vb_zero_blocks = Signal(48)

    def elaborate(self, platform):
        m = Module()

        # Current-command opcode, latched at FETCH.
        cur_opcode = Signal(Opcode)

        tmem = m.submodules.tmem = TMEM(self.params)
        dma_bus = AXIInterface(data_width=self.data_width,
                               addr_width=self.addr_width,
                               id_width=self.id_width)
        dma = m.submodules.dma = DMA(self.params,
                                     dma_bus,
                                     mem_base=self.mem_base,
                                     mem_size=self.mem_size,
                                    secondary_window=self.dma_secondary_window)
        epi = Epilogue(self.params)
        # Every tile of a multi-SLR image holds its own copy of the reset
        # and is one hierarchy, the unit a floorplan places (``troom.slr``).
        if self.slr_split:
            m.submodules.tile0 = SlrTile(self.stream, self.sreader, epi,
                                         domain='tile0')
        else:
            m.submodules.stream = self.stream
            m.submodules.sreader = self.sreader
            m.submodules.epi = epi
        core_arbiter = dict(addr_width=self.addr_width,
                            data_width=self.data_width,
                            id_width=self.id_width,
                            registered_response_steering=True)
        if self.pl_arbiter == 'in-order':
            core_arb = m.submodules.core_arb = AXIInOrderArbiter(
                grant_depth=self.grant_depth, **core_arbiter)
        else:
            core_arb = m.submodules.core_arb = AXIArbiter(
                max_reads=self.read_burst_bound, **core_arbiter)
        core_arb.add(dma_bus)
        core_arb.add(self.sreader.bus)
        m.d.comb += [
            core_arb.bus.connect(self.bus),
            self.stream.mem_rreq.connect(self.sreader.rreq),
        ]
        if self.split_responses:
            m.d.comb += [
                self.sreader.presp.connect(self.stream.mem_rresp),
                self.sreader.mresp.connect(self.stream.mem_sresp),
                self.sreader.pair_en.eq(self.stream.pair_ok),
                self.sreader.triple_en.eq(self.stream.triple_ok),
            ]
        else:
            m.d.comb += self.sreader.rresp.connect(self.stream.mem_rresp)
        streams = [self.stream]
        epis = [epi]
        if self.peers:
            dual_cmd = Signal()
            quad_cmd = Signal()
            tiled = dual_cmd | quad_cmd
            split_rows = Signal(17)
            payload1 = Signal(self.addr_width)
            scale_offset = Signal(32)
            enabled = [Const(1), tiled] + [quad_cmd] * (self.tiles - 2)
            # All enabled tiles validate in lockstep. A single invalid
            # descriptor must prevent every reader from issuing.
            error = self.stream.local_error
            for i, (peer, reader) in enumerate(self.peers, 1):
                cross = self.crossings.get(i)
                ep = cross.epi if cross else Epilogue(self.params)
                streams.append(peer)
                epis.append(ep)
                error = Mux(enabled[i] & (peer.local_error != Status.OK),
                            peer.local_error, error)
                # What joins the tile's stream, reader and epilogue. A
                # tile in a multi-SLR image connects it inside its own
                # hierarchy (``SlrTile``), so that no net of the tile's
                # own leaves it.
                wiring = [
                    peer.mem_rreq.connect(reader.rreq),
                    reader.presp.connect(peer.mem_rresp),
                    reader.mresp.connect(peer.mem_sresp),
                    reader.pair_en.eq(peer.pair_ok),
                    reader.triple_en.eq(peer.triple_ok),
                    peer.segs.connect(ep.sink),
                    ep.start.eq(peer.start_ok),
                ]
                if self.mm_starvation_counters:
                    wiring += [
                        peer.dma_beat.eq(self.stream.dma_beat),
                        peer.payload_request.eq(reader.payload_request),
                        peer.scale_request.eq(reader.scale_request),
                    ]
                if not self.slr_split:
                    m.d.comb += wiring
                if cross is None:
                    if self.slr_split:
                        setattr(m.submodules, f'tile{i}',
                                SlrTile(peer, reader, ep, domain=f'tile{i}',
                                        wiring=wiring))
                    else:
                        setattr(m.submodules, f'stream{i}', peer)
                        setattr(m.submodules, f'sreader{i}', reader)
                        setattr(m.submodules, f'epi{i}', ep)
                    core_arb.add(reader.bus)
                    m.d.comb += [
                        peer.act_wr.valid.eq(self.stream.act_wr.valid),
                        peer.act_wr.bits.eq(self.stream.act_wr.bits),
                        peer.mirror_commit.eq(self.stream.actram.commit),
                        peer.act_fill_busy.eq(self.stream.act_fill_busy),
                    ]
                else:
                    # Across the SLR boundary everything but the offer's
                    # valid goes through the crossing's registers.
                    setattr(m.submodules, f'tile{i}',
                            SlrTile(peer, reader, ep, domain=f'tile{i}',
                                    wiring=wiring))
                    setattr(m.submodules, f'crossing{i}', cross)
                    core_arb.add(cross.scale_bus)
                    m.d.comb += [
                        peer.sink.bits.fmt.eq(cross.offer.fmt),
                        peer.sink.bits.k.eq(cross.offer.k),
                        peer.sink.bits.rows.eq(cross.offer.rows),
                        peer.sink.bits.p_base.eq(cross.offer.p_base),
                        peer.sink.bits.m_base.eq(cross.offer.m_base),
                        ep.rows.eq(cross.offer.rows),
                        ep.r_base.eq(cross.r_base),
                    ]
            if self.slr_split:
                # The verdict on an offer is every tile's check, and the
                # tiles are in two SLRs: the core registers it once all
                # enabled tiles are in CHK and holds it until they fire,
                # and every stream takes it through a register of its
                # own (``StreamGemv.accept_slice``). The tiles then fire
                # together a few cycles later than in one SLR, on the
                # same verdict.
                verdict = Signal()
                error_r = Signal(Status)
                # Every enabled tile is in CHK (a disabled one never
                # leaves IDLE).
                checking = Const(1)
                for enable, s in zip(enabled, streams):
                    checking = checking & (~enable | s.checking)
                firing = Cat(s.sink.fire for s in streams).any()
                m.d.sync += [
                    verdict.eq(checking & ~firing),
                    error_r.eq(error),
                ]
                for stream in streams:
                    m.d.comb += [
                        stream.peer_error.eq(error_r),
                        stream.verdict.eq(verdict),
                    ]
            else:
                for stream in streams:
                    m.d.comb += stream.peer_error.eq(error)
        # Abort withdraws valid permanently until recovery. Cancel only
        # unchecked offers. Accepted streams must drain their readers.
        for stream in streams:
            m.d.comb += stream.cancel_offer.eq(self.halt)

        actload = m.submodules.actload = ActLoader(self.params)
        vector = m.submodules.vector = VectorUnit(self.params)
        vbuild = m.submodules.vbuild = VBuildUnit(self.params)

        # Results retire only after the per-lane epilogue drains to TMEM.
        m.d.comb += [
            self.stream.segs.connect(epi.sink),
            epi.start.eq(self.stream.sink.fire & self.stream.start_ok),
        ]

        # Activation loading and streaming compute never overlap.
        # G3 (2026-11-15): two writers share the ACT RAM port -- the
        # ActLoader (staged SQUANTIZE) and the vector unit's direct
        # per-segment record (VEC_QUANT_ACT). Under the serialized
        # emission each sits behind its own WAIT, so both valid at
        # once is an illegal state; the mux is nevertheless a
        # priority mux (ActLoader first) with the ready routed to the
        # granted source, not an assumption -- the core tests watch
        # the exclusion.
        m.d.comb += [
            self.stream.act_wr.valid.eq(actload.act_wr.valid
                                        | vector.act_wr.valid),
            self.stream.act_wr.bits.seg.eq(
                Mux(actload.act_wr.valid, actload.act_wr.bits.seg,
                    vector.act_wr.bits.seg)),
            self.stream.act_wr.bits.quants.eq(
                Mux(actload.act_wr.valid, actload.act_wr.bits.quants,
                    vector.act_wr.bits.quants)),
            self.stream.act_wr.bits.s_act.eq(
                Mux(actload.act_wr.valid, actload.act_wr.bits.s_act,
                    vector.act_wr.bits.s_act)),
            self.stream.act_wr.bits.sum_a.eq(
                Mux(actload.act_wr.valid, actload.act_wr.bits.sum_a,
                    vector.act_wr.bits.sum_a)),
            actload.act_wr.ready.eq(self.stream.act_wr.ready),
            vector.act_wr.ready.eq(self.stream.act_wr.ready
                                   & ~actload.act_wr.valid),
        ]

        cur_rows = Signal(self.rows_bits)
        cur_r_base = Signal(self.tmem_addr_width)
        m.d.comb += [epi.rows.eq(cur_rows), epi.r_base.eq(cur_r_base)]

        #
        # TMEM port arbitration. Reads: the DMA store reader, the
        # activation loader, the vector unit, and
        # the V-window builder share the single request/response
        # channel round-robin, with the owner tag routing the
        # response back. Writes: the DMA fill, the epilogue's result
        # drain, the vector unit's result beats, and the V-window
        # tile drain share the write channel.
        #
        # P2a split TMEM (2026-11-03): with two clusters every channel
        # doubles -- each beat self-routes by its own address's top
        # bit into its cluster's arbiters, and traffic in different
        # clusters issues concurrently (the maintenance staging in
        # the upper half then runs off the attention chains'
        # lower-half ports entirely). Reads keep the historical
        # single-outstanding discipline per master: the in-flight
        # guard below holds a master's next request until its
        # response fires (the same serialization today's single
        # response slot enforced globally), so a store straddling the
        # cluster boundary cannot reorder its W beats. Lists confined
        # to one cluster observe the historical arbitration bit for
        # bit -- cluster A's arbiters and guard degrade to exactly
        # the standing behavior.
        #
        rreqs = [
            dma.rreq, actload.tmem_rreq, vector.tmem_rreq, vbuild.tmem_rreq
        ]
        rresps = [
            dma.rresp, actload.tmem_rresp, vector.tmem_rresp, vbuild.tmem_rresp
        ]
        wreqs = [dma.tmem_w, epi.tmem_w, vector.tmem_w, vbuild.tmem_w]

        n_r = len(rreqs)
        # A tile in another SLR writes TMEM through its crossing's queue.
        wreqs.extend(self.crossings[i].tmem_w if i in self.crossings else ep.tmem_w
                     for i, ep in enumerate(epis[1:], 1))
        n_w = len(wreqs)

        def rot(rr, q, n):
            """Rotate past ``n`` requesters without a width wrap."""
            v = rr + q
            return Mux(v >= n, v - n, v)

        if self.tmem_clusters == 1:
            r_valid = Array([r.valid for r in rreqs])
            r_addr = Array([r.bits.addr for r in rreqs])

            r_rr = Signal(range(n_r), name='r_rr')
            r_found = Signal()
            r_sel = Signal(range(n_r))
            for q in reversed(range(n_r)):
                idx = rot(r_rr, q, n_r)
                with m.If(r_valid[idx]):
                    m.d.comb += [r_found.eq(1), r_sel.eq(idx)]

            r_owner = Signal(range(n_r))
            m.d.comb += [
                tmem.rreq.valid.eq(r_found),
                tmem.rreq.bits.addr.eq(r_addr[r_sel]),
            ]
            for i, r in enumerate(rreqs):
                m.d.comb += r.ready.eq(tmem.rreq.ready & r_found
                                       & (r_sel == i))
            with m.If(tmem.rreq.fire):
                m.d.sync += [r_owner.eq(r_sel), r_rr.eq(rot(r_sel, 1, n_r))]

            rresp_ready = Const(0)
            for i, r in enumerate(rresps):
                m.d.comb += [
                    r.valid.eq(tmem.rresp.valid & (r_owner == i)),
                    r.bits.data.eq(tmem.rresp.bits.data),
                ]
                rresp_ready = rresp_ready | ((r_owner == i) & r.ready)
            m.d.comb += tmem.rresp.ready.eq(rresp_ready)

            w_valid = Array([w.valid for w in wreqs])
            w_addr = Array([w.bits.addr for w in wreqs])
            w_data = Array([w.bits.data for w in wreqs])

            w_rr = Signal(range(n_w), name='w_rr')
            w_found = Signal()
            w_sel = Signal(range(n_w))
            for q in reversed(range(n_w)):
                idx = rot(w_rr, q, n_w)
                with m.If(w_valid[idx]):
                    m.d.comb += [w_found.eq(1), w_sel.eq(idx)]
            m.d.comb += [
                tmem.write.valid.eq(w_found),
                tmem.write.bits.addr.eq(w_addr[w_sel]),
                tmem.write.bits.data.eq(w_data[w_sel]),
            ]
            for i, w in enumerate(wreqs):
                m.d.comb += w.ready.eq(tmem.write.ready & w_found
                                       & (w_sel == i))
            with m.If(tmem.write.fire):
                m.d.sync += w_rr.eq(rot(w_sel, 1, n_w))
        else:
            half = self.tmem_addr_width - 1

            # Per-master in-flight guard: set on the master's request
            # fire, cleared on its response fire. The arbiter gate
            # clears combinationally (the historical slot's
            # ``~pending | rresp.fire`` shape), so a master's
            # back-to-back request stream refills in the response's
            # fire cycle exactly as the single-channel slot allowed.
            m_rd_pend = [Signal(name=f'm{i}_rd_pend') for i in range(n_r)]
            m_resp_fire = [
                rresps[i].valid & rresps[i].ready for i in range(n_r)
            ]

            def build_write_arb(tw, tag, sel):
                """One cluster's write arbiter; returns the per-master
                ready terms."""
                w_valid = Array([
                    wreqs[i].valid
                    & (wreqs[i].bits.addr[half] == sel) for i in range(n_w)
                ])
                w_addr = Array([w.bits.addr for w in wreqs])
                w_data = Array([w.bits.data for w in wreqs])

                w_rr = Signal(range(n_w), name=f'w_rr_{tag}')
                w_found = Signal(name=f'w_found_{tag}')
                w_sel = Signal(range(n_w), name=f'w_sel_{tag}')
                for q in reversed(range(n_w)):
                    idx = rot(w_rr, q, n_w)
                    with m.If(w_valid[idx]):
                        m.d.comb += [w_found.eq(1), w_sel.eq(idx)]
                m.d.comb += [
                    tw.valid.eq(w_found),
                    tw.bits.addr.eq(w_addr[w_sel]),
                    tw.bits.data.eq(w_data[w_sel]),
                ]
                grants = [
                    tw.ready & w_found & (w_sel == i) for i in range(n_w)
                ]
                with m.If(tw.fire):
                    m.d.sync += w_rr.eq(rot(w_sel, 1, n_w))
                return grants

            def build_read_arb(trreq, trresp, tag, sel):
                """One cluster's read arbiter with owner routing;
                returns (per-master ready terms, per-master ownership
                terms)."""
                r_valid = Array([
                    rreqs[i].valid
                    & (~m_rd_pend[i] | m_resp_fire[i])
                    & (rreqs[i].bits.addr[half] == sel) for i in range(n_r)
                ])
                r_addr = Array([r.bits.addr for r in rreqs])

                r_rr = Signal(range(n_r), name=f'r_rr_{tag}')
                r_found = Signal(name=f'r_found_{tag}')
                r_sel = Signal(range(n_r))
                for q in reversed(range(n_r)):
                    idx = rot(r_rr, q, n_r)
                    with m.If(r_valid[idx]):
                        m.d.comb += [r_found.eq(1), r_sel.eq(idx)]

                r_owner = Signal(range(n_r), name=f'r_owner_{tag}')
                m.d.comb += [
                    trreq.valid.eq(r_found),
                    trreq.bits.addr.eq(r_addr[r_sel]),
                ]
                grants = [
                    trreq.ready & r_found & (r_sel == i) for i in range(n_r)
                ]
                with m.If(trreq.fire):
                    m.d.sync += [
                        r_owner.eq(r_sel),
                        r_rr.eq(rot(r_sel, 1, n_r))
                    ]

                owns = [trresp.valid & (r_owner == i) for i in range(n_r)]
                rresp_ready = Const(0)
                for i, r in enumerate(rresps):
                    rresp_ready = rresp_ready | ((r_owner == i) & r.ready)
                m.d.comb += trresp.ready.eq(rresp_ready)
                return grants, owns

            w_grants_a = build_write_arb(tmem.write, 'a', 0)
            r_grants_a, r_owns_a = build_read_arb(tmem.rreq, tmem.rresp, 'a',
                                                  0)
            w_grants_b = build_write_arb(tmem.write_b, 'b', 1)
            r_grants_b, r_owns_b = build_read_arb(tmem.rreq_b, tmem.rresp_b,
                                                  'b', 1)

            for i, w in enumerate(wreqs):
                m.d.comb += w.ready.eq(w_grants_a[i] | w_grants_b[i])
            for i, r in enumerate(rreqs):
                m.d.comb += r.ready.eq(r_grants_a[i] | r_grants_b[i])
            for i, r in enumerate(rresps):
                m.d.comb += [
                    r.valid.eq(r_owns_a[i] | r_owns_b[i]),
                    r.bits.data.eq(
                        Mux(r_owns_a[i], tmem.rresp.bits.data,
                            tmem.rresp_b.bits.data)),
                ]

            # The guard: a master's response fires exactly once (its
            # valid comes from the one cluster owning its outstanding
            # request). The set dominates the clear so a same-cycle
            # refill leaves the new request outstanding.
            for i, r in enumerate(rresps):
                with m.If(m_resp_fire[i]):
                    m.d.sync += m_rd_pend[i].eq(0)
            for i, r in enumerate(rreqs):
                with m.If(r.fire):
                    m.d.sync += m_rd_pend[i].eq(1)

        cmd_q = m.submodules.cmd_q = Queue(self.cmd_queue_depth,
                                           Command,
                                           self.params,
                                           flow=False)
        m.d.comb += self.cmd.connect(cmd_q.enq)

        evt_reg = Signal(self.n_events)

        cur_evt = Signal(self.evt_bits)
        cur_seq = Signal(self.seq_bits)
        cur_dma = DmaDescriptor(self.params)
        cur_fmt = Signal(Format)
        cur_vec_op = Signal(VecOp)
        cur_k = Signal(self.lg_act_k + 1)
        cur_ps_base = Signal(self.addr_width)
        cur_pl_beats = Signal(5)
        cur_early_weights = Signal()
        cur_a_base = Signal(self.tmem_addr_width)
        cur_m_base = Signal(self.tmem_addr_width)
        # The vector unit's verdict on the latched command: its
        # validation (``VectorUnit.decode_descriptor``) evaluated on the
        # queued command in FETCH and registered with the fields it
        # checks. The unit's accept predicate resets its op state, a
        # synchronous reset with thousands of loads; with the verdict
        # presented through ``prevalidated`` that predicate is the
        # unit's state and the sink handshake, not ``k``'s arithmetic.
        cur_vec_bad = Signal()
        cur_vec_status = Signal(Status)

        is_load = cur_opcode == Opcode.LOAD_2D
        is_store = cur_opcode == Opcode.STORE_2D
        is_dma = is_load | is_store
        is_wait = cur_opcode == Opcode.WAIT
        is_signal = cur_opcode == Opcode.SIGNAL
        is_end = cur_opcode == Opcode.END
        is_vector = (cur_opcode == Opcode.VECTOR) \
            | (cur_opcode == Opcode.REDUCE)
        is_vbuild = cur_opcode == Opcode.VBUILD
        is_smatmul = cur_opcode == Opcode.SMATMUL
        is_actload = cur_opcode == Opcode.SQUANTIZE

        # A vector command must name a sub-operation of its own class;
        # reserved sub-op encodings match neither set.
        vec_elem = Signal()
        vec_rdc = Signal()
        m.d.comb += [
            vec_elem.eq(Cat(cur_vec_op == op for op in VEC_ELEMENTWISE).any()),
            vec_rdc.eq(Cat(cur_vec_op == op for op in VEC_REDUCTIONS).any()),
        ]
        vec_cls_ok = Mux(cur_opcode == Opcode.VECTOR, vec_elem, vec_rdc)

        evt_hit = evt_reg.bit_select(cur_evt, 1)

        # The result region must be beat aligned with room for every
        # row's FP32 word; its padded end must stay inside TMEM.
        r_bytes = cur_rows << 2
        r_end = (cur_r_base +
                 ((r_bytes +
                   (self.beat_bytes - 1)) >> self.lg_beat << self.lg_beat))
        r_ok = (cur_r_base[:self.lg_beat] == 0) \
            & (r_end <= self.tmem_bytes)
        # A tiled payload cannot be read as a single linear weight buffer.
        tile_mode_bad = Signal()
        r_ok = r_ok & ~tile_mode_bad

        #
        if self.peers:
            bank = self.stream.read_topology.payload_regions[1]
            # Validate before narrowing any offset to a descriptor field.
            last_row = Mux(quad_cmd, 3 * split_rows, split_rows)
            last_scale = cur_dma.dram_stride + Mux(
                quad_cmd, 3 * scale_offset, scale_offset)
            split_ok = ((cur_fmt == Format.Q8_0) & (split_rows > 0)
                        & (last_row < cur_rows) & ~last_scale[self.addr_width:].any()
                        & (cur_dma.dram_addr >= bank.start)
                        & (cur_dma.dram_addr < bank.end)
                        & (payload1 >= bank.start) & (payload1 < bank.end))
            r_ok = r_ok & (~tiled | split_ok)
        # Engine result plumbing. Each engine completes its commands in
        # acceptance order; a done pulse pairs the engine's status with
        # the event of its oldest uncompleted accept and sets that
        # event at completion time.
        #
        n_slots = self.cmd_queue_depth

        sources = ENGINE_SOURCES + (Source.STREAM, )

        evt_qs = []
        res_qs = []
        for _ in sources:
            evt_q = Queue(n_slots, Record,
                          [('evt', self.evt_bits, Direction.FANOUT)])
            res_q = Queue(n_slots,
                          Record,
                          [('status', Shape.cast(Status), Direction.FANOUT),
                           ('evt', self.evt_bits, Direction.FANOUT)],
                          flow=False)
            evt_qs.append(evt_q)
            res_qs.append(res_q)
        (dma_evt_q, act_evt_q, vec_evt_q, vb_evt_q, sm_evt_q) = evt_qs
        (dma_res_q, act_res_q, vec_res_q, vb_res_q, sm_res_q) = res_qs
        qnames = ('dma_evt_q', 'act_evt_q', 'vec_evt_q', 'vb_evt_q',
                  'sm_evt_q', 'dma_res_q', 'act_res_q', 'vec_res_q',
                  'vb_res_q', 'sm_res_q')
        for name, q in zip(qnames, evt_qs + res_qs):
            setattr(m.submodules, name, q)

        sm_bus_err = Signal()
        bus_error = self.sreader.err
        stream_active = self.stream.active
        epi_active = epi.active
        offer_ok = epi.ready
        finished = epi.done
        if self.peers:
            # A tile's signal as the core reads it: through the registers
            # of its crossing for a tile in another SLR, its status
            # registered and its done held until its TMEM writes land.
            def tile_status(index, part, name, crossing_name=None):
                cross = self.crossings.get(index)
                if cross is not None:
                    return getattr(cross, crossing_name or name)
                return getattr(part, name)

            # Commands retire once, even when the faster tile finishes
            # before the other begins its last burst. Keep the mask across
            # FETCH, which can already be decoding the following command.
            pending = Signal(self.tiles)
            remaining = pending & ~Cat(
                tile_status(i, ep, 'done') for i, ep in enumerate(epis))
            with m.If(self.stream.start_ok):
                m.d.sync += pending.eq(Cat(enabled))
            with m.Else():
                m.d.sync += pending.eq(remaining)
            finished = pending.any() & ~remaining.any()
            for i, (_, reader) in enumerate(self.peers, 1):
                bus_error = bus_error | (pending[i] & reader.err)
            stream_active = Cat(
                tile_status(i, s, 'active')
                for i, s in enumerate(streams)).any()
            epi_active = Cat(
                tile_status(i, ep, 'active', 'epi_active')
                for i, ep in enumerate(epis)).any()
            # Hold the offer through CHK unless halt withdraws it.
            offering = Signal()
            offer_ok = offering | (~stream_active & ~pending.any()
                                   & Cat(tile_status(i, ep, 'ready')
                                         for i, ep in enumerate(epis)).all())
            with m.If(self.stream.sink.valid):
                m.d.sync += offering.eq(~self.stream.sink.fire)
        with m.If(self.stream.sink.fire & self.stream.start_ok):
            m.d.sync += sm_bus_err.eq(0)
        with m.Elif(bus_error):
            m.d.sync += sm_bus_err.eq(1)
        sm_bad = self.stream.done & (self.stream.status != Status.OK)
        sm_status = Mux(
            sm_bad, self.stream.status,
            Mux(sm_bus_err | bus_error, Status.DMA_ERROR, epi.status))
        sm_done = sm_bad | finished

        m.d.comb += [
            dma_evt_q.enq.valid.eq(dma.sink.fire),
            dma_evt_q.enq.bits.evt.eq(cur_evt),
            act_evt_q.enq.valid.eq(actload.sink.fire),
            act_evt_q.enq.bits.evt.eq(cur_evt),
            vec_evt_q.enq.valid.eq(vector.sink.fire),
            vec_evt_q.enq.bits.evt.eq(cur_evt),
            vb_evt_q.enq.valid.eq(vbuild.sink.fire),
            vb_evt_q.enq.bits.evt.eq(cur_evt),
            dma_evt_q.deq.ready.eq(dma.done),
            act_evt_q.deq.ready.eq(actload.done),
            vec_evt_q.deq.ready.eq(vector.done),
            vb_evt_q.deq.ready.eq(vbuild.done),
            dma_res_q.enq.valid.eq(dma.done),
            dma_res_q.enq.bits.status.eq(dma.status),
            dma_res_q.enq.bits.evt.eq(dma_evt_q.deq.bits.evt),
            act_res_q.enq.valid.eq(actload.done),
            act_res_q.enq.bits.status.eq(actload.status),
            act_res_q.enq.bits.evt.eq(act_evt_q.deq.bits.evt),
            vec_res_q.enq.valid.eq(vector.done),
            vec_res_q.enq.bits.status.eq(vector.status),
            vec_res_q.enq.bits.evt.eq(vec_evt_q.deq.bits.evt),
            vb_res_q.enq.valid.eq(vbuild.done),
            vb_res_q.enq.bits.status.eq(vbuild.status),
            vb_res_q.enq.bits.evt.eq(vb_evt_q.deq.bits.evt),
        ]
        m.d.comb += [
            sm_evt_q.enq.valid.eq(self.stream.sink.fire),
            sm_evt_q.enq.bits.evt.eq(cur_evt),
            sm_evt_q.deq.ready.eq(sm_done),
            sm_res_q.enq.valid.eq(sm_done),
            sm_res_q.enq.bits.status.eq(sm_status),
            sm_res_q.enq.bits.evt.eq(sm_evt_q.deq.bits.evt),
        ]
        for q in res_qs:
            with m.If(q.enq.fire):
                m.d.sync += evt_reg.bit_select(q.enq.bits.evt, 1).eq(1)

        # A completion can land (setting its event) in the very cycle a
        # WAIT retires on the SAME event's already-high level: the
        # completion's set is newer than the level the WAIT consumed
        # (``evt_hit`` sampled the pre-edge value), so the set must
        # survive the WAIT's clear. Without this term the lexically
        # later clear drops the simultaneous set -- the completion is
        # done, nobody re-sets the event, and the completion's own
        # consumer WAIT deadlocks (the S3 0x4-staging board WATCHDOG,
        # reproduced deterministically in the deployed-twin rtlsim and
        # pinned by the core-level faildump replay).
        evt_set_now = Const(0)
        for q in res_qs:
            evt_set_now = evt_set_now \
                | (q.enq.fire & (q.enq.bits.evt == cur_evt))

        # Indexed by source value; the issue source never consults
        # these.
        res_by_source = dict(zip(sources, res_qs))
        res_valid_arr = Array(
            res_by_source[src].deq.valid if src in res_by_source else Const(0)
            for src in Source)
        res_status_arr = Array(res_by_source[src].deq.bits.status if src in
                               res_by_source else Const(0, Shape.cast(Status))
                               for src in Source)

        #
        # In-order completion tracker. Every issued command occupies
        # one slot until its completion record fires on ``resp``.
        # Slots resolved at issue carry their own status; an engine
        # slot resolves when its engine's oldest result is available.
        #
        n = n_slots
        ent_valid = Signal(n)
        ent_resolved = Signal(n)
        ent_is_end = Signal(n)
        ent_engine = [Signal(Source, name=f'ent_eng_{i}') for i in range(n)]
        ent_seq = [
            Signal(self.seq_bits, name=f'ent_seq_{i}') for i in range(n)
        ]
        ent_status = [Signal(Status, name=f'ent_status_{i}') for i in range(n)]

        seq_arr = Array(ent_seq)
        status_arr = Array(ent_status)
        eng_arr = Array(ent_engine)
        end_arr = Array(ent_is_end)

        head = Signal(range(n))
        tail = Signal(range(n))
        count = Signal(range(n + 1))

        def advance(ptr):
            return Mux(ptr == n - 1, 0, ptr + 1)

        push = Signal()
        push_resolved = Signal()
        push_is_end = Signal()
        push_engine = Signal(Source)
        push_status = Signal(Status)

        with m.If(push):
            m.d.sync += [
                ent_valid.bit_select(tail, 1).eq(1),
                ent_resolved.bit_select(tail, 1).eq(push_resolved),
                ent_is_end.bit_select(tail, 1).eq(push_is_end),
                tail.eq(advance(tail)),
            ]
            for i in range(n):
                with m.If(tail == i):
                    m.d.sync += [
                        ent_seq[i].eq(cur_seq),
                        ent_status[i].eq(push_status),
                        ent_engine[i].eq(push_engine),
                    ]

        head_engine = eng_arr[head]
        head_ready = Signal()
        head_status = Signal(Status)
        with m.If(head_engine == Source.ISSUE):
            m.d.comb += [
                head_ready.eq(ent_resolved.bit_select(head, 1)),
                head_status.eq(status_arr[head]),
            ]
        with m.Else():
            m.d.comb += [
                head_ready.eq(res_valid_arr[head_engine]),
                head_status.eq(res_status_arr[head_engine]),
            ]

        do_pop = self.resp.fire
        with m.If(do_pop):
            m.d.sync += [
                ent_valid.bit_select(head, 1).eq(0),
                head.eq(advance(head)),
                self.cmds_done.eq(self.cmds_done + 1),
            ]
            with m.If(end_arr[head]):
                m.d.sync += self.done.eq(1)

        with m.If(push & ~do_pop):
            m.d.sync += count.eq(count + 1)
        with m.Elif(do_pop & ~push):
            m.d.sync += count.eq(count - 1)

        m.d.comb += [
            self.resp.valid.eq((count != 0) & head_ready),
            self.resp.bits.seq.eq(seq_arr[head]),
            self.resp.bits.status.eq(head_status),
        ]
        # Popping an engine slot releases its engine's result.
        for e, res_q in zip(sources, res_qs):
            m.d.comb += res_q.deq.ready.eq(do_pop & (head_engine == e))

        #
        # Command issue. FETCH gates on tracker space; EXEC acts on
        # the latched command. WAIT blocks here until its event is
        # set; engine commands hold until their engine accepts.
        #
        with m.FSM() as fsm:
            with m.State('FETCH'):
                with m.If(~self.halt):
                    m.d.comb += cmd_q.deq.ready.eq(count != n)
                    with m.If(cmd_q.deq.fire):
                        deq = cmd_q.deq.bits
                        mode = deq.w_stride[10:]
                        dual = mode == (SG1_DUAL_FLAG >> 10)
                        quad = mode == (SG1_QUAD_FLAG >> 10)
                        wants_tiles = (deq.w_stride & (SG1_DUAL_FLAG | SG1_QUAD_FLAG)).any()
                        supported = ((dual & Const(self.tiles >= 2))
                                     | (quad & Const(self.tiles == 4)))
                        m.d.sync += tile_mode_bad.eq(wants_tiles & ~supported)
                        if self.peers:
                            rows, scale = sg1_tile_offsets(deq.w_stride[:10], deq.k)
                            if self.tiles == 4:
                                m.d.sync += quad_cmd.eq(quad)
                            m.d.sync += [
                                dual_cmd.eq(dual),
                                split_rows.eq(rows),
                                payload1.eq(deq.w_base),
                                scale_offset.eq(scale),
                            ]
                            # The tiles across the SLR boundary take their
                            # part of the command from registers, loaded
                            # now alongside the core's own fields.
                            for cross in self.crossings.values():
                                m.d.sync += cross.load(
                                    deq, quad=quad, tiles=self.tiles)
                        # The fields EXEC presents to the vector unit,
                        # at the widths they are latched in.
                        vec_decoded = vector.decode_descriptor(
                            deq.vec_op,
                            deq.k[:len(cur_k)],
                            deq.rows[:len(cur_rows)],
                            deq.a_base[:len(cur_a_base)],
                            deq.m_base[:len(cur_m_base)],
                            deq.r_base[:len(cur_r_base)])
                        m.d.sync += [
                            cur_vec_bad.eq(vec_decoded.shape_bad
                                           | vec_decoded.align_bad
                                           | vec_decoded.range_bad),
                            cur_vec_status.eq(
                                Mux(vec_decoded.shape_bad, Status.BAD_SHAPE,
                                    Mux(vec_decoded.align_bad,
                                        Status.BAD_ALIGN,
                                        Status.BAD_RANGE))),
                            cur_opcode.eq(deq.opcode),
                            cur_evt.eq(deq.evt),
                            cur_seq.eq(deq.seq),
                            cur_fmt.eq(deq.fmt),
                            cur_vec_op.eq(deq.vec_op),
                            cur_k.eq(deq.k),
                            cur_rows.eq(deq.rows),
                            cur_r_base.eq(deq.r_base),
                            cur_ps_base.eq(
                                Mux(
                                    deq.w_stride[5:] == (SG1_STRIPE_FLAG >> 5),
                                    Mux(deq.w_base == 0, 0x80000000,
                                        deq.w_base), 0)),
                            cur_pl_beats.eq(deq.w_stride),
                            cur_early_weights.eq(
                                Const(self.act_banks == 2)
                                & (deq.w_stride == PV_EARLY_WEIGHTS_FLAG)
                                & (deq.fmt == Format.Q8_0) & (deq.k == 64)
                                & (deq.rows == 128)),
                            cur_a_base.eq(deq.a_base),
                            cur_m_base.eq(deq.m_base),
                        ]
                        for name in DMA_DESC_FIELDS:
                            m.d.sync += getattr(cur_dma,
                                                name).eq(getattr(deq, name))
                        m.next = 'EXEC'

            with m.State('EXEC'):
                with m.If(~self.halt):
                    with m.If(is_signal):
                        m.d.comb += [
                            push.eq(1),
                            push_resolved.eq(1),
                            push_engine.eq(Source.ISSUE),
                            push_status.eq(Status.OK),
                        ]
                        m.d.sync += evt_reg.bit_select(cur_evt, 1).eq(1)
                        m.next = 'FETCH'

                    with m.Elif(is_wait):
                        with m.If(evt_hit):
                            m.d.comb += [
                                push.eq(1),
                                push_resolved.eq(1),
                                push_engine.eq(Source.ISSUE),
                                push_status.eq(Status.OK),
                            ]
                            # Clear the consumed level, but keep a
                            # completion that sets this same event in
                            # THIS cycle alive (see evt_set_now above).
                            m.d.sync += evt_reg.bit_select(cur_evt,
                                                           1).eq(evt_set_now)
                            m.next = 'FETCH'

                    with m.Elif(is_end):
                        m.d.comb += [
                            push.eq(1),
                            push_resolved.eq(1),
                            push_is_end.eq(1),
                            push_engine.eq(Source.ISSUE),
                            push_status.eq(Status.OK),
                        ]
                        m.next = 'HALT'

                    with m.Elif(is_dma):
                        with m.If(dma.sink.fire):
                            m.d.comb += [
                                push.eq(1),
                                push_engine.eq(Source.DMA)
                            ]
                            m.next = 'FETCH'

                    with m.Elif(is_actload):
                        with m.If(actload.sink.fire):
                            m.d.comb += [
                                push.eq(1),
                                push_engine.eq(Source.ACT)
                            ]
                            m.next = 'FETCH'

                    with m.Elif(is_smatmul):
                        # Same issue-time result-region contract as
                        # MATMUL; shape/align/range rejection is the
                        # stream engine's own accept-time check and
                        # completes at its reject pulse.
                        with m.If(~r_ok):
                            m.d.comb += [
                                push.eq(1),
                                push_resolved.eq(1),
                                push_engine.eq(Source.ISSUE),
                                push_status.eq(Status.BAD_SHAPE),
                            ]
                            m.d.sync += evt_reg.bit_select(cur_evt, 1).eq(1)
                            m.next = 'FETCH'
                        with m.Elif(self.stream.sink.fire):
                            m.d.comb += [
                                push.eq(1),
                                push_engine.eq(Source.STREAM)
                            ]
                            m.next = 'FETCH'

                    with m.Elif(is_vector):
                        # A sub-operation from the other opcode class (or a
                        # reserved encoding) completes at issue without
                        # disturbing the engine.
                        with m.If(~vec_cls_ok):
                            m.d.comb += [
                                push.eq(1),
                                push_resolved.eq(1),
                                push_engine.eq(Source.ISSUE),
                                push_status.eq(Status.BAD_SHAPE),
                            ]
                            m.d.sync += evt_reg.bit_select(cur_evt, 1).eq(1)
                            m.next = 'FETCH'
                        with m.Elif(vector.sink.fire):
                            m.d.comb += [
                                push.eq(1),
                                push_engine.eq(Source.VEC)
                            ]
                            m.next = 'FETCH'

                    with m.Elif(is_vbuild):
                        with m.If(vbuild.sink.fire):
                            m.d.comb += [
                                push.eq(1),
                                push_engine.eq(Source.VBUILD)
                            ]
                            m.next = 'FETCH'

                    with m.Else():
                        m.d.comb += [
                            push.eq(1),
                            push_resolved.eq(1),
                            push_engine.eq(Source.ISSUE),
                            push_status.eq(Status.BAD_OPCODE),
                        ]
                        m.next = 'FETCH'

            with m.State('HALT'):
                pass

        # Hold offers until accepted, after the prior stream and result drain.
        #
        # P2a banked ACT (2026-11-03): with two ACT banks the loader
        # fills the bank no stream command is reading, so the loader
        # may be offered while a stream command runs and no longer
        # needs the epilogue drained (it reads TMEM image regions and
        # writes ACT RAM only -- no path couples it to the epilogue;
        # the old terms were the phase-C single-RAM exclusions). The
        # stream accept keeps both its terms: ``epi.ready`` (the
        # epilogue stays a single tile context) and
        # ``~actload.active`` (the bank-commit invariant -- an
        # illegal list stalls rather than tearing a bank).
        if self.act_banks == 1:
            act_offer_ok = ~self.stream.active
            act_epi_ok = epi.ready
        else:
            act_offer_ok = Const(1)
            act_epi_ok = Const(1)
        # G3: the direct-quant (VEC_QUANT_ACT) fill's ownership of the
        # ACT port, latched at the vector command's accept from the
        # offered op (a later non-quant vector command clears it; a
        # rejected one never activates the unit, so the stale bit is
        # inert). The stream accept's bank-commit invariant extends to
        # this second writer: a direct fill still in flight at accept
        # stalls the accept instead of tearing a bank, exactly like an
        # ActLoader fill.
        vec_act_direct = Signal()
        with m.If(vector.sink.fire):
            m.d.sync += vec_act_direct.eq(
                (cur_vec_op == VecOp.VEC_QUANT_ACT)
                | (cur_vec_op == VecOp.VEC_MUL_QUANT_ACT)
                | (cur_vec_op == VecOp.VEC_NORM_QUANT_ACT))
        act_fill_busy = actload.active | (vector.active & vec_act_direct)
        m.d.comb += self.stream.act_fill_busy.eq(act_fill_busy)

        m.d.comb += self.act_wr_conflict.eq(actload.act_wr.valid
                                            & vector.act_wr.valid)
        m.d.comb += [
            vector.prevalidated.eq(1),
            vector.pre_bad.eq(cur_vec_bad),
            vector.pre_status.eq(cur_vec_status),
            dma.sink.valid.eq(fsm.ongoing('EXEC') & ~self.halt & is_dma),
            dma.sink.bits.store.eq(is_store),
            actload.sink.valid.eq(
                fsm.ongoing('EXEC') & ~self.halt & is_actload
                & act_offer_ok & act_epi_ok & ~self.stream.act_commit_pending),
            actload.sink.bits.a_base.eq(cur_a_base),
            actload.sink.bits.m_base.eq(cur_m_base),
            actload.sink.bits.k.eq(cur_k),
            vector.sink.valid.eq(
                fsm.ongoing('EXEC') & ~self.halt & is_vector
                & vec_cls_ok
                & (~self.stream.act_commit_pending
                   | ((cur_vec_op != VecOp.VEC_QUANT_ACT)
                      & (cur_vec_op != VecOp.VEC_MUL_QUANT_ACT)
                      & (cur_vec_op != VecOp.VEC_NORM_QUANT_ACT)))),
            vector.sink.bits.op.eq(cur_vec_op),
            vector.sink.bits.n.eq(cur_k),
            vector.sink.bits.rows.eq(cur_rows),
            vector.sink.bits.a_base.eq(cur_a_base),
            vector.sink.bits.b_base.eq(cur_m_base),
            vector.sink.bits.o_base.eq(cur_r_base),
            vbuild.sink.valid.eq(fsm.ongoing('EXEC') & ~self.halt & is_vbuild),
            vbuild.sink.bits.a_base.eq(cur_a_base),
            vbuild.sink.bits.r_base.eq(cur_r_base),
            vbuild.sink.bits.m_base.eq(cur_m_base),
            vbuild.sink.bits.k.eq(cur_k),
            vbuild.sink.bits.rows.eq(cur_rows),
        ]
        m.d.comb += [
            self.stream.sink.valid.eq(
                fsm.ongoing('EXEC') & ~self.halt & is_smatmul
                & r_ok & offer_ok & (~act_fill_busy | cur_early_weights)),
            self.stream.sink.bits.early_weights.eq(cur_early_weights),
            self.stream.sink.bits.fmt.eq(cur_fmt),
            self.stream.sink.bits.k.eq(cur_k),
            self.stream.sink.bits.rows.eq(cur_rows),
            self.stream.sink.bits.ps_base.eq(cur_ps_base),
            self.stream.sink.bits.pl_beats.eq(cur_pl_beats),
            self.stream.sink.bits.p_base.eq(cur_dma.dram_addr),
            self.stream.sink.bits.m_base.eq(cur_dma.dram_stride),
        ]
        for name in DMA_DESC_FIELDS:
            m.d.comb += getattr(dma.sink.bits, name).eq(getattr(cur_dma, name))

        if self.peers:
            first = self.stream.sink
            m.d.comb += [
                first.bits.rows.eq(Mux(tiled, split_rows, cur_rows)),
                epi.rows.eq(first.bits.rows),
            ]
            for i, (peer, ep) in enumerate(zip(streams[1:], epis[1:]), 1):
                # Across the SLR boundary the bits are the crossing's
                # registers, loaded at FETCH; only the valid crosses as
                # presented, into a register of the stream's own.
                if i in self.crossings:
                    m.d.comb += peer.sink.valid.eq(first.valid & enabled[i])
                    continue
                base_row = i * split_rows
                more = enabled[i + 1] if i + 1 < self.tiles else Const(0)
                m.d.comb += [
                    peer.sink.valid.eq(first.valid & enabled[i]),
                    peer.sink.bits.fmt.eq(cur_fmt),
                    peer.sink.bits.k.eq(cur_k),
                    peer.sink.bits.rows.eq(Mux(more, split_rows, cur_rows - base_row)),
                    peer.sink.bits.p_base.eq(payload1),
                    peer.sink.bits.m_base.eq(cur_dma.dram_stride + i * scale_offset),
                    ep.rows.eq(peer.sink.bits.rows),
                    ep.r_base.eq(cur_r_base + (base_row << 2)),
                ]
        # Recovery quiescence must cover the reader: the stream unit
        # only reports done after its reader responses landed and its
        # queues flushed, so ~active implies no stream reads are in
        # flight on the public master.
        m.d.comb += self.memory_idle.eq(~dma.active & ~stream_active)
        m.d.comb += self.busy.eq(
            fsm.ongoing('EXEC') | (count != 0)
            | (fsm.ongoing('FETCH') & cmd_q.deq.valid)
            | dma.active | epi_active
            | actload.active | vector.active | vbuild.active
            | stream_active)

        if self.mm_starvation_counters:
            m.d.comb += [
                self.stream.dma_beat.eq((dma_bus.r.valid & dma_bus.r.ready)
                                        | (dma_bus.w.valid & dma_bus.w.ready)),
                self.stream.payload_request.eq(self.sreader.payload_request),
                self.stream.scale_request.eq(self.sreader.scale_request),
            ]
        m.d.sync += self.cycle_count.eq(self.cycle_count + 1)

        m.d.comb += [
            self.dram_bytes.eq(dma.dram_bytes),
            self.dma_stalls.eq(dma.stall_cycles),
            self.tmem_conflicts.eq(tmem.conflicts),
            self.useful_macs.eq(self.stream.useful_macs),
            self.array_starve.eq(self.stream.starve_cycles),
            self.mm_credit_stalls.eq(self.stream.credit_stalls),
            self.mm_run_cycles.eq(self.stream.run_cycles),
            self.mm_drain_cycles.eq(self.stream.drain_cycles),
            self.epi_records.eq(epi.records),
            self.epi_active_cycles.eq(epi.active_cycles),
            self.epi_stalls.eq(epi.stall_cycles),
            self.epi_cast_ops.eq(epi.cast_ops),
            self.epi_mul_ops.eq(epi.mul_ops),
            self.epi_add_ops.eq(epi.add_ops),
            self.vb_tiles.eq(vbuild.tiles),
            self.vb_rows.eq(vbuild.rows),
            self.vb_beats.eq(vbuild.beats),
            self.vb_active_cycles.eq(vbuild.active_cycles),
            self.vb_run_cycles.eq(vbuild.run_cycles),
            self.vb_fill_cycles.eq(vbuild.fill_cycles),
            self.vb_fill_wait_cycles.eq(vbuild.fill_wait_cycles),
            self.vb_gather_cycles.eq(vbuild.gather_cycles),
            self.vb_prefetch_cycles.eq(vbuild.prefetch_cycles),
            self.vb_scale_cycles.eq(vbuild.scale_cycles),
            self.vb_quant_cycles.eq(vbuild.quant_cycles),
            self.vb_drain_cycles.eq(vbuild.drain_cycles),
            self.vb_drain_wait_cycles.eq(vbuild.drain_wait_cycles),
            self.vb_dispatch_cycles.eq(vbuild.dispatch_cycles),
            self.vb_dead_blocks.eq(vbuild.dead_blocks),
            self.vb_zero_blocks.eq(vbuild.zero_blocks),
        ]

        if self.peers:
            m.d.comb += self.useful_macs.eq(
                sum(tile_status(i, s, 'useful_macs') for i, s in enumerate(streams)))
            for field in ('records', 'cast_ops', 'mul_ops', 'add_ops'):
                m.d.comb += getattr(self, 'epi_' + field).eq(
                    sum(tile_status(i, ep, field) for i, ep in enumerate(epis)))
        return m
