"""The multi-SLR image: a tile's own reset and its register slices.

Four tiles do not fit in the SLR that holds every HBM interface
(``plans/2026-12-07-troom-v80-hbm-adoption.md``, "Four-tile timing: the
SLR boundary"), so the four-tile image keeps the shared logic and tiles
0-1 there and places tiles 2-3 in another SLR. A floorplan alone then
leaves every path between such a tile and the rest crossing the
boundary in the cycle it is decided: the HBM read data alone, straight
into the tile's block RAM, missed by 1.9 ns with no logic on it.
``slr_split`` -- the index of the first tile in the other SLR, 0 for a
single-SLR board, which keeps the netlist it had -- therefore registers
every such path, on the shared side of the boundary:

* ``SlrTile`` is one tile (its stream, reader and epilogue) in a clock
  domain of its own: the core's clock, reset by a register the tile
  holds. The core's reset crosses once, and the tile is one hierarchy,
  the unit a floorplan places in its SLR.
* ``SlrCrossing`` holds everything else that stands between such a tile
  and the shared logic.

Nothing between tiles 0..``slr_split`` - 1 and the shared logic changes
beyond their own copy of the reset.
"""

from amaranth import *
from amaranth.hdl.xfrm import DomainRenamer

from troom.abi import sg1_tile_offsets
from troom.epilogue import Epilogue
from troom.stream import StreamMatmulDesc
from troom.types import HasTRoomParams

from roomsoc.interconnect.axi.axi_full import AXIRegisterSlice
from roomsoc.interconnect.stream import Queue


class SlrTile(Elaboratable):
    """A tile with its own copy of the core reset.

    The tile is ``stream``, ``reader`` and ``epilogue``, joined by
    ``wiring``: what the core connects between the three in its own
    module for a tile that stays with it. Its logic runs in ``domain``:
    the core's clock, with ``tile_rst`` as the reset.
    ``tile_rst`` is a register of the core's own domain with a reset
    value of 1, so under the wrapper's ``ResetInserter`` it reads "the
    core's reset, or its own value": it asserts with the core's reset
    and releases a cycle after it. The tile never runs while the rest of
    the core is held (the wrapper holds the reset for ``reset_cycles``,
    two at least), and nothing can reach it in the cycle it wakes. The
    reset of every register in the tile is then a net inside the tile's
    own SLR.

    With the wiring inside, no net of the tile's own passes outside its
    module: the module is one hierarchy from the registers of the
    crossings' far side to those of their near side, and KEEP_HIERARCHY
    on its instance (troom_keep_hierarchy.sed) holds it through
    synthesis, the unit the floorplan places.
    """

    def __init__(self, stream, reader, epilogue, *, domain, wiring=()):
        self.stream = stream
        self.reader = reader
        self.epi = epilogue
        self.domain = domain
        # What joins the three, which the core connects in its own
        # module for a tile that stays with it.
        self.wiring = list(wiring)
        self.rst = Signal(reset=1, name='tile_rst')

    def elaborate(self, platform):
        m = Module()

        m.d.sync += self.rst.eq(0)
        m.domains += ClockDomain(self.domain)
        m.d.comb += [
            ClockSignal(self.domain).eq(ClockSignal('sync')),
            ResetSignal(self.domain).eq(self.rst),
            self.wiring,
        ]
        for name, part in (('stream', self.stream), ('sreader', self.reader),
                           ('epi', self.epi)):
            setattr(m.submodules, name,
                    DomainRenamer({'sync': self.domain})(part))

        return m


class SlrCrossing(Elaboratable):
    """The register slices between a tile in another SLR and the shared logic.

    The tile is ``stream``, ``reader`` and ``epi``, which the core
    reaches only through this module; ``leader`` is tile 0, whose
    activation writes and commit the tile mirrors.

    Toward the tile, every path leaves a register on the shared side:

    * ``offer`` and ``r_base``: the descriptor the core would present
      the tile in EXEC and its epilogue's ``r_base``, loaded by ``load``
      in the cycle the core latches the command, so that ``sink.bits``,
      ``rows`` and ``r_base`` cross once from flip-flops. The stream
      takes ``sink.valid``, the verdict and ``peer_error`` through
      registers of its own (``StreamGemv(accept_slice=True)``).
    * the activation writes of tile 0, its mirror commit and its fill
      flag, one cycle behind tile 0's. The tile's ActRAM takes every
      write (the banked mode) and a commit with no fill landed since
      the last is a no-op, so the tile ends with the same banks however
      late it sees the three, in the order it sees them.
    * the AXI ports: ``scale_bus``, for the shared arbiter, and
      ``aux_buses``, for the tile's HBM interfaces, each behind an
      ``AXIRegisterSlice``, so that read data lands in a register on
      this side of the boundary before it crosses.

    From the tile, every path lands in a register on the shared side
    before the core's logic reads it: ``active``, ``ready`` and
    ``epi_active``; the counters; and the TMEM writes, through a
    two-entry queue before the write arbiter (``tmem_w``), with ``done``
    held off until that queue is empty, so a command retires only once
    all of its beats are in TMEM.
    """

    def __init__(self, params, stream, reader, *, index, leader):
        HasTRoomParams.__init__(self, params)
        self.stream = stream
        self.reader = reader
        self.leader = leader
        self.index = index
        self.epi = Epilogue(params)

        self.offer = StreamMatmulDesc(params, name=f'peer{index}_offer')
        self.r_base = Signal(self.tmem_addr_width,
                             name=f'peer{index}_r_base')

        self.active = Signal(name=f'peer{index}_active')
        self.ready = Signal(name=f'peer{index}_ready')
        self.epi_active = Signal(name=f'peer{index}_epi_active')
        self.done = Signal(name=f'peer{index}_done')
        self.useful_macs = Signal(48, name=f'peer{index}_useful_macs')
        self.records = Signal(48, name=f'peer{index}_records')
        self.cast_ops = Signal(48, name=f'peer{index}_cast_ops')
        self.mul_ops = Signal(48, name=f'peer{index}_mul_ops')
        self.add_ops = Signal(48, name=f'peer{index}_add_ops')

        self.tmem_q = Queue(2, self.epi.tmem_w, flow=False)
        self.tmem_w = self.tmem_q.deq

        def slice_of(bus, name):
            return AXIRegisterSlice(addr_width=bus.addr_width,
                                    data_width=bus.data_width,
                                    id_width=bus.id_width,
                                    version=bus.version,
                                    channels=('ar', 'r'),
                                    name=name)

        self.scale = slice_of(reader.bus, f'peer{index}_scale')
        self.scale_bus = self.scale.bus
        # The slice takes the port's name: the wrapper's ports keep theirs.
        self.port_slices = [(name, bus, slice_of(bus, name))
                            for name, bus in reader.aux_buses.items()]
        self.aux_buses = {name: part.bus for name, _, part in self.port_slices}

    def load(self, deq, *, quad, tiles):
        """Statements latching this tile's part of a dequeued command:
        the descriptor the core presents it in EXEC and its epilogue's
        ``r_base``, as ``Core`` derives them for a tile that stays, from
        the command alone. ``quad`` is the command's quad flag."""
        index = self.index
        rows, scale_bytes = sg1_tile_offsets(deq.w_stride[:10], deq.k)
        split = rows[:17]
        scale = scale_bytes[:32]
        # A tile followed by an enabled one takes a whole split; the
        # last enabled one takes the rows that remain.
        more = quad if index + 1 < tiles else Const(0)
        return [
            self.offer.fmt.eq(deq.fmt),
            self.offer.k.eq(deq.k[:self.lg_act_k + 1]),
            self.offer.rows.eq(
                Mux(more, split, deq.rows[:self.rows_bits] - index * split)),
            self.offer.p_base.eq(deq.w_base),
            self.offer.m_base.eq(deq.dram_stride + index * scale),
            self.r_base.eq(deq.r_base + ((index * split) << 2)),
        ]

    def elaborate(self, platform):
        m = Module()
        stream, reader, epi = self.stream, self.reader, self.epi
        leader = self.leader

        # The activation writes, the mirror commit and the fill flag:
        # one stage, the same for the three, so the tile sees them in
        # tile 0's order.
        act_valid = Signal(name=f'peer{self.index}_act_valid')
        act_bits = Signal(len(Value.cast(stream.act_wr.bits)),
                          name=f'peer{self.index}_act_bits')
        commit_q = Signal(name=f'peer{self.index}_commit')
        fill_busy_q = Signal(name=f'peer{self.index}_fill_busy')
        m.d.sync += [
            act_valid.eq(leader.act_wr.valid),
            act_bits.eq(leader.act_wr.bits),
            commit_q.eq(leader.actram.commit),
            fill_busy_q.eq(leader.act_fill_busy),
        ]
        m.d.comb += [
            stream.act_wr.valid.eq(act_valid),
            stream.act_wr.bits.eq(act_bits),
            stream.mirror_commit.eq(commit_q),
            stream.act_fill_busy.eq(fill_busy_q),
        ]

        # The tile's status, registered before the core reads it.
        epi_done = Signal(name=f'peer{self.index}_epi_done')
        tail = Signal(name=f'peer{self.index}_tail')
        empty = self.tmem_q.count == 0
        m.d.sync += [
            self.active.eq(stream.active),
            self.ready.eq(epi.ready),
            self.epi_active.eq(epi.active),
            epi_done.eq(epi.done),
            self.useful_macs.eq(stream.useful_macs),
            self.records.eq(epi.records),
            self.cast_ops.eq(epi.cast_ops),
            self.mul_ops.eq(epi.mul_ops),
            self.add_ops.eq(epi.add_ops),
            # ``epi.done`` pulses as the last beat enters the queue:
            # remember it until the queue has emptied.
            tail.eq((tail | epi_done) & ~empty),
        ]
        m.d.comb += self.done.eq((epi_done | tail) & empty)
        m.submodules.tmem_q = self.tmem_q
        m.d.comb += epi.tmem_w.connect(self.tmem_q.enq)

        # The AXI ports.
        m.submodules.scale = self.scale
        m.d.comb += reader.bus.connect(self.scale.initiator)
        for n, (_, bus, part) in enumerate(self.port_slices):
            m.submodules[f'port{n}'] = part
            m.d.comb += bus.connect(part.initiator)

        return m
