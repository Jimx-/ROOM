"""AXI register slices: both directions registered, data and order kept."""

import random

from amaranth import *
from amaranth.utils import log2_int

from roomsoc.interconnect.axi import AXIInterface
from roomsoc.interconnect.axi.axi_full import AXIRegisterSlice
from roomsoc.interconnect.axi.common import AXIBurst

from axi_helpers import AXIResponder, run_sim


def _dut(channels, *, data_width, addr_width, id_width, name):
    m = Module()
    master = AXIInterface(data_width=data_width,
                          addr_width=addr_width,
                          id_width=id_width,
                          name=f'{name}_master')
    slave = AXIInterface(data_width=data_width,
                         addr_width=addr_width,
                         id_width=id_width,
                         name=f'{name}_slave')
    slice_ = m.submodules.slice = AXIRegisterSlice(
        data_width=data_width,
        addr_width=addr_width,
        id_width=id_width,
        channels=channels,
        name=f'{name}_slice')
    m.d.comb += [
        master.connect(slice_.initiator),
        slice_.bus.connect(slave),
    ]
    return m, master, slave


def test_valid_is_registered_and_ready_leaves_two_entries():
    """Nothing crosses in the cycle it is presented: the slave sees the
    first address a cycle after the master offers it, the master can
    offer two addresses before it must wait, and both arrive in order
    once the slave takes them."""
    m, master, slave = _dut(('ar', ),
                            data_width=32,
                            addr_width=16,
                            id_width=1,
                            name='ar')

    def process():
        yield slave.ar.ready.eq(0)
        yield master.ar.bits.addr.eq(0x100)
        yield master.ar.valid.eq(1)
        yield
        assert (yield slave.ar.valid) == 0
        assert (yield master.ar.ready) == 1
        # The first address was taken; the second follows.
        yield master.ar.bits.addr.eq(0x200)
        yield
        assert (yield slave.ar.valid) == 1
        assert (yield slave.ar.bits.addr) == 0x100
        assert (yield master.ar.ready) == 1
        yield
        # The second address went into the skid entry: no room for a third.
        assert (yield master.ar.ready) == 0
        assert (yield slave.ar.bits.addr) == 0x100
        yield master.ar.valid.eq(0)
        yield slave.ar.ready.eq(1)
        yield
        assert (yield master.ar.ready) == 0
        yield
        assert (yield slave.ar.valid) == 1
        assert (yield slave.ar.bits.addr) == 0x200
        assert (yield master.ar.ready) == 1
        yield
        yield
        assert (yield slave.ar.valid) == 0

    run_sim(m, process)


def _read(bus, addr, beats, rng):
    """One INCR read of ``beats`` 8-byte words with gaps on both handshakes;
    returns the data words in order."""
    size = log2_int(8)
    yield bus.ar.bits.addr.eq(addr)
    yield bus.ar.bits.size.eq(size)
    yield bus.ar.bits.len.eq(beats - 1)
    yield bus.ar.bits.burst.eq(AXIBurst.INCR)
    yield bus.ar.bits.id.eq(0)
    yield bus.r.ready.eq(0)
    for _ in range(rng.randrange(3)):
        yield
    yield bus.ar.valid.eq(1)
    yield
    while not (yield bus.ar.ready):
        yield
    yield bus.ar.valid.eq(0)

    data = []
    while len(data) < beats:
        if (yield bus.r.ready) and (yield bus.r.valid):
            assert (yield bus.r.bits.last) == (len(data) == beats - 1)
            data.append((yield bus.r.bits.data))
        yield bus.r.ready.eq(rng.random() < 0.75)
        yield
    yield bus.r.ready.eq(0)
    return data


def _write(bus, addr, data, rng):
    yield bus.aw.bits.addr.eq(addr)
    yield bus.aw.bits.size.eq(log2_int(8))
    yield bus.aw.bits.len.eq(len(data) - 1)
    yield bus.aw.bits.burst.eq(AXIBurst.INCR)
    yield bus.aw.bits.id.eq(0)
    yield bus.aw.valid.eq(1)
    yield
    while not (yield bus.aw.ready):
        yield
    yield bus.aw.valid.eq(0)

    yield bus.w.bits.strb.eq(0xff)
    sent = 0
    while sent < len(data):
        yield bus.w.bits.data.eq(data[sent])
        yield bus.w.bits.last.eq(sent == len(data) - 1)
        yield bus.w.valid.eq(1)
        yield
        if (yield bus.w.ready):
            # Fires at the coming edge; the next word is set from it.
            sent += 1
        if rng.random() < 0.3:
            # A gap between beats, as a master with a slow source makes.
            yield bus.w.valid.eq(0)
            yield
    yield bus.w.valid.eq(0)

    while True:
        yield bus.b.ready.eq(1)
        yield
        if (yield bus.b.valid) and (yield bus.b.ready):
            assert (yield bus.b.bits.resp) == 0
            break


def test_round_trip_under_backpressure():
    """Reads and writes through a five-channel slice against a memory,
    with random gaps on every handshake, carry the same bytes as a wire."""
    rng = random.Random(20261219)
    width = 64
    words = 11
    image = [rng.getrandbits(width) for _ in range(words)]
    m, master, slave = _dut(('aw', 'w', 'b', 'ar', 'r'),
                            data_width=width,
                            addr_width=16,
                            id_width=2,
                            name='axi')
    base = 0x800
    ram = m.submodules.ram = AXIResponder(addr_width=16,
                                          data_width=width,
                                          depth=words,
                                          init=image,
                                          read_latency=2,
                                          id_width=2,
                                          base_addr=base)
    m.d.comb += slave.connect(ram.bus)
    writes = [[rng.getrandbits(width) for _ in range(n)] for n in (1, 4, 2)]

    def process():
        # Reads of memory the master never wrote.
        offset = 0
        for n in (5, 2, 1):
            data = yield from _read(master, base + 8 * offset, n, rng)
            assert data == image[offset:offset + n], (offset, n)
            offset += n
        # Writes, then reads of the same words.
        offset = 0
        for data in writes:
            yield from _write(master, base + 8 * offset, data, rng)
            offset += len(data)
        offset = 0
        for data in writes:
            back = yield from _read(master, base + 8 * offset, len(data), rng)
            assert back == data, (offset, len(data))
            offset += len(data)
        # Words past the writes are the memory's own still.
        data = yield from _read(master, base + 8 * offset, words - offset, rng)
        assert data == image[offset:]

    run_sim(m, process)
