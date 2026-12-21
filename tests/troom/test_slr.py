"""The multi-SLR image's register slices, read off the elaborated core.

``slr_split`` promises that no path between a tile placed in another
SLR and the shared logic is combinational from end to end: each one
leaves a register on the shared side of the boundary. The simulations
in ``test_v80_tiles`` check that such an image computes the same
results; these checks read the elaborated design and hold it to that
promise, so that a connection added to ``Core`` without a slice fails
here rather than in timing.
"""

import pytest
from amaranth.hdl.ast import (Assign, Cat, ClockSignal, Const, ResetSignal,
                               Signal, SignalDict, SignalSet, Slice, Switch)
from amaranth.hdl.ir import Fragment, Instance

from troom.core import Core
from troom.platforms.v80 import v80_hbm_read_topology
from tests.troom.test_stream_core import core_params

TILES, SPLIT = 2, 1
# The inputs of a tile that may stand behind logic, provided that no
# tile drives it: the offer's valid, which the stream registers where
# it lands, and tile 0's beat strobe of the starvation counters, which
# they count.
LOGIC_INPUTS = {'sink_valid', 'dma_beat'}
# Gates a path may pass through between a register and a remote tile on
# either side of the boundary, and the same for the logic inputs. An
# alias, a signal under another name, is no gate.
WIRE_DEPTH = 2
LOGIC_DEPTH = 16
# Faults kept for a signal: enough to name every kind.
FAULTS = 6


def _tile(path):
    """The index of the tile whose hierarchy ``path`` lies in, if any."""
    parts = path.split('/')
    if len(parts) > 1 and parts[1].startswith('tile'):
        return int(parts[1][4:])
    return None


def _walk(fragment, path, out):
    out[path] = fragment
    for sub, name in fragment.subfragments:
        _walk(sub, f'{path}/{name if name is not None else "-"}', out)
    return out


def _leaves(statements, tests=()):
    """Every statement under ``statements`` but a switch, with the
    signals of the switches that enclose it: an assignment depends on
    those as much as on its own right-hand side."""
    for stmt in statements:
        if isinstance(stmt, Switch):
            for case in stmt.cases.values():
                yield from _leaves(case, tests + (stmt.test._rhs_signals(),))
        else:
            yield stmt, tests


def _plain(value):
    """Whether ``value`` passes signals on untouched: a signal, a slice
    of one or a concatenation of them."""
    if isinstance(value, (Signal, Const)):
        return True
    if isinstance(value, Slice):
        return _plain(value.value)
    if isinstance(value, Cat):
        return all(_plain(part) for part in value.parts)
    return False


class Design:
    """The elaborated core, by signal: what registers or drives it,
    what reads it, and in which hierarchy each sits.

    After elaboration ``Fragment.statements`` holds combinational and
    synchronous assignments alike, and ``Fragment.drivers`` is what
    tells them apart: a signal it lists under a clock domain is a
    register, and an assignment to one is that register's input, where
    a path ends. A signal listed under no domain is combinational, and
    the assignment to it is one step of logic.
    """

    def __init__(self, core):
        self.core = core
        self.remote = sorted(core.crossings)
        self.frags = _walk(Fragment.get(core, None), 'core', {})
        self.domain_of = SignalDict()   # a register -> its clock domain
        # Each entry ends in whether the statement is an alias, which
        # costs a path nothing, or a gate.
        self.comb = SignalDict()   # a combinational signal -> [(path, what it reads, alias)]
        self.uses = SignalDict()   # a signal -> [(path, what it drives (None: a register), alias)]
        self.async_read = SignalSet()   # what an un-clocked memory read drives
        self.driven = {}                # tile index -> the signals its hierarchy drives
        self.used = {}                  # tile index -> the signals its hierarchy reads
        for index in range(core.tiles):
            self.driven[index] = SignalSet()
            self.used[index] = SignalSet()
        self.back, self.forward = SignalDict(), SignalDict()

        for path, frag in self.frags.items():
            tile = _tile(path)
            for domain, signals in frag.drivers.items():
                if domain is not None:
                    for s in signals:
                        self.domain_of[s] = domain
                if tile is not None:
                    self.driven[tile] |= signals
            if isinstance(frag, Instance):
                self._index_instance(path, frag, tile)
                continue
            for stmt, tests in _leaves(frag.statements):
                lhs = stmt._lhs_signals()
                # The clock and reset of a tile's domain are wiring.
                if any(isinstance(s, (ClockSignal, ResetSignal)) for s in lhs):
                    continue
                reads = (stmt.rhs._rhs_signals() if isinstance(stmt, Assign)
                         else SignalSet())
                for test in tests:
                    reads |= test
                if tile is not None:
                    self.used[tile] |= reads
                if not isinstance(stmt, Assign) or any(s in self.domain_of for s in lhs):
                    # A register's input, or a check: a path ends here.
                    for s in reads:
                        self.uses.setdefault(s, []).append((path, None, False))
                    continue
                # Under no switch, a signal under another name is an alias.
                alias = not tests and _plain(stmt.rhs)
                for s in lhs:
                    self.comb.setdefault(s, []).append((path, reads, alias))
                for s in reads:
                    self.uses.setdefault(s, []).append((path, lhs, alias))

        self.tile_signals = SignalDict()    # a remote tile's signal -> the tile
        for index in self.remote:
            for s in self.driven[index]:
                self.tile_signals[s] = index

    def _index_instance(self, path, frag, tile):
        reads, drives = SignalSet(), SignalSet()
        for _, (value, direction) in frag.named_ports.items():
            if direction == 'i' and not isinstance(value, (ClockSignal, ResetSignal)):
                reads |= value._rhs_signals()
            elif direction != 'i':
                drives |= value._lhs_signals()
        if tile is not None:
            self.used[tile] |= reads
            self.driven[tile] |= drives
        clock = frag.named_ports['CLK'][0]
        if frag.type == '$memrd' and not isinstance(clock, ClockSignal):
            # An asynchronous read port: a multiplexer over the memory.
            self.async_read |= drives
            for s in drives:
                self.comb.setdefault(s, []).append((path, reads, False))
            for s in reads:
                self.uses.setdefault(s, []).append((path, drives, False))
            return
        assert frag.type in ('$memrd', '$memwr'), frag.type
        # A synchronous read or write port: what it reads lands in a register.
        for s in drives:
            self.domain_of[s] = 'memory'
        for s in reads:
            self.uses.setdefault(s, []).append((path, None, False))

    def launched(self, signal, depth, faults):
        """Whether every path back from ``signal`` ends, within ``depth``
        gates, at a register, a synchronous memory read or an input of
        the core: never at a remote tile's own logic, an asynchronous
        memory read, or logic that runs deeper. An alias costs nothing.
        What it finds instead goes to ``faults``.

        A signal is walked once per depth: its cone is a graph that many
        paths cross, not a tree, and walking it as a tree does not end.
        """
        seen = self.back.setdefault(signal, {})
        if depth in seen:
            ok, found = seen[depth]
            faults.update(found)
            return ok
        found, ok = set(), True
        if signal in self.tile_signals:
            found.add(f'tile {self.tile_signals[signal]} drives {signal!r}')
            ok = False
        elif signal in self.async_read:
            found.add(f'an asynchronous memory read drives {signal!r}')
            ok = False
        elif signal not in self.domain_of:
            for _, reads, alias in self.comb.get(signal, []):
                if not alias and depth == 0:
                    found.add(f'{signal!r} is still logic when the '
                              'allowance runs out')
                    ok = False
                else:
                    # An alias goes on at the same depth; a gate costs one.
                    for source in reads:
                        if not self.launched(source, depth - (not alias),
                                             found):
                            ok = False
        if len(found) > FAULTS:
            found = set(sorted(found)[:FAULTS])
        seen[depth] = (ok, tuple(found))
        faults.update(found)
        return ok

    def settles(self, signal, depth, faults):
        """Whether every path forward from ``signal`` ends, within
        ``depth`` gates, at a register, a memory or the input of a
        remote tile (the input checks judge what happens there). An
        alias costs nothing."""
        seen = self.forward.setdefault(signal, {})
        if depth in seen:
            ok, found = seen[depth]
            faults.update(found)
            return ok
        found, ok = set(), True
        for path, drives, alias in self.uses.get(signal, []):
            if drives is None or _tile(path) in self.remote:
                continue
            if not alias and depth == 0:
                found.add(f'{signal!r} still feeds the logic at {path}')
                ok = False
            else:
                for target in drives:
                    if not self.settles(target, depth - (not alias), found):
                        ok = False
        if len(found) > FAULTS:
            found = set(sorted(found)[:FAULTS])
        seen[depth] = (ok, tuple(found))
        faults.update(found)
        return ok

    def unregistered_inputs(self, index):
        """Why each input of the tile that is neither a register's output
        nor a short wire from one is not one: an empty list when every
        one is."""
        faults = []
        for s in sorted(self.used[index] - self.driven[index], key=str):
            reach = LOGIC_DEPTH if getattr(s, 'name', None) in LOGIC_INPUTS \
                else WIRE_DEPTH
            found = set()
            if not self.launched(s, reach, found):
                faults += [f'tile {index} takes {s!r} from logic: {f}'
                           for f in sorted(found)]
        return faults

    def unbuffered_outputs(self, index):
        """Why an output of the tile that the shared logic reads is not
        a register's input or a short wire to one: an empty list when
        every one is. What the tile's own hierarchy reads never
        leaves it."""
        faults = []
        for s in sorted(self.driven[index], key=str):
            if isinstance(s, (ClockSignal, ResetSignal)):
                continue
            found = set()
            if not self.settles(s, WIRE_DEPTH, found):
                faults += [f'tile {index} drives {s!r} into logic: {f}'
                           for f in sorted(found)]
        return faults

    def stray_registers(self):
        """The registers of each tile that are not where they belong.
        The tile's logic registers in the tile's own clock domain, so
        that the core's reset reaches it through the copy the tile holds
        alone; that copy, in ``SlrTile`` itself, is the one register of
        the core's domain inside the hierarchy."""
        faults = []
        for path, frag in self.frags.items():
            tile = _tile(path)
            if tile is None:
                continue
            own = f'tile{tile}'
            # ``SlrTile`` itself holds the tile's copy of the reset, a register of the core's domain.
            allowed = {'sync'} if path == f'core/{own}' else {own}
            for domain in frag.drivers:
                if domain is not None and domain not in allowed:
                    faults.append(f'{path} registers in {domain!r}')
        return faults

    def tile_domains(self):
        """The clock domains each tile's logic registers in."""
        out = {index: set() for index in range(self.core.tiles)}
        for path, frag in self.frags.items():
            tile = _tile(path)
            if tile is not None and path != f'core/tile{tile}':
                out[tile] |= {d for d in frag.drivers if d is not None}
        return out


@pytest.fixture(scope='module')
def design():
    params = core_params(data_width=512, n_outputs=5, hbm_tiles=TILES,
                         sg_pay_fifo=32, sg_credits=32, n_tmem_banks=8,
                         slr_split=SPLIT)
    topology = v80_hbm_read_topology(params, n_ports=2 * TILES,
                                     stripe_bytes=1024)
    return Design(Core(params, read_topology=topology))


def test_each_tile_is_its_own_hierarchy(design):
    assert design.remote == [SPLIT]
    for index in range(TILES):
        for part in ('stream', 'sreader', 'epi'):
            assert f'core/tile{index}/{part}' in design.frags
    for index in design.remote:
        assert f'core/crossing{index}' in design.frags


def test_tile_registers_belong_to_the_tile_domain(design):
    """The logic of every tile registers in the tile's own clock domain,
    reset by the copy the tile holds; the copy itself, in ``SlrTile``,
    is the one register of the core's domain inside the hierarchy."""
    assert design.stray_registers() == []
    domains = design.tile_domains()
    for index in range(TILES):
        assert domains.get(index) == {f'tile{index}'}


def test_remote_tile_inputs_come_from_registers(design):
    for index in design.remote:
        assert design.unregistered_inputs(index) == []


def test_remote_tile_outputs_land_in_registers(design):
    for index in design.remote:
        assert design.unbuffered_outputs(index) == []
