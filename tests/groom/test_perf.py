from amaranth import Elaboratable, Module, Signal
from amaranth.hdl import Fragment
from amaranth.sim import Settle

from room.consts import FUType

from groom.ctrl import GroomController
from groom.dispatch import Dispatcher
from groom.perf import CORE_EVENTS, snapshot_events
from groom.wrapper import GroomWrapper

from tests.groom.test_async_copy import _cluster_params
from tests.sim import run_test


def test_groom_perf_wrapper_elaborates():
    params = _cluster_params()
    params['core_params'].update(perf_counters=True, use_fpu=True, flen=32)
    Fragment.get(GroomWrapper(params), None)


def test_groom_perf_mmio_snapshot():
    class Top(Elaboratable):

        def __init__(self):
            self.ctrl = GroomController(1, num_cores_per_cluster=1)
            self.event = Signal(len(CORE_EVENTS))

        def elaborate(self, platform):
            m = Module()
            m.submodules.ctrl = self.ctrl
            snapshot_events(m, self.event, self.ctrl.perf_snapshots,
                            self.ctrl.perf_running)
            return m

    top = Top()
    bus = top.ctrl.bus

    def access(offset, value=None):
        yield bus.adr.eq(offset // 4)
        yield bus.sel.eq(0xf)
        yield bus.we.eq(value is not None)
        yield bus.dat_w.eq(0 if value is None else value)
        yield bus.cyc.eq(1)
        yield bus.stb.eq(1)
        for _ in range(32):
            yield
            if (yield bus.ack):
                result = (yield bus.dat_r)
                break
        else:
            raise AssertionError('MMIO request timed out')
        yield bus.cyc.eq(0)
        yield bus.stb.eq(0)
        yield
        return result

    def driver():
        assert (yield from access(0x20)) == 0x10000
        yield from access(0, 1)
        for events in ((1, 4, 1), (8,)):
            yield top.ctrl.core_busy.eq(1)
            for event in events:
                yield top.event.eq(event)
                yield
            yield top.ctrl.core_busy.eq(0)
            yield top.event.eq(2)  # Outside the window.
            yield
            for _ in range(4):
                status = yield from access(0x20)
                if status == 0x10001:
                    break
            else:
                raise AssertionError("counter snapshot did not become ready")
            for i in range(4):
                yield from access(0x24, i)
                assert (yield from access(0x28)) == events.count(1 << i)
                assert (yield from access(0x2c)) == 0
        yield from access(0x24, 0xffffffff)
        assert (yield from access(0x28)) == 0

    run_test(top, driver, sync=True)



def test_groom_perf_candidate_tracks_registered_dispatch():
    params = _cluster_params()['core_params']
    params['perf_counters'] = True
    dispatch = Dispatcher(params)

    def driver():
        # An empty queue grants decode bypass even with scoreboard hints low.
        yield dispatch.dec_valid.eq(1)
        yield dispatch.dec_uop.fu_type.eq(FUType.ALU)
        yield Settle()
        yield
        yield Settle()
        assert (yield dispatch.dis_valid)
        assert (yield dispatch.candidate)
        assert (yield dispatch.pre_rejections) == 0

        # A held head is rejected by both registered scoreboard hints.
        yield dispatch.dec_valid.eq(0)
        yield Settle()
        yield
        yield Settle()
        assert not (yield dispatch.dis_valid)
        assert (yield dispatch.candidate)
        assert (yield dispatch.pre_rejections) == 0b011

        # Grant the held head, then replace it through decode on the fire.
        yield dispatch.int_head_ready.eq(1)
        yield dispatch.fp_head_ready.eq(1)
        yield dispatch.head_ready.eq(1)
        yield Settle()
        yield
        yield Settle()
        assert (yield dispatch.dis_valid)
        yield dispatch.dis_ready.eq(1)
        yield dispatch.dec_valid.eq(1)
        yield Settle()
        yield
        yield Settle()
        assert (yield dispatch.dis_valid)
        assert (yield dispatch.candidate)
        assert (yield dispatch.pre_rejections) == 0

        yield dispatch.dec_valid.eq(0)
        yield Settle()
        yield
        yield Settle()
        assert not (yield dispatch.dis_valid)
        assert not (yield dispatch.candidate)

    run_test(dispatch, driver, sync=True)
