from amaranth import *

from groom.perf import CLUSTER_EVENTS, CORE_EVENTS

from roomsoc.peripheral import Peripheral


class GroomController(Peripheral, Elaboratable):

    def __init__(self, num_clusters, name=None, *, num_cores_per_cluster=0):
        super().__init__(name=name)
        self.num_clusters = num_clusters

        self.core_busy = Signal()

        self.core_enable = Signal()
        self.cache_enable = Signal()
        self.raster_enable = Signal(num_clusters)

        self.reset_vector = Signal(32)

        self.raster_tile_count = Signal(16)
        self.raster_tile_addr = Signal(32)
        self.raster_prim_addr = Signal(32)
        self.raster_prim_stride = Signal(16)

        bank = self.csr_bank()
        self._enable = bank.csr(32, 'rw')
        self._reset_vector = bank.csr(32, 'rw')
        self._scratch = bank.csr(32, 'rw')
        self._raster_tile_count = bank.csr(16, 'rw')
        self._raster_tile_addr = bank.csr(32, 'rw')
        self._raster_prim_addr = bank.csr(32, 'rw')
        self._raster_prim_stride = bank.csr(16, 'rw')

        self.num_cores_per_cluster = num_cores_per_cluster
        if num_cores_per_cluster:
            count = num_clusters * (num_cores_per_cluster * len(CORE_EVENTS)
                                    + len(CLUSTER_EVENTS))
            self.perf_running = Signal()
            self.perf_snapshots = [Signal(64, name=f'perf_snapshot{i}')
                                   for i in range(count)]
            self._perf_status = bank.csr(32, 'r', addr=0x20)
            self._perf_index = bank.csr(32, 'rw', addr=0x24)
            self._perf_low = bank.csr(32, 'r', addr=0x28)
            self._perf_high = bank.csr(32, 'r', addr=0x2c)

        self._bridge = self.bridge(data_width=32, granularity=8, alignment=2)
        self.bus = self._bridge.bus

    def elaborate(self, platform):
        m = Module()
        m.submodules.bridge = self._bridge

        m.d.comb += [
            self._enable.r_data[0].eq(self.core_enable),
            self._enable.r_data[1].eq(self.cache_enable),
            self._enable.r_data[16:16 + self.num_clusters].eq(
                self.raster_enable),
            self._enable.r_data[31].eq(self.core_busy),
        ]
        with m.If(self._enable.w_stb):
            m.d.sync += [
                self.core_enable.eq(self._enable.w_data[0]),
                self.cache_enable.eq(self._enable.w_data[1]),
                self.raster_enable.eq(self._enable.w_data[16:16 +
                                                          self.num_clusters]),
            ]

        self.reset_vector.reset = 0x10000
        m.d.comb += self._reset_vector.r_data.eq(self.reset_vector)
        with m.If(self._reset_vector.w_stb):
            m.d.sync += self.reset_vector.eq(self._reset_vector.w_data)

        self._scratch.r_data.reset = 0x12345678
        with m.If(self._scratch.w_stb):
            m.d.sync += self._scratch.r_data.eq(self._scratch.w_data)

        with m.If(self._raster_tile_count.w_stb):
            m.d.sync += self._raster_tile_count.r_data.eq(
                self._raster_tile_count.w_data)
        m.d.comb += self.raster_tile_count.eq(self._raster_tile_count.r_data)

        with m.If(self._raster_tile_addr.w_stb):
            m.d.sync += self._raster_tile_addr.r_data.eq(
                self._raster_tile_addr.w_data)
        m.d.comb += self.raster_tile_addr.eq(self._raster_tile_addr.r_data)

        with m.If(self._raster_prim_addr.w_stb):
            m.d.sync += self._raster_prim_addr.r_data.eq(
                self._raster_prim_addr.w_data)
        m.d.comb += self.raster_prim_addr.eq(self._raster_prim_addr.r_data)

        with m.If(self._raster_prim_stride.w_stb):
            m.d.sync += self._raster_prim_stride.r_data.eq(
                self._raster_prim_stride.w_data)
        m.d.comb += self.raster_prim_stride.eq(self._raster_prim_stride.r_data)

        if self.num_cores_per_cluster:
            sample_valid = Signal()
            counting = Signal()
            snapshot_valid = Signal()
            index = self._perf_index.r_data
            selected = Signal(64)
            m.d.comb += [
                self.perf_running.eq(self.core_enable & self.core_busy),
                self._perf_status.r_data.eq(Cat(
                    snapshot_valid & ~(self.perf_running | sample_valid | counting),
                    self.perf_running | sample_valid | counting,
                    Const(0, 14), Const(1, 16))),
                self._perf_low.r_data.eq(selected[:32]),
                self._perf_high.r_data.eq(selected[32:]),
            ]
            with m.If(index < len(self.perf_snapshots)):
                m.d.comb += selected.eq(Array(self.perf_snapshots)[index])
            m.d.sync += [
                sample_valid.eq(self.perf_running),
                counting.eq(sample_valid),
            ]
            with m.If(counting & ~sample_valid):
                m.d.sync += snapshot_valid.eq(1)
            with m.If(self._perf_index.w_stb):
                m.d.sync += index.eq(self._perf_index.w_data)

        return m
