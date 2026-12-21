"""TROOM reader connections to the Alveo V80 memories."""

from roomsoc.platform.xilinx import XilinxPlatform
from troom.platforms.zu15 import ZU15_ADDRESS_MAP
from troom.stream import ReadPort, ReadRegion, ReadTopology, StripeMap
from troom.types import HasTRoomParams

# The card's HBM as the stock AVED shell maps it (room/plans/
# 2026-12-07-troom-v80-hbm-adoption.md, section 2): 32 pseudo-channels
# of 1 GB, contiguous: pseudo-channel pc at 0x040_0000_0000 + pc * 0x4000_0000.
# The segments are fixed in their low 39 bits, so these are the
# addresses every master, the host's QDMA function included, uses.
V80_HBM_BASE = 0x040_0000_0000
V80_HBM_PSEUDO_CHANNEL_STRIDE = 0x4000_0000
V80_HBM_PSEUDO_CHANNEL_BYTES = 0x4000_0000


def v80_read_topology(params):
    """Use one native 512-bit AXI port per physical DDR4 controller."""
    core = HasTRoomParams(params)
    address_map = ZU15_ADDRESS_MAP
    return ReadTopology(
        ports=(
            ReadPort('pl', issue_queue_depth=0,
                     return_buffer_beats=core.sg_pay_fifo),
            ReadPort('ddr1', issue_queue_depth=2, return_buffer_beats=64),
        ),
        regions=(
            ReadRegion(address_map.mem_base,
                       address_map.mem_base + address_map.mem_size, (0,)),
            ReadRegion(0x00001000, 0x7ff00000, (1,)),
        ),
        primary_region=0,
        scale_region=0,
        shared_port=0,
        secondary_region=1,
        retirement_lanes=3,
        dual_bank_shared_port=True,
        register_axi_requests=True,
    )


def v80_hbm_read_topology(params, *, n_ports=8, stripe_bytes=4096,
                          return_buffer_beats=128):
    """The weight payload on HBM: one 256-bit read port per pseudo-channel.

    The secondary window stays the 32-bit ``[0x00001000, 0x7ff00000)``
    and keeps the command ABI; it is striped across ``n_ports`` ports at
    ``stripe_bytes``, port = stripe index mod N, and each port holds its
    share as one linear range of its pseudo-channel (``StripeMap``).
    The ports run at the core clock with no width or clock conversion:
    one carries a lane's 32 bytes a cycle. Scales, commands, K/V and
    activations stay on DDR4_0 through ``pl``. The adapter adds each
    port's pseudo-channel base to the offset the reader issues.
    """
    if n_ports < 2 or n_ports & (n_ports - 1) or n_ports > 32:
        raise ValueError('HBM ports: a power of two from 2 to 32')
    core = HasTRoomParams(params)
    address_map = ZU15_ADDRESS_MAP
    compacted = StripeMap(stripe_bytes, n_ports,
                          aperture=V80_HBM_PSEUDO_CHANNEL_BYTES)
    topology = ReadTopology(
        ports=(ReadPort('pl', issue_queue_depth=0,
                        return_buffer_beats=core.sg_pay_fifo),
               *(ReadPort(f'hbm{index}', issue_queue_depth=2,
                          return_buffer_beats=return_buffer_beats,
                          axi_data_width=256, address_map=compacted)
                 for index in range(n_ports))),
        regions=(
            ReadRegion(address_map.mem_base,
                       address_map.mem_base + address_map.mem_size, (0,)),
            ReadRegion(0x00001000, 0x7ff00000,
                       tuple(range(1, 1 + n_ports)), stripe_bytes=stripe_bytes),
        ),
        primary_region=0,
        scale_region=0,
        shared_port=0,
        secondary_region=1,
        retirement_lanes=3,
        dual_bank_shared_port=True,
        register_axi_requests=True,
    )
    # Fail here, on the build's command line, rather than at the reader.
    topology.validate(core.addr_width, core.beat_bytes)
    return topology


def v80_hbm_pseudo_channel(index):
    """The card's pseudo-channel number of HBM port ``index``.

    Readers 0..15 use PC0 as on H2. Readers 16..31 use PC1 of
    the corresponding channel on the same stack.
    """
    if not 0 <= index < 32:
        raise ValueError('HBM reader outside the two stacks')
    return 2 * (index % 16) + index // 16


def v80_hbm_base(index):
    """The adapter's base of HBM port ``index``: its pseudo-channel's address."""
    return (V80_HBM_BASE
            + v80_hbm_pseudo_channel(index) * V80_HBM_PSEUDO_CHANNEL_STRIDE)


class V80Platform(XilinxPlatform):
    device = 'xcv80'
    package = 'lsva4737'
    speed = '-2MHP-e-S'
    int_mac_cascade_width = 58
    resources = []
    connectors = []

    def get_int_mac(self, mac):
        return self.get_dsp58_int_mac(mac)
