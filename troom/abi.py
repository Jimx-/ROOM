"""Frozen host command interface ABI for the troom FPGA wrapper.

Single definition point for the register map, the format-0 command
descriptor serialization, the completion record layout, the status and
wrapper-error encodings, and the launch identifier protocol. The launch
controller (``troom.ctrl``), the command fetcher (``troom.fetch``), the
completion writer (``troom.completion``), and pysim tests take their
values from this module. The FPGA host driver must mirror these
constants; see
``plans/2026-10-09-troom-fpga-host-interface.md``.

Register offsets are bytes relative to the TROOM MMIO base. Registers
use aligned 32-bit accesses; 64-bit registers occupy two aligned words
and must be read low word first (ascending) for a coherent snapshot.
The checked AXI-Lite bridge merges byte strobes for staging words.
``MAX_CYCLES`` commits on a high-word write; its low word is staged
independently. ``CONTROL`` actions live in the top byte, so writes
excluding lane 3 cannot trigger an action. Unaligned, unmapped, and
wrong-direction accesses return SLVERR without side effects.
"""

from enum import IntEnum

from troom.consts import Format, Opcode, VecOp

# Identification and interface version.
TROOM_ID = 0x54524F4D
TROOM_ABI_VERSION = 1

# ---------------------------------------------------------------------
# Register offsets (bytes from the TROOM MMIO base)
# ---------------------------------------------------------------------

REG_ID = 0x00  # r    identification
REG_ABI_VERSION = 0x04  # r    register/descriptor ABI version
REG_CAPS = 0x08  # r    interface capabilities
REG_STATUS = 0x0c  # r    busy/done/error/quiescent/rejected
REG_CONTROL = 0x10  # w    write-one actions (top byte)
REG_SUBMIT_ID = 0x14  # rw   host-provided launch identifier
REG_CMD_BASE_LO = 0x18  # rw   command-buffer device address, low word
REG_CMD_BASE_HI = 0x1c  # rw   command-buffer device address, high word
REG_CMD_COUNT = 0x20  # rw   number of command descriptors
REG_CMD_FORMAT = 0x24  # rw   descriptor format selector
REG_COMP_BASE_LO = 0x28  # rw   completion-buffer device address, low word
REG_COMP_BASE_HI = 0x2c  # rw   completion-buffer device address, high word
REG_COMP_CAPACITY = 0x30  # rw   completion capacity in records
REG_COMPLETED_COUNT = 0x34  # r   records committed through AXI B responses
REG_FINISHED_ID = 0x38  # r    most recently terminated launch
REG_ERROR_CODE = 0x3c  # r    first run error, sticky
REG_ERROR_INDEX = 0x40  # r    command index, or ERROR_INDEX_NONE
REG_ACCEPTED_ID = 0x44  # r    most recently accepted launch
REG_MAX_CYCLES = 0x48  # rw64 run watchdog; zero disables it

# Capabilities and counters. 0x50..0x7f are reserved for future
# standard registers; capability space starts at 0x80.
REG_MEM_BASE = 0x80  # r64  device memory window base address
REG_MEM_SIZE = 0x88  # r64  device memory window size in bytes
REG_BEAT_BYTES = 0x90  # r    memory bus beat size in bytes
REG_TMEM_BYTES = 0x94  # r    tensor memory capacity in bytes
REG_CMD_ALIGN = 0x98  # r    required command-buffer base alignment
REG_COMP_ALIGN = 0x9c  # r    required completion-buffer base alignment
REG_CYCLES = 0xa0  # r64  free-running cycle counter

# Engine observation-counter window, one snapshot register per
# launch. Each holds the compute core's counter value at launch
# termination (a fault-terminated launch freezes the values from its
# first fault cycle), so the host can read them any time before the
# following launch terminates; the per-run core re-arm resets the live
# counters in between. All are read-only 64-bit, values zero-extended
# from 48-bit (32-bit for commands done) counters. Units:
# - commands done: descriptors retired by the core sequencer;
# - run cycles: core cycles from engine re-arm to termination,
#   including idle and event waits;
# - dram bytes: beats accepted on the core's tensor-DMA master in both
#   directions, counted at whole-beat granularity, so row tails round
#   up; command fetch and completion-record traffic are not included;
# - dma stalls: cycles an active DMA descriptor transferred no beat
#   (bus latency and backpressure alike);
# - tmem conflicts: tensor-memory reads delayed by a same-bank write;
# - useful macs: multiply-accumulates retired by the array;
# - array starve: array cycles lost waiting for operand supply.
# Advertised by CAPS_ENGINE_COUNTERS; images without the bit must
# report zeros here, not fabricate values.
REG_CMDS_DONE = 0xa8  # r64  snapshot: commands retired
REG_RUN_CYCLES = 0xb0  # r64  snapshot: cycles under this launch
REG_DRAM_BYTES = 0xb8  # r64  snapshot: tensor-DMA beats in bytes
REG_DMA_STALLS = 0xc0  # r64  snapshot: DMA no-progress cycles
REG_TMEM_CONFLICTS = 0xc8  # r64  snapshot: TMEM read-vs-write delays
REG_USEFUL_MACS = 0xd0  # r64  snapshot: retired multiply-accumulates
REG_ARRAY_STARVE = 0xd8  # r64  snapshot: array operand-starve cycles

# M3b cycle-breakdown window, one snapshot register per launch with the
# same freeze/reset semantics as the window above. Units:
# - mm credit stalls: matrix launch-join cycles lost with every operand
#   ready but no output-queue credit, i.e. sustained downstream
#   (epilogue) backpressure on the segment-record stream;
# - mm run cycles: cycles the matrix unit spent launching slots (valid
#   and starved alike, one matmul at a time);
# - mm drain cycles: cycles waiting for the last launched records to be
#   dequeued after the final slot;
# - epi records: segment records accepted and fully issued by the
#   epilogue;
# - epi active cycles: cycles the epilogue is running a matmul's drain,
#   from start to the final result beat committing to TMEM;
# - epi stalls: cycles a record waited at the epilogue sink without
#   acceptance while the drain was running;
# - epi cast/mul/add ops: issues on the shared conversion, multiply,
#   and add/subtract blocks (utilization numerators against the active
#   window; adds count accumulations, Q4_K corrections, and row folds
#   alike). All zero-extended from 48-bit counters. Advertised by
#   CAPS_MM_EPI_COUNTERS; images without the bit must report zeros
#   here, not fabricate values.
REG_MM_CREDIT_STALLS = 0xe0  # r64  snapshot: matrix output-credit stalls
REG_MM_RUN_CYCLES = 0xe8  # r64  snapshot: matrix RUN-state cycles
REG_MM_DRAIN_CYCLES = 0xf0  # r64  snapshot: matrix DRAIN-state cycles
REG_EPI_RECORDS = 0xf8  # r64  snapshot: epilogue records accepted
REG_EPI_ACTIVE_CYCLES = 0x100  # r64 snapshot: epilogue active cycles
REG_EPI_STALLS = 0x108  # r64  snapshot: epilogue sink stalls
REG_EPI_CAST_OPS = 0x110  # r64  snapshot: epilogue conversion issues
REG_EPI_MUL_OPS = 0x118  # r64  snapshot: epilogue multiply issues
REG_EPI_ADD_OPS = 0x120  # r64  snapshot: epilogue add issues
# E3-d-e parameter page (CAPS_PARAM_PAGE): device address of the page
# a launch prefetches and substitutes indirect marker words from. Zero
# disables indirection for the launch (markers then fault DECODE_ERROR
# through the field-width check). Staged and captured like CMD_BASE_LO.
REG_PARAM_BASE = 0x128  # rw   parameter-page device address
REG_PARAM_PAD = 0x12c  # r    zero padding for the 16-byte register block

# D1 VBUILD phase-counter window (2026-11-12,
# plans/2026-11-09-troom-qwen3-hill-climb.md): one snapshot register
# per launch with the same freeze/reset semantics as the windows
# above, holding the V-window builder unit's observation counters --
# the amax/quant/drain/staging/wait split Q1 left open. Units:
# - tiles: VBUILD descriptors completed;
# - rows: quantizer output rows retired;
# - beats: TMEM beats the unit wrote;
# - active cycles: every non-IDLE cycle of the unit (occupancy);
# - run cycles: cycles in a functional phase state (fill/gather/
#   scale/quant/drain), excluding the DRAINLOAD dispatch state;
# - fill cycles: TMEM pool-image staging into the local buffer, of
#   which fill wait is the non-absorbing subset (request issue/grant
#   plus response latency);
# - gather cycles: the per-element amax fold, including the next
#   block's gather prefetch -- which also runs inside quant, so
#   gather and quant overlap by exactly the prefetch counter;
# - scale cycles: the amax->scale/reciprocal micro-sequencer;
# - quant cycles: the per-element quantization stream;
# - drain cycles: the SG1 staging/tile/append-patch write states, of
#   which drain wait is the TMEM-write backpressure plus the append
#   drain's beat pre-read issue/latency;
# - dispatch cycles: the row-dispatch/pre-read-hold state between
#   quant and the write states (the visible per-row bubble run_cycles
#   never counted);
# - dead/zero blocks: dead-tail and zero-amax block skips.
# D3b K4ROW uses an exclusive attribution: unfinished scale contexts
# take priority, then exposed heal gather, then quant for remaining cycles.
# These are mode-dependent occupancy buckets, not independent engine-service
# counters. K4 writes also occur in K4ROW, outside legacy drain states;
# drain/wait alone cannot attribute arithmetic versus write backpressure.
# Exact partition:
#   active = fill + (gather - prefetch) + scale + quant + drain
#            + dispatch + tiles.
# All zero-extended from 48-bit counters. Advertised by
# CAPS_VB_COUNTERS; images without the bit must report zeros here,
# not fabricate values.
REG_VB_TILES = 0x130  # r64  snapshot: VBUILD descriptors completed
REG_VB_ROWS = 0x138  # r64  snapshot: builder rows retired
REG_VB_BEATS = 0x140  # r64  snapshot: builder TMEM beats written
REG_VB_ACTIVE_CYCLES = 0x148  # r64  snapshot: unit non-IDLE cycles
REG_VB_RUN_CYCLES = 0x150  # r64  snapshot: unit phase-state cycles
REG_VB_FILL_CYCLES = 0x158  # r64  snapshot: pool-image fill cycles
REG_VB_FILL_WAIT = 0x160  # r64  snapshot: fill request/latency waits
REG_VB_GATHER_CYCLES = 0x168  # r64  snapshot: amax-fold cycles
REG_VB_PREFETCH_CYCLES = 0x170  # r64  snapshot: gather-prefetch cycles
REG_VB_SCALE_CYCLES = 0x178  # r64  snapshot: scale sequencer cycles
REG_VB_QUANT_CYCLES = 0x180  # r64  snapshot: quant stream cycles
REG_VB_DRAIN_CYCLES = 0x188  # r64  snapshot: write-state cycles
REG_VB_DRAIN_WAIT = 0x190  # r64  snapshot: write/prefetch stall cycles
REG_VB_DISPATCH_CYCLES = 0x198  # r64  snapshot: dispatch-state cycles
REG_VB_DEAD_BLOCKS = 0x1a0  # r64  snapshot: dead-tail block skips
REG_VB_ZERO_BLOCKS = 0x1a8  # r64  snapshot: zero-amax block skips

# Parameter-page geometry: 1024 32-bit slots fetched as whole beats
# (the page memory stores one bus beat per row). The marker word
# carries the slot index in its low PARAM_SLOT_BITS bits.
PARAM_PAGE_SLOTS = 1024
PARAM_PAGE_BYTES = 4 * PARAM_PAGE_SLOTS
PARAM_SLOT_BITS = 10

# ---------------------------------------------------------------------
# STATUS register bits
# ---------------------------------------------------------------------

STATUS_BUSY = 0  # a launch is active
STATUS_DONE = 1  # terminal: batch completed successfully
STATUS_ERROR = 2  # terminal or latched run error
STATUS_QUIESCENT = 3  # wrapper has no outstanding work or traffic
STATUS_REJECTED = 4  # the most recent START was rejected

# ---------------------------------------------------------------------
# CONTROL register bits
# ---------------------------------------------------------------------

# Write-one actions. The register commits when the CSR machinery
# completes it -- that is, when a write covers the register's last
# byte lane (offset + 3) -- and the action bits live in that byte, so
# a committed write always carries freshly written action bits and a
# partial write excluding lane 3 cannot trigger an action.
CONTROL_START = 24  # launch with the staged configuration
CONTROL_CLEAR = 25  # clear sticky terminal status (busy: ignored)

# ---------------------------------------------------------------------
# CAPS register bits
# ---------------------------------------------------------------------

CAPS_FMT0 = 0  # format-0 command descriptors supported
CAPS_WATCHDOG = 1  # MAX_CYCLES hardware watchdog implemented
CAPS_ENGINE_COUNTERS = 2  # observation-counter window implemented
CAPS_MM_EPI_COUNTERS = 3  # matrix/epilogue cycle-breakdown window
CAPS_VBUILD = 4  # device-side V-window tile builder (VBUILD opcode)
CAPS_VBUILD_SG1 = 5  # VBUILD SG1 drain (payload+meta staging via m_base)
CAPS_VBUILD_K = 6  # VBUILD K orientation (rows == 16/17/20; on a build
# whose n_outputs is not 4 the descriptor's rows bits 5..11 carry the
# first rebuilt slot's lane offset -- VBUILD_KOFF_*, below)
# E2 ABI rider (decided 2026-10-28, resident-decode follow-up): GEMV
# engine presence is discovered from this word instead of the
# reject-only probe launch. This source generation always carries the
# streaming engine and never the legacy MatrixUnit (the build selects
# are retired -- ``types.py`` rejects ``sg_enable=0``/``sg_only=0``),
# so images built from it advertise CAPS_SGEMV unconditionally and
# never CAPS_LEGACY_MM. Pre-E2 images (D2, E1-V, E1-K, E1-A) leave
# both clear and keep the probe fallback.
CAPS_SGEMV = 7  # streaming GEMV engine present (SMATMUL/SQUANTIZE)
CAPS_LEGACY_MM = 8  # legacy MatrixUnit present (MATMUL)
CAPS_VEC_F16 = 9  # VECTOR VEC_F16 narrow op (native SET_ROWS append)
# E3-c: VECTOR VEC_PSWAP pair-swap copy (adjacent elements exchanged).
# The whole-beat DMA rows cannot deinterleave sub-beat strides, so the
# interleaved (NORMAL) RoPE pairing needs this vector-unit primitive.
# The op is pure data movement (exact bit patterns); images without
# the bit keep the CPU rope kernel.
CAPS_VEC_PSWAP = 10
# E3-d-e: a nonzero REG_PARAM_BASE prefetches a page before commands.
# Selected descriptor words may carry PARAM_WORD_MARK | slot. The tag
# lies below deployed DRAM; ordinary addresses at 0x80000000 stay direct.
# Substitution precedes field-width validation and engine submission.
# Without a page, tagged k/rows fail width validation, while tagged
# dram_addr is a full-width value rejected by the engine's range check.
CAPS_PARAM_PAGE = 11
# Merged S1/S2 candidate (2026-10-30,
# plans/2026-10-30-troom-fpu-silu-sizing.md): VECTOR VEC_SILU -- the
# backend's SwiGLU sigmoid chain fused into one bit-identical unary op
# (same rounded ops in the same order; the -log2(e) scalar and the +1
# are embedded constants). The image also doubles the unary issue
# fabric (two adder/multiplier groups, sixteen contexts), which needs
# no capability bit: it changes no op set, and every op's result is
# bit-identical by the E2-c interleaving argument. Images without the
# bit keep the six-command chain.
CAPS_VEC_SILU = 12
# P2a resource-contract slice (2026-11-03,
# plans/2026-11-02-troom-pipelined-batch-decode.md): banked ACT RAM.
# The activation loader may fill the idle bank while a stream command
# reads the committed one, and its accept no longer waits for the
# epilogue's drain -- a staged SQUANTIZE runs under a running
# SMATMUL. Pure relaxation: lists that never overlap the two observe
# no change, and backends without the bit keep the standing emission.
CAPS_ACT_BANK = 13
# P2a resource-contract slice 2 (2026-11-03,
# plans/2026-11-02-troom-pipelined-batch-decode.md): split TMEM
# clusters. The address space halves into two independent clusters,
# each with its own write port and read channel, so a list may place
# one dataflow class (the KV maintenance staging) in the upper half
# and off the other class's ports entirely. Pure relaxation: lists
# confined to the lower half observe no change, and backends without
# the bit keep the standing staging placement.
CAPS_TMEM_SPLIT = 14
# P2b-ii base RTL slice (2026-11-04,
# plans/2026-11-02-troom-pipelined-batch-decode.md): VECTOR VEC_SMEXP
# -- the FA softmax body fused into one bit-identical op (the RDC_MAX
# fold, the VEC_SCALE/VEC_SUB shift collapsed to one rounded
# subtract, the frozen VEC_EXP2 sequence, and RDC_SUM's isum_4 fold),
# emitting the numerator region at o_base and the denominator beat at
# b_base. Images without the bit keep the five-op emission.
CAPS_VEC_SMEXP = 15
# P2d-a slice (2026-11-05,
# plans/2026-11-02-troom-pipelined-batch-decode.md): the VBUILD
# partial-extent drain. Descriptor rows codes 1/2 (one 32-slot V
# block) and 17 (leading K rows) rebuild only the dirty extent at its
# natural staging offsets, pre-reading each meta staging beat so the
# composed beats carry the retained cells the host loaded; the host
# slices its LOADs/STOREs to the same extents. Lists using rows 0/16
# are unchanged; backends without the bit keep the full-window
# emission.
CAPS_VBUILD_PART = 16
# P2d-b RTL slice (2026-11-06,
# plans/2026-11-02-troom-pipelined-batch-decode.md): the VBUILD
# append mode. Descriptor rows codes 18/19 append one slot to an open
# 32-slot block under the per-token scale (single amax over the slot's
# 64 dims, one d16 in both assembly slots), patching the block's 32
# payload beats and the per-window scale-row beat at m_base (pre-read
# composed) instead of rewriting the meta staging; the seal stays the
# rows 1/2 partial. The backend's native open-tail emission keys on
# this bit; a bit-less image keeps the adopted P2d-a partial path.
CAPS_VBUILD_VAPP = 17

# Backward-compatible geometry extensions. VBUILD rows bit 15 selects
# 128 dimensions only when CAPS_VBUILD_HD128 is advertised; low mode bits
# retain their existing meaning. Without that flag the geometry is 64.
CAPS_ACT_K4096 = 18
CAPS_VBUILD_HD128 = 19
VBUILD_ROWS_HD128 = 1 << 15
# Five-lane K staging (2026-11-26,
# plans/2026-11-23-troom-qwen3-breakthrough.md): the K orientation's
# lane-offset field. On a build whose n_outputs is not 4, the K modes
# (rows 16/17/20) read rows bits 5..11 as the first rebuilt slot's
# position inside its per-head stream: bits 5..7 hold the slot's lane
# index within its n_outputs-row interleave group (slot mod n_outputs)
# and bits 8..11 its group index mod 16, which fixes the meta image's
# beat alignment. Bits 12..14 stay reserved (zero), and the field must
# be zero on every other mode and on every four-lane build, whose
# staging needs no offset.
VBUILD_MODE_MASK = 0x1f
VBUILD_KOFF_LANE_SHIFT = 5
VBUILD_KOFF_GROUP_SHIFT = 8
VBUILD_KOFF_LANE_MASK = 0x7 << VBUILD_KOFF_LANE_SHIFT
VBUILD_KOFF_GROUP_MASK = 0xf << VBUILD_KOFF_GROUP_SHIFT


def vbuild_koff(slot, lanes):
    """The K lane-offset field for a run whose first slot is ``slot``.

    ``lanes`` is the consuming stream engine's n_outputs on a non-quad
    build. The host mirrors this to fill rows bits 5..11 of a K-mode
    VBUILD descriptor.
    """
    group, lane = divmod(slot, lanes)
    return (lane << VBUILD_KOFF_LANE_SHIFT) | (
        (group & 0xf) << VBUILD_KOFF_GROUP_SHIFT)


# Q3c direct-append slice (2026-11-10,
# plans/2026-11-09-troom-qwen3-hill-climb.md): the final-format append
# writer family of the frozen candidate-A contract
# (results/troom-qwen3-append-contract-20261110/CONTRACT.md). With the
# bit, VBUILD rows 18/19 accept bit 15 -- one 128-dim token under a
# SINGLE per-token scale (amax over all 128 dims), patching 64 payload
# beats plus the four-beat scale row and writing no meta cell anywhere
# (the reader keeps the birth-seeded 1.0s) -- and rows 20 (VB_ROWS_K_APP,
# either width) appends one K token's final bytes into its group image:
# per-block frozen K quantization, whole 32-B chunks and meta cells
# patched beat-composed in place. Ordinary append never rebuilds
# historical extents. Backends without the bit keep the P2d-b 64-dim
# append and the rebuild paths.
CAPS_VBUILD_DAPP = 20
# D1 counter window (2026-11-12,
# plans/2026-11-09-troom-qwen3-hill-climb.md): the VBUILD
# phase-counter snapshot window at REG_VB_TILES..REG_VB_ZERO_BLOCKS
# (see there for the units and the exact partition identity). Pure
# observation: no functional path changes, and images without the bit
# report zeros in the window. This source generation always carries
# the window.
CAPS_VB_COUNTERS = 21
# D2 K4 selective same-contract requant (2026-11-12,
# plans/2026-11-09-troom-qwen3-hill-climb.md): VBUILD rows 3 with bit 15
# appends one 128-dim slot to a window's open block maintaining the
# temporal Q8_0 block contract byte-identically while re-quantizing
# only the rows whose exact winning magnitude pattern rose (the D2
# max-change gate measured ~10% of dims per append). The retained
# state -- per (head, window, block) 1 KiB of [pattern:16 | r:32] rows
# -- lives in the shadow beside payload/meta, staged per launch at
# m_base + dims*4; the descriptor's k bit 7 is the heal flag that
# re-derives the whole state after fallback rebuilds. Backends without
# the bit keep the installed rebuild emission everywhere.
CAPS_VBUILD_K4 = 22
# G3 direct-activation quantization (2026-11-15,
# plans/2026-11-09-troom-qwen3-hill-climb.md): VECTOR VEC_QUANT_ACT --
# the quantizer's frozen per-segment results written straight into the
# activation bank as the per-segment record SQUANTIZE would have
# copied there, removing the TMEM staging image and the copy from the
# GEMV head chain (the measured 43.3 cyc/segment ActLoader pass).
# Byte-identical to the staged chain; k coverage is SQUANTIZE's
# (nonzero multiples of 32 up to act_max_k). Always implemented in
# this source generation and gated only by host emission (the
# TROOM_GEMV_ACT_DIRECT knob); images advertising the bit accept the
# op, and bit-less backends keep the standing 11-command chain.
CAPS_VEC_QUANT_ACT = 23

# G4: RNE FP32 MUL -> the frozen activation quantizer -> ACT, no TMEM
# product image. Format-0 still assigns a whole word to vec_op (now 5 bits).
CAPS_VEC_MUL_QUANT_ACT = 24

# V80 HBM adoption (2026-12-08,
# plans/2026-12-07-troom-v80-hbm-adoption.md): the secondary pool of a
# striped image (CAPS_SG1_STRIPED) is HBM. The descriptor and the 32-bit
# windows are unchanged; what changes is where the host puts the bytes:
# the secondary payload is striped across the image's HBM ports at the
# port interleave, each port holding its share as one linear range.
# The PCIe backend scatters on this bit. The last free CAPS bit.
CAPS_SG1_HBM = 31


class WrapperError(IntEnum):
    """Wrapper-level error codes reported through ``ERROR_CODE``.

    These are distinct from the per-command :class:`troom.consts.Status`
    codes carried in completion records. Command failures surface as
    ``CMD_FAILED`` with the failing command's index in ``ERROR_INDEX``;
    fetch/decode/write failures name the descriptor where possible, and
    non-command errors keep ``ERROR_INDEX`` at ``ERROR_INDEX_NONE``.
    """

    NONE = 0
    BAD_FORMAT = 1  # unsupported CMD_FORMAT
    BAD_COUNT = 2  # zero command count
    BAD_ALIGN = 3  # buffer base misaligned
    BAD_RANGE = 4  # buffer range outside device memory
    BAD_CAPACITY = 5  # completion capacity below command count
    ADDR_OVERFLOW = 6  # nonzero high address word
    BUF_OVERLAP = 7  # command and completion buffers overlap
    FETCH_ERROR = 8  # command fetch read returned an error
    DECODE_ERROR = 9  # descriptor decode or END placement fault
    COMP_ERROR = 10  # completion write B response error
    CMD_FAILED = 11  # a command completed with error status
    WATCHDOG = 12  # MAX_CYCLES watchdog expired


ERROR_INDEX_NONE = 0xffffffff

# ---------------------------------------------------------------------
# Format-0 command descriptors
# ---------------------------------------------------------------------

CMD_FORMAT_0 = 0

# Striped SG1 weight placement uses w_stride bit 31 and a 32-beat period.
SG1_STRIPE_FLAG = 0x80000000

# H2 supports dual commands. H4 supports both dual and quad commands.
# The low ten bits count 80-row blocks per tile except for the final
# active tile, which takes the remaining rows.
SG1_DUAL_FLAG = 1 << 29
SG1_DUAL_ROWS = 80
SG1_QUAD_FLAG = 1 << 28


def sg1_tile_offsets(blocks, k):
    """Return the row count and Q8_0 scale byte count per full tile."""
    return blocks * SG1_DUAL_ROWS, blocks * k * (SG1_DUAL_ROWS // 16)


def sg1_quad_stride(rows, k):
    """First three tiles each get the encoded number of 80-row blocks.

    Tile 0 uses dram_addr. Tiles 1..3 share w_base in separate HBM
    groups. The last tile takes the remainder, including partial groups.
    """
    if k <= 0 or k % 32 or not 0 < rows < 65536 or rows * k % 64:
        raise ValueError('invalid Q8_0 extent')
    step = 2 if k % 64 else 1
    unit = SG1_DUAL_ROWS * step
    groups = min((rows - 1) // (3 * unit), max(1, (rows + 2 * unit) // (4 * unit)))
    if not groups:
        raise ValueError('use fewer tiles for short projections')
    return SG1_QUAD_FLAG | (groups * step)



def sg1_dual_stride(rows, k):
    """Choose the aligned split nearest the midpoint for Q8_0."""
    if k <= 0 or k % 32 or not 0 < rows < 65536 or rows * k % 64:
        raise ValueError('invalid Q8_0 extent')
    step = 2 if k % 64 else 1
    blocks = max(1, (rows + SG1_DUAL_ROWS * step) //
                 (2 * SG1_DUAL_ROWS * step)) * step
    if blocks * SG1_DUAL_ROWS >= rows:
        raise ValueError('use one tile for short projections')
    return SG1_DUAL_FLAG | blocks
SG1_STRIPE_BEATS = 32
SG1_DEFAULT_PL_BEATS = 16
SG1_BEAT_BYTES = 64

# Public command field order; word ``i`` of a descriptor carries
# ``CMD_FIELDS[i]`` serialized as a little-endian 32-bit integer.
CMD_FIELDS = (
    'opcode',
    'evt',
    'seq',
    'fmt',
    'vec_op',
    'k',
    'w_base',
    'w_stride',
    'r_base',
    'a_base',
    'm_base',
    'dram_addr',
    'tmem_addr',
    'row_bytes',
    'rows',
    'dram_stride',
    'tmem_stride',
)

CMD_DESC_WORDS = len(CMD_FIELDS)
CMD_DESC_BYTES = 4 * CMD_DESC_WORDS

# Only k (5), dram_addr (11), and rows (14) may select a page slot.
# The upper tag bits must match exactly; low PARAM_SLOT_BITS select it.
PARAM_WORD_MARK = 0x7ffffc00  # below deployed DRAM; never aliases 0x80000000 + slot
CMD_INDIRECT_WORDS = (5, 11, 14)


def pack_indirect(slot):
    """Marker word selecting parameter-page ``slot`` for substitution."""
    if not 0 <= slot < PARAM_PAGE_SLOTS:
        raise ValueError(f'parameter slot {slot} out of range')
    return PARAM_WORD_MARK | slot


def is_indirect_word(word_index):
    """True when descriptor word ``word_index`` may carry the marker."""
    return word_index in CMD_INDIRECT_WORDS


# Completion records: two little-endian words, {seq, status}.
COMP_RECORD_WORDS = 2
COMP_RECORD_BYTES = 4 * COMP_RECORD_WORDS


def _enum_width(enum):
    """Unsigned bit width of an ``IntEnum`` used as an Amaranth shape."""
    return max(int(v) for v in enum).bit_length()


def command_field_shapes(hp):
    """Format-0 field bit widths for a validated parameter set.

    Returns ``[(name, bits), ...]`` in word order. Host words must be
    representable in these widths; the fetcher rejects a descriptor
    whose words carry bits above them.
    """
    return [
        ('opcode', _enum_width(Opcode)),
        ('evt', hp.evt_bits),
        ('seq', hp.seq_bits),
        ('fmt', _enum_width(Format)),
        ('vec_op', _enum_width(VecOp)),
        ('k', hp.lg_act_k + 1),
        ('w_base', hp.addr_width),
        ('w_stride', 32),
        ('r_base', hp.tmem_addr_width),
        ('a_base', hp.tmem_addr_width),
        ('m_base', hp.tmem_addr_width),
        ('dram_addr', hp.addr_width),
        ('tmem_addr', hp.tmem_addr_width),
        ('row_bytes', hp.row_bytes_bits),
        ('rows', hp.rows_bits),
        ('dram_stride', hp.addr_width),
        ('tmem_stride', hp.tmem_addr_width),
    ]


def pack_command(cmd, shapes=None):
    """Serialize one command into ``CMD_DESC_WORDS`` 32-bit integers.

    ``cmd`` maps field names to integers. With ``shapes`` (from
    :func:`command_field_shapes`) each value is checked to be
    representable in its field, mirroring the fetcher's RTL check.
    """
    if shapes is None:
        shapes = [(name, 32) for name in CMD_FIELDS]
    words = []
    for name, bits in shapes:
        if name not in cmd:
            raise KeyError(f'command field {name!r} missing')
        value = int(cmd[name])
        if value >> bits:
            raise ValueError(
                f'command field {name}={value:#x} does not fit {bits} bits')
        words.append(value)
    return words


def unpack_command(words, shapes=None):
    """Deserialize ``CMD_DESC_WORDS`` integers into a field dictionary."""
    if len(words) != CMD_DESC_WORDS:
        raise ValueError(f'expected {CMD_DESC_WORDS} words, got {len(words)}')
    if shapes is None:
        shapes = [(name, 32) for name in CMD_FIELDS]
    return {name: word for (name, _), word in zip(shapes, words)}


def pack_buffer(cmds, shapes=None):
    """Serialize a whole command buffer as little-endian bytes."""
    data = bytearray()
    for cmd in cmds:
        for word in pack_command(cmd, shapes):
            data += word.to_bytes(4, 'little')
    return bytes(data)


def fetch_length(count, beat_bytes):
    """Bytes the fetcher reads for ``count`` descriptors on ``beat_bytes``.

    Whole beats only: the tail padding past ``68 * count`` bytes must
    stay inside the host's allocation.
    """
    total = CMD_DESC_BYTES * count
    return (total + beat_bytes - 1) // beat_bytes * beat_bytes


def pack_completion(seq, status):
    """Serialize one completion record as little-endian bytes."""
    return int(seq).to_bytes(4, 'little') + int(status).to_bytes(4, 'little')


# Optional Qwen3 G4 diagnostic window. Each field is a 48-bit launch
# counter in a 64-bit read-only snapshot, using the existing launch reset.
CAPS_MM_STARVATION = 25
CAPS_SG1_STRIPED = 26
CAPS_PV_EARLY_WEIGHTS = 27
# Exact w_stride marker for unstriped Q8_0 k=64, rows=128 SMATMUL.
PV_EARLY_WEIGHTS_FLAG = 1 << 30

# Fused RMS quantization requires the pipelined quantizer and four
# vector multiplier groups. The scalar is read from the r_base beat.
CAPS_VEC_NORM_QUANT_ACT = 28

# GLU fold Phase B (2026-11-22, results/troom-qwen3-silu-glu-fusion):
# VEC_SILU_GLU implemented (VecOp 18 -- o_i = R(R(a_i*sigmoid(a_i)) *
# b_i), the fused VEC_SILU plus the gate*up product's one rounded
# multiply inside the same unary contexts; B is the up row, latched
# per context at accept). Always implemented in this source
# generation; the bit lets the host fused emission distinguish this
# image family from images whose vector unit rejects the opcode at
# accept.
CAPS_VEC_SILU_GLU = 29

# Per-row RMSNorm block ops (2026-12-02, the breakthrough plan's
# vector knob): RDC_SUMSQ_SEG (VecOp 20, one RDC_SUMSQ fold per
# ``rows``-element row of the block, ``n / rows`` words of one beat)
# and VEC_NORM_ROWS (VecOp 19, o_i = R(R(a_i * s_[i // rows]) * b_i),
# the per-row scalars read from the r_base beat, the gain repeated
# per row in the m_base region). For both the ``rows`` word is the
# row length: a power of two >= 4 dividing ``k``, with at most
# beat_bytes / 4 rows a command. Requires the VEC_NORM_QUANT_ACT
# producer chain's hardware (bit 28's condition).
CAPS_VEC_ROWS = 30

REG_MM_STARVATION = 0x200
MM_STARVATION_CLASSES = ('other', 'qk', 'pv')
# Mask bits: activation empty, required lane empty, payload short, scale
# short. The last two bits describe the decoder head when a lane is empty.
MM_STARVATION_MASKS = (1, 2, 3, 6, 7, 10, 11, 14, 15)
MM_STARVATION_FIELDS = (
    'commands',
    'run',
    'issue',
    'credit',
    'macs',
    'first_issue_wait',
    'payload_beats',
    'scale_beats',
    'payload_requests',
    'scale_requests',
    'payload_eligible_short',
    'scale_eligible_short',
    'payload_outstanding_gap',
    'scale_outstanding_gap',
    'dma_overlap',
) + tuple(f'mask_{mask:02x}' for mask in MM_STARVATION_MASKS)
MM_STARVATION_COUNTERS = tuple(f'{kind}_{field}'
                               for kind in MM_STARVATION_CLASSES
                               for field in MM_STARVATION_FIELDS)
REG_MM_STARVATION_END = REG_MM_STARVATION + 8 * len(MM_STARVATION_COUNTERS)
