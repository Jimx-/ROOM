"""GROOM launch counters, enabled by core_params['perf_counters'].

The controller samples every cycle with core enable and global busy asserted.
It publishes the last completed window after the sample pipeline drains.
All cores share the window, including any idle tail after an individual core
finishes. Each counter wraps at 64 bits.

Controller byte offsets (present only in profiling builds):
  0x20: status, bit 0 snapshot ready, bit 1 collecting or draining,
        bits 31:16 ABI version (1)
  0x24: flat counter index, read/write
  0x28: selected snapshot low word
  0x2c: selected snapshot high word

Indices are cluster-major. Each cluster contributes CORE_EVENTS for each
local core in ascending order, then CLUSTER_EVENTS. Out-of-range reads
return zero. Poll snapshot ready and read both words before the next launch.

The first four counters partition the window. Pre-arbitration reasons count
queued-unselected cycles with at least one rejection of that kind. Final
reasons count selected-blocked cycles. Reasons within either group overlap.
Wait counters count cycles without a dispatch and with a nonempty active
mask. Barrier wait includes warps draining memory before arrival. Zero-active
and core-busy cycles are independently counted over the entire window.

Cluster copy counters count busy cycles and handshakes at the engine command,
TileLink A, TileLink D and engine completion interfaces, respectively. All
five read zero when async copy is disabled.
"""

from amaranth import *


# ABI order within each core or cluster.
CORE_EVENTS = (
    'dispatched', 'selected_blocked', 'queued_unselected', 'no_candidate',
    'pre_int_scoreboard', 'pre_fp_scoreboard', 'pre_lsu',
    'final_int_scoreboard', 'final_fp_scoreboard', 'final_lsu',
    'final_pipeline', 'all_copy_wait', 'all_barrier_wait', 'all_copy_or_barrier',
    'no_active_warps', 'core_busy',
)
CLUSTER_EVENTS = (
    'copy_busy', 'copy_commands', 'copy_read_requests', 'copy_return_beats',
    'copy_completions',
)


def snapshot_events(m, events, snapshots, running):
    # Sample locally. The delayed running bit travels with the samples so
    # the first and last cycles are included even across a core reset.
    sampled = Signal(len(events))
    sample_valid = Signal()
    counting = Signal()
    m.d.sync += [
        sampled.eq(Cat(events)),
        sample_valid.eq(running),
        counting.eq(sample_valid),
    ]
    for event, snapshot in zip(sampled, snapshots):
        count = Signal(64)
        with m.If(sample_valid):
            m.d.sync += count.eq(Mux(counting, count, 0) + event)
        with m.Elif(counting):
            m.d.sync += snapshot.eq(count)
