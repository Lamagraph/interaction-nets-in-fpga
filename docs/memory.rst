.. _memory:

======
Memory
======

How the reduction core talks to the memory that holds the net, and why. Exact
types and signal timing are in the Haddock of ``Core.Memory``; where this page
and the code disagree, the code wins. This page describes the implemented
backends, cache and board integration; possible extensions are called out
explicitly.

Memory interface
================

The core must work with any memory without knowing how long it takes to answer.
So the core and the memory meet at one request/response interface with a
handshake, and the core infers nothing from elapsed cycles. The same interface is
meant for every level of a memory hierarchy, so levels can be stacked or replaced
without changing their neighbours. Everything that touches the net uses it: the
reduction core and the UART dump.

Rules (version 1):

1. A request is accepted in a cycle where it is present and ``ready`` is true. A
   client holds its request unchanged until it is accepted.
2. Every accepted request produces exactly one response, in request order.
3. At most one transaction is in flight. ``ready`` is false while a response is
   being delivered and during reset; requests presented then are ignored.
4. A response comes no earlier than the cycle after acceptance, writes included.
   The client must always consume it: there is no response-side backpressure.
5. A write acknowledgement means that a subsequent read observes the write.
6. Reset cancels the outstanding transaction. It does not restore memory
   contents, so restarting a reduction from the initial allocator state requires
   reloading the initial net.

The core uses ``Maybe Node`` as the cell. An empty cell is **data** (a read
returns "empty"), not the absence of a response; otherwise a client would wait
forever after reading a freed address.

Version 1 allows one request in flight. The core used to read one cell and write
another in the same cycle; that now takes two transactions, so reductions cost
more cycles. Widening the interface (a request carrying both a read and a write)
is possible if measurements show this matters, at the price of a more complex
cache.

Core behaviour
==============

A memory access is a pair of steps: issue the request and hold it until it is
accepted, then wait for the response, ignoring any response of another kind. The
core never proceeds on timing alone.

For one active pair the order is fixed:

1. read both active nodes;
2. clear both cells with acknowledged writes;
3. reduce;
4. for each external neighbour, read it and write it back with the recorded
   changes applied;
5. write the newly allocated nodes.

Clearing precedes every other write because the allocator can reuse the
addresses of the pair that was just consumed. Reduction is where addresses are
allocated, and it happens after the clears are acknowledged, so a reused address
is never overwritten by a stale clear.

Completion is a separate, terminal state entered when the allocator has no active
pair left. It raises ``done`` only after the last write is acknowledged, and stays
raised. Updating the root address during a reduction is not completion:
neighbours and new nodes may still need writing.

Ownership of the memory port
============================

``Core.Board.logicBoardWithMemory`` connects the core and UART dump to one
memory port. Its backend callback receives requests and the terminal CPU
``done`` level, and returns responses, permission to dump and backend-specific
outputs. The core keeps its logical address type; conversion to a backend index
is local to this composition, not the reduction algorithm.

The core owns the memory port until ``done``. Cached backends then flush all
dirty lines to backing memory, waiting for write acknowledgements; neither the
core nor the dump issues requests during this interval. Only after flush
completion does the UART dump start. ``done`` remains high throughout: the cache
latches one flush per assertion and accepts dump requests after completion
without requiring ``done`` to fall. Uncached backends permit dumping immediately
on ``done``. The clients never run together, so no arbiter is needed. A second
client (for example an allocator that keeps its free list in memory) would
require one.

The dump uses the same interface, not a second raw RAM port. It reads cells in
ascending address order, skips empty cells, and holds each populated cell on its
output until the consumer reports it as transmitted. The UART reports that only
when the final byte of the node has been accepted, not when its byte counter
reaches the last index. A dump is one pass per reset and does not wrap.

Backend boundaries
==================

``Core.Memory.Bram.blockRamMemory`` uses Clash's inferred ``blockRam`` primitive,
not a separately generated ``gowin_bsram`` IP. Technology mapping to device
BSRAM is the synthesis tool's job. There is no vendor BSRAM helper/master in
this path; add a vendor primitive only if inference cannot meet a measured
requirement.

DDR is split into three layers to keep processor policy out of peripheral
bindings:

- ``Protocols.Axi.Helper`` describes the bus, independently of DDR and the core.
- ``Protocols.Ddr.Helper`` and ``Protocols.Ddr.GowinController`` describe and bind
  the actual Gowin IP configuration. The binding exposes physical pins,
  clocks, calibration and maintenance, but does not issue transactions.
- ``Core.Memory.Ddr`` translates cell or line memory requests to that bus. Its
  Haddock defines cell packing, transaction restrictions and error handling.
  ``Core.Memory.Cache`` sits above the line adapter and owns cache policy,
  independently of whether the backing memory is BRAM or DDR.

The old ``Protocols.DDR.Axi`` adapter is replaced by ``Core.Memory.Ddr``;
calibration is now a separate input rather than an AXI field. Bus constants
are driven by the adapter, not left for top-level tie-offs. This organization
also lets other clients use the controller without depending on ``Core``.

The Gowin IP lacks some optional AXI4 ports; the binding documents which
sidebands have no hardware counterpart. A full interface type does not imply
that this controller or these restricted adapters support every AXI feature.

Backend selection and bring-up
=============================

``Core.Board`` owns the shared composition and the four backend compositions;
it has no top entity. Backend selection is at elaboration time, not a runtime
multiplexer: the Clash module passed to ``gprj-processor.sh`` selects the top.

.. list-table::
   :header-rows: 1

   * - Configuration
     - Composition
     - Selection
   * - A: uncached BRAM
     - ``logicBoard``
     - ``Core.Core``; the original top-level ports.
   * - B: cached BRAM
     - ``logicBoardCachedBram``
     - Reusable composition with inferred BRAM as the line backing store;
       no board top.
   * - C: uncached DDR
     - ``logicBoardDdr``
     - Reusable composition; no board top after the split. Add a top if the
       bring-up configuration is needed.
   * - D: BSRAM cache + external DDR
     - ``logicBoardCachedDdr``
     - ``Core.Core2L`` with ``--ddr3``; the default DDR configuration.

Every composition uses the same initial net and shared core/flush/dump logic.
The DDR top exposes flat named physical DDR ports (DQ and DQS use bidirectional
signals), calibration and sticky-error outputs, and four 32-bit cache counters.
The uncached compositions expose no cache counters. In D they remain live during
both reduction and dumping, so capture them before dump traffic when comparing
reduction-only work. Counter field semantics are defined by ``CacheStats`` in
``Core.Memory.Cache``.

``Core.Memory.Init.initializeMemory`` first copies every initial cell from a
synchronous ROM into downstream memory, waiting for each write acknowledgement
before advancing. It masks client requests/responses until the final write is
acknowledged. ``Core.Memory.Ddr.initializedDdrMemory`` combines this loader with
the single-cell AXI adapter for C. D uses ``initializedDdrLineMemory`` to load
ROM lines directly into DDR, below the initially invalid cache; calibration
naturally stalls the loader's writes. All cells, including empty ones, are
initialized on every reset of the DDR path. An AXI error blocks client traffic
until reset instead of letting the core consume erroneous data. A and B use
BRAM's elaborated initial image, not a reset-time ROM reload: reset alone does
not restore their modified backing memory.

The DDR top connects ``Protocols.Ddr.GowinPll`` and the controller using the PLL
stop/enable feedback from the demo. It clocks the core, loader and UART from
controller ``clk_out``; the old BRAM clock is not used for AXI transactions.
UI reset asserts on external reset, lost PLL lock or controller reset, then
releases synchronously to the UI clock. Keep reset coherent: resetting a master
alone cannot revoke an accepted AXI transfer.

The generated vendor implementations are not included by these bindings.
Before building a DDR bitstream:

- Add matching ``Gowin_PLL`` and ``DDR3_Memory_Interface_Top`` generated IP,
  including their timing/placement constraints, to the Gowin project.
- Match the PLL reference input to ``Dom`` and the actual board clock. The
  checked-in configuration assumes a 50 MHz oscillator: ``Core.Board`` declares
  ``CustomDom`` as 50 MHz, ``hdl/create-ips.tcl`` sets ``CLKIN_FREQ 50.000``,
  and the UART IP uses ``UART_MASTER_SYSCLK=50``. The memory/UI domains in
  ``Core.Core2L`` describe the demo's 400 MHz / 100 MHz configuration, not a
  runtime frequency generator; update them together with the IP configuration
  if the board differs. ``createDomain`` only declares the period for timing;
  it does not generate or divide the clock.
- Regenerate/reconfigure the UART IP for the UI clock and intended baud rate;
  its clock changes when switching from the BRAM domain.
- Map the DDR top's named package ports to the board and include generated DDR
  constraints. The existing board CST is not a complete DDR pinout.

The bindings are not behavioral simulation models. Synthesis, timing closure,
calibration and a board-level memory check still need to be performed for the
actual generated IP and hardware.

Contract with the allocator
===========================

The allocator is developed separately. The memory side gives it:

- one linear address space of cells ``0 … N−1``, accessed the same way wherever
  a cell physically lives;
- data correctness: a read returns the last value written.

The allocator must not know about caches, DDR3, lines or slots.

``MemoryManager`` is currently a placeholder inside the core state, and it does
not scale: it keeps one bit per cell in registers and finds a free cell by
scanning. It works while the cell count is small, and it must be replaced before
the address space grows to external-memory size.

Possible extensions, to be agreed with the allocator's author: a hint to the
cache that an address was just allocated and need not be fetched, and allocator
access to memory as a second client.

Cache and line transfers
========================

D has two levels: external DDR3 holds the net, inferred block RAM is the
first-level cache. B reuses that cache with a BRAM line store instead of DDR.
The request/response interface above is the boundary between levels.

Granularity
-----------

Between the core and the first memory the unit is one cell. Between the cache
and its backing memory the unit is a line. The concrete board configuration
uses four cells per line and four cache slots. The DDR line adapter transfers
one zero-extended cell per 256-bit AXI beat, in ascending cell order; four cells
therefore use one four-beat INCR burst, not one packed beat. The same line
layout is used by the ROM loader and BRAM backing store.

The cache requires power-of-two line count, line size and slot count, with no
more slots than backing lines. The DDR line adapter additionally limits a line
to 128 cells, a packed cell to 256 bits, and line-index bits plus line-offset
bits to 25. Its alignment ensures bursts never cross a 4 KiB boundary. Exact
type constraints and error checks are defined in the respective modules.

Cache
-----

``Core.Memory.Cache.cacheMemory`` is direct-mapped, write-back, write-allocate
and blocking, with one request in flight; line size and slot count are
parameters. Data and tags are held together in inferred block RAM; valid and
dirty bits live in registers so reset invalidates every slot without clearing
RAM. The stored tag is the full backing-line index, including the redundant
slot bits; write-back can therefore reuse it directly as a downstream address.

- A **line** is several consecutive cells, transferred as one DDR3 burst in D.
  A **slot**
  holds one line in block RAM. The **index** (derived from the address) selects
  the slot; the **tag** (high address bits) says which line is there; the
  **offset** selects the cell. **valid** means the slot holds something;
  **dirty** means it was modified and external memory is stale.
- Splitting an address is free (wiring). For a 20-bit address, 4 cells per line
  and 256 slots: tag bits 19–10, index 9–2, offset 1–0. Two addresses with the
  same index evict each other; associativity can be added if measurements show
  many conflicts.
- **Read:** tag match with valid is a hit and answers after the synchronous
  cache RAM access, never in the acceptance cycle. Otherwise a miss:
  a valid and dirty slot is first written down (write-back), then the wanted line
  is read (fill). The core waits.
- **Write:** on a hit write the slot and set dirty; nothing goes down. On a miss
  fill first, then write.
- **flush** writes all dirty lines down before reporting completion and
  permitting the result dump; **reset** invalidates the cache, discarding any
  unflushed dirty contents. Cache block RAM is not cleared; a slot is overwritten
  on a miss. Reset must therefore not be used in place of flush when preserving
  a result matters.
