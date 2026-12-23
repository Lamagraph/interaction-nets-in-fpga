{-# LANGUAGE AllowAmbiguousTypes #-}

{- |
Module      : Core.Core
Description : Top-level wiring of CPU and RAM; the `topEntity` fixture

Closes the hardware loop: `logicBroad` instantiates the CPU FSM ("Core.CPU")
together with a @blockRam@ holding the net, and feeds each cycle's RAM read
data back as the next cycle's CPU input. @topEntity@ fixes all parameters —
2 secondary ports, 4 nodes (the EDSL rule set's ceiling), 2 edges, the
`LambdaLabels` label set declared in "NetSpec.Lambda" — the initial net
compiled from the spec config "NetSpec.Examples.Lambda.selfApplyIdentity"
(the fixture \((\lambda x. x)(\lambda y. y)\)) by
"Core.Concrete.FromConfig.loadConfig", its @MemoryManager@ and root node
address 0.

Timing: the RAM answers in one cycle and the CPU input is registered, so the
node fetched for an address issued in cycle @t@ is processed in cycle @t + 2@.

The repository's @docs/architecture.md@ describes the pipeline and the CPU
FSM this wiring implements; @docs/build.md@ covers HDL generation.
-}
module Core.Core where

import Clash.Annotations.TH
import Clash.Prelude
import Core.CPU
import Core.Concrete.TopState (topInitialMM, topInitialNet)
import Core.Loader
import Core.MemoryManager.MemoryManager
import Core.Node
import INet.Define ()
import INet.Net
import NetSpec.Lambda (LambdaLabels (..))

{- | One reduction processor: CPU FSM plus the RAM with the net.

Each cycle the CPU emits a `RamForm` (read address plus optional write
payload). The read half is answered by the RAM one cycle later and arrives at
the CPU two cycles after the request (one cycle RAM latency plus the input
register @i@); `logicBroad` compensates for that with the @Delay*@ phases of
the FSM. The output is the address of the current root node — the result of
the whole computation once the FSM reaches `Done`.
-}
logicBroad ::
  forall portsNumber nodesNumber edgesNumber agentType dom.
  ( KnownNat portsNumber
  , KnownNat nodesNumber
  , KnownNat edgesNumber
  , KnownDomain dom
  , INet agentType nodesNumber edgesNumber portsNumber
  , nodesNumber <= CellsNumber
  , HiddenClockResetEnable dom
  , NFDataX agentType
  , Show agentType
  , Eq agentType
  ) =>
  Vec CellsNumber (Maybe (Node portsNumber agentType)) ->
  AddressNumber ->
  MemoryManager ->
  Signal dom AddressNumber
logicBroad initialNet initialRootNodeAddress initialMemoryManager = _nextRootNodeAddress <$> o
 where
  ram = exposeEnable (blockRam initialNet)
  initialCPUIn = CPUIn def

  i = register initialCPUIn nextInput
  o =
    mealyCore @portsNumber @nodesNumber @edgesNumber @agentType initialMemoryManager initialRootNodeAddress i

  nextLoadedNode = delayedMaybeRam ram (_ramForm <$> o)

  nextInput = CPUIn <$> (makeLoadedNodeFromRamForm <$> nextLoadedNode <*> (_ramForm <$> o))

  makeLoadedNodeFromRamForm n ramForm = LoadedNode <$> n <*> (fst <$> ramForm)

{- | Synthesizable top level: net \((\lambda x. x)(\lambda y. y)\) on the
@LambdaLabels@ rule set of "INet.Define" (agent set declared in
"NetSpec.Lambda"). Returns the root node address stream (fixed at 0
during the initial cycles of the FSM).

The node ceiling is 4 because the EDSL set's duplicator rules allocate up to
two copies plus two fans; the hand-written set only needed 2.

The initial net and @MemoryManager@ are compiled from the spec config
"NetSpec.Examples.Lambda.selfApplyIdentity" by
"Core.Concrete.FromConfig.loadConfig" and spliced in as literals by
'topInitialNet' and 'topInitialMM' (see "Core.Concrete.TopState" for why
the load happens at compile time rather than at elaboration).
-}
topEntity ::
  "clk" ::: Clock System ->
  "rst" ::: Reset System ->
  "en" ::: Enable System ->
  "rootNodeAddress" ::: Signal System AddressNumber
topEntity =
  exposeClockResetEnable
    ( (logicBroad @2 @4 @2 @LambdaLabels)
        net
        0
        mm
    )
 where
  net = $(topInitialNet)
  mm = $(topInitialMM)
{-# NOINLINE topEntity #-}

makeTopEntity 'topEntity
