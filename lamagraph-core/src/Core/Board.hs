{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Core.Board (
  BoardConstraints,
  MemoryCell,
  CacheLineSize,
  CacheSlots,
  PortsNumber,
  NodesNumber,
  EdgesNumber,
  AgentType,
  AddressNumber,
  Dom,
  CustomDom,
  vCustomDom,
  logicBoardWithMemory,
  logicBoard,
  logicBoardCachedBram,
  logicBoardDdr,
  logicBoardCachedDdr,
  ledsBoard,
  buttonPress,
) where

import Clash.Prelude
import Core.CPU (CPUIn (..), CPUOut (..), mealyCoreWithEnable)
import Core.Concrete.ReduceRulesLambda (AgentSimpleLambda)
import Core.Memory.Bram (blockRamMemory, dumpMemory)
import Core.Memory.Cache (CacheStats, cacheMemory)
import Core.Memory.Ddr (initializedDdrLineMemory, initializedDdrMemory)
import Core.Memory.Memory (FromMem (..), MemReq (..), ToMem (..))
import Core.MemoryManager.MemoryManager (MemoryManager)
import Core.Node (AddressNumber, CellsNumber, Node)
import INet.Net (INet)
import Protocols.Ddr.Helper (DdrAxiIn, DdrAxiOut)
import Protocols.Uart.GowinMaster (transmitNodeByUart)

type BoardConstraints portsNumber nodesNumber edgesNumber agentType dom =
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
  , BitPack (Node portsNumber agentType)
  , BitPack agentType
  , 1 <= portsNumber
  )

type MemoryCell portsNumber agentType = Maybe (Node portsNumber agentType)

type CacheLineSize = 4
type CacheSlots = 4

{- | Backend-independent core, flush and UART dump composition.

The backend receives the memory request and terminal @done@ level and returns
the response stream, dump permission, CPU-ready flag and backend-specific
@extra@ outputs. The CPU advances only when both @run@ and the backend-ready
flag are high; @run@ must already be debounced, synchronized to @dom@ and
latched by the caller (see 'buttonPress'). While disabled the CPU stays in its
initial state and issues no request.

The dump is started by a one-cycle request: automatically once @done@ and
@dumpAllowed@ are both high (@autoDump@), or by a @press@ pulse. A press while
@done@ is low or while the backend is still flushing is ignored. The dump then
scans the memory once; a later press restarts it from the first cell. @press@
must already be debounced and synchronized to @dom@ (see 'buttonPress').
-}
logicBoardWithMemory ::
  forall portsNumber nodesNumber edgesNumber agentType dom extra.
  (BoardConstraints portsNumber nodesNumber edgesNumber agentType dom) =>
  ( Signal dom (ToMem (Index CellsNumber) (MemoryCell portsNumber agentType)) ->
    Signal dom Bool ->
    ( Signal dom (FromMem (MemoryCell portsNumber agentType))
    , Signal dom Bool
    , Signal dom Bool
    , extra
    )
  ) ->
  Bool ->
  Signal dom Bool ->
  Signal dom Bool ->
  AddressNumber ->
  MemoryManager ->
  (Signal dom AddressNumber, Signal dom Bit, Signal dom Bool, extra)
logicBoardWithMemory backend autoDump run press initialRootNodeAddress initialMemoryManager =
  (_nextRootNodeAddress <$> o, tx, done, extra)
 where
  o =
    mealyCoreWithEnable @portsNumber @nodesNumber @edgesNumber @agentType
      (run .&&. cpuReady)
      initialMemoryManager
      initialRootNodeAddress
      (CPUIn <$> memory)
  done = _done <$> o
  (memory, dumpAllowed, cpuReady, extra) = backend request done

  trigger
    | autoDump = (not <$> dumpEnabled) .||. press
    | otherwise = press
  dumpFire = done .&&. dumpAllowed .&&. trigger

  dumpEnabled = register False (dumpEnabled .||. dumpFire)
  request =
    mux
      done
      (mux dumpEnabled dumpRequest (pure (ToMem Nothing)))
      (toMemoryAddress . _toMem <$> o)
  (dumpRequest, nextLoadedNode) = dumpMemory dumpFire (fromEnable byteTransmitted) memory
  (tx, byteTransmitted) = transmitNodeByUart nextLoadedNode

  toMemoryAddress (ToMem r) = ToMem (convert <$> r)
  convert (MemRead address) = MemRead (fromIntegral address)
  convert (MemWrite address cell) = MemWrite (fromIntegral address) cell

{- | A: original uncached BRAM composition. The dump is button-triggered and can
be re-triggered from the board button.
-}
logicBoard ::
  forall portsNumber nodesNumber edgesNumber agentType dom.
  (BoardConstraints portsNumber nodesNumber edgesNumber agentType dom) =>
  Vec CellsNumber (MemoryCell portsNumber agentType) ->
  AddressNumber ->
  MemoryManager ->
  Signal dom Bool ->
  (Signal dom AddressNumber, Signal dom Bit, Signal dom Bool)
logicBoard initialNet initialRootNodeAddress initialMemoryManager press = (root, tx, done)
 where
  (root, tx, done, ()) =
    logicBoardWithMemory @portsNumber @nodesNumber @edgesNumber @agentType
      (\request doneSignal -> (blockRamMemory initialNet request, doneSignal, pure True, ()))
      False
      (pure True)
      press
      initialRootNodeAddress
      initialMemoryManager

{- | B: the same cache as DDR, backed by inferred BRAM lines for reuse without
a DDR controller. Flush completes before the UART dump starts.
-}
logicBoardCachedBram ::
  forall portsNumber nodesNumber edgesNumber agentType dom.
  (BoardConstraints portsNumber nodesNumber edgesNumber agentType dom) =>
  Vec CellsNumber (MemoryCell portsNumber agentType) ->
  AddressNumber ->
  MemoryManager ->
  Signal dom Bool ->
  ( Signal dom AddressNumber
  , Signal dom Bit
  , Signal dom Bool
  , Signal dom CacheStats
  )
logicBoardCachedBram initialNet initialRootNodeAddress initialMemoryManager press =
  logicBoardWithMemory @portsNumber @nodesNumber @edgesNumber @agentType
    backend
    False
    (pure True)
    press
    initialRootNodeAddress
    initialMemoryManager
 where
  backend request done = (memory, flushed, pure True, stats)
   where
    (memory, lineRequest, flushed, stats) =
      cacheMemory (SNat @CacheSlots) (SNat @CacheLineSize) request done lineMemory
    lineMemory = blockRamMemory (unconcat (SNat @CacheLineSize) initialNet) lineRequest

{- | C: ROM-initialized uncached DDR, with calibration and AXI in the UI domain.
The dump is button-triggered only.
-}
logicBoardDdr ::
  forall portsNumber nodesNumber edgesNumber agentType dom.
  ( BoardConstraints portsNumber nodesNumber edgesNumber agentType dom
  , BitSize (MemoryCell portsNumber agentType) <= 256
  ) =>
  Vec CellsNumber (MemoryCell portsNumber agentType) ->
  AddressNumber ->
  MemoryManager ->
  Signal dom Bool ->
  Signal dom Bool ->
  Signal dom DdrAxiIn ->
  ( Signal dom AddressNumber
  , Signal dom Bit
  , Signal dom Bool
  , Signal dom DdrAxiOut
  , Signal dom Bool
  )
logicBoardDdr initialNet initialRootNodeAddress initialMemoryManager press calibrated axi =
  (root, tx, done, axiOut, memoryFailed)
 where
  (root, tx, done, (axiOut, memoryFailed)) =
    logicBoardWithMemory @portsNumber @nodesNumber @edgesNumber @agentType
      backend
      False
      (pure True)
      press
      initialRootNodeAddress
      initialMemoryManager
  backend request doneSignal =
    (memory, doneSignal, calibrated .&&. initialized .&&. (not <$> failed), (bus, failed))
   where
    (memory, bus, failed, initialized) = initializedDdrMemory initialNet request calibrated axi

{- | D: inferred-BSRAM write-back cache over ROM-initialized external DDR.
The CPU starts only when @run@ is high, calibration has completed and all
initial lines have been copied to DDR; @run@ is latched by the caller. The
terminal CPU done level requests a one-shot flush. Dump reads then use the
same cache port after a button press; dirty lines are already committed to DDR.
-}
logicBoardCachedDdr ::
  forall portsNumber nodesNumber edgesNumber agentType dom.
  ( BoardConstraints portsNumber nodesNumber edgesNumber agentType dom
  , BitSize (MemoryCell portsNumber agentType) <= 256
  ) =>
  Vec CellsNumber (MemoryCell portsNumber agentType) ->
  AddressNumber ->
  MemoryManager ->
  Signal dom Bool ->
  Signal dom Bool ->
  Signal dom Bool ->
  Signal dom DdrAxiIn ->
  ( Signal dom AddressNumber
  , Signal dom Bit
  , Signal dom Bool
  , Signal dom DdrAxiOut
  , Signal dom Bool
  , Signal dom CacheStats
  , Signal dom Bool
  )
logicBoardCachedDdr initialNet initialRootNodeAddress initialMemoryManager run press calibrated axi =
  (root, tx, done, axiOut, memoryFailed, cacheStats, initialized)
 where
  (root, tx, done, (axiOut, memoryFailed, cacheStats, initialized)) =
    logicBoardWithMemory @portsNumber @nodesNumber @edgesNumber @agentType
      backend
      False
      run
      press
      initialRootNodeAddress
      initialMemoryManager
  backend request doneSignal =
    ( mux failed (pure (FromMem False Nothing)) memory
    , flushed .&&. (not <$> failed)
    , calibrated .&&. initializedDdr .&&. (not <$> failed)
    , (bus, failed, stats, initializedDdr)
    )
   where
    (memory, lineRequest, flushed, stats) =
      cacheMemory (SNat @CacheSlots) (SNat @CacheLineSize) request doneSignal lineMemory
    (lineMemory, bus, failed, initializedDdr) =
      initializedDdrLineMemory
        (SNat @CacheLineSize)
        (unconcat (SNat @CacheLineSize) initialNet)
        lineRequest
        calibrated
        axi

ledsBoard ::
  forall dom.
  (HiddenClockResetEnable dom) =>
  Signal dom Bool ->
  Signal dom Bool ->
  Signal dom Bool ->
  Signal dom (BitVector 4)
ledsBoard calibrated initialized done =
  pack
    <$> bundle
      ( (boolToBit <$> (not <$> done))
          :> (boolToBit <$> (not <$> initialized))
          :> (boolToBit <$> (not <$> calibrated))
          :> heartbeat
          :> Nil
      )
 where
  heartbeat = msb <$> counter
  counter = register 0 (counter + 1) :: Signal dom (Unsigned 25)

buttonPress ::
  forall dom.
  (HiddenClockResetEnable dom) =>
  Signal dom Bit ->
  Signal dom Bool
buttonPress raw = pressed .&&. (not <$> register False pressed)
 where
  sync0 = register False (not <$> (bitToBool <$> raw))
  sync1 = register False sync0
  changed = sync1 ./=. stable
  settled = (== maxBound) <$> settleCount
  settleCount =
    register 0 (mux changed (satSucc SatBound <$> settleCount) (pure 0)) ::
      Signal dom (Unsigned 19)
  stable = register False (mux (changed .&&. settled) sync1 stable)
  pressed = stable

createDomain vSystem{vName = "CustomDom", vPeriod = hzToPeriod 50e6, vResetPolarity = ActiveLow}

type PortsNumber = 2
type NodesNumber = 2
type EdgesNumber = 2
type AgentType = AgentSimpleLambda
type Dom = CustomDom
