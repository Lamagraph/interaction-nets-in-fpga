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
) where

import Clash.Prelude
import Core.CPU (CPUIn (..), CPUOut (..), mealyCore)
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

-- | Backend-independent core, flush and UART dump composition.
logicBoardWithMemory ::
  forall portsNumber nodesNumber edgesNumber agentType dom extra.
  (BoardConstraints portsNumber nodesNumber edgesNumber agentType dom) =>
  ( Signal dom (ToMem (Index CellsNumber) (MemoryCell portsNumber agentType)) ->
    Signal dom Bool ->
    (Signal dom (FromMem (MemoryCell portsNumber agentType)), Signal dom Bool, extra)
  ) ->
  AddressNumber ->
  MemoryManager ->
  (Signal dom AddressNumber, Signal dom Bit, extra)
logicBoardWithMemory backend initialRootNodeAddress initialMemoryManager =
  (_nextRootNodeAddress <$> o, tx, extra)
 where
  o =
    mealyCore @portsNumber @nodesNumber @edgesNumber @agentType
      initialMemoryManager
      initialRootNodeAddress
      (CPUIn <$> memory)
  done = _done <$> o
  (memory, dumpAllowed, extra) = backend request done
  dumpStart = done .&&. dumpAllowed
  request = mux done (mux dumpStart dumpRequest (pure (ToMem Nothing))) (toMemoryAddress . _toMem <$> o)
  (dumpRequest, nextLoadedNode) = dumpMemory dumpStart (fromEnable byteTransmitted) memory
  (tx, byteTransmitted) = transmitNodeByUart nextLoadedNode

  toMemoryAddress (ToMem r) = ToMem (convert <$> r)
  convert (MemRead address) = MemRead (fromIntegral address)
  convert (MemWrite address cell) = MemWrite (fromIntegral address) cell

-- | A: original uncached BRAM composition; its public interface is unchanged.
logicBoard ::
  forall portsNumber nodesNumber edgesNumber agentType dom.
  (BoardConstraints portsNumber nodesNumber edgesNumber agentType dom) =>
  Vec CellsNumber (MemoryCell portsNumber agentType) ->
  AddressNumber ->
  MemoryManager ->
  (Signal dom AddressNumber, Signal dom Bit)
logicBoard initialNet initialRootNodeAddress initialMemoryManager = (root, tx)
 where
  (root, tx, ()) =
    logicBoardWithMemory @portsNumber @nodesNumber @edgesNumber @agentType
      (\request done -> (blockRamMemory initialNet request, done, ()))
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
  (Signal dom AddressNumber, Signal dom Bit, Signal dom CacheStats)
logicBoardCachedBram initialNet =
  logicBoardWithMemory @portsNumber @nodesNumber @edgesNumber @agentType backend
 where
  backend request done = (memory, flushed, stats)
   where
    (memory, lineRequest, flushed, stats) =
      cacheMemory (SNat @CacheSlots) (SNat @CacheLineSize) request done lineMemory
    lineMemory = blockRamMemory (unconcat (SNat @CacheLineSize) initialNet) lineRequest

-- | C: ROM-initialized uncached DDR, with calibration and AXI in the UI domain.
logicBoardDdr ::
  forall portsNumber nodesNumber edgesNumber agentType dom.
  ( BoardConstraints portsNumber nodesNumber edgesNumber agentType dom
  , BitSize (MemoryCell portsNumber agentType) <= 256
  ) =>
  Vec CellsNumber (MemoryCell portsNumber agentType) ->
  AddressNumber ->
  MemoryManager ->
  Signal dom Bool ->
  Signal dom DdrAxiIn ->
  (Signal dom AddressNumber, Signal dom Bit, Signal dom DdrAxiOut, Signal dom Bool)
logicBoardDdr initialNet initialRootNodeAddress initialMemoryManager calibrated axi =
  (root, tx, axiOut, memoryFailed)
 where
  (root, tx, (axiOut, memoryFailed)) =
    logicBoardWithMemory @portsNumber @nodesNumber @edgesNumber @agentType
      backend
      initialRootNodeAddress
      initialMemoryManager
  backend request done = (memory, done, (bus, failed))
   where
    (memory, bus, failed) = initializedDdrMemory initialNet request calibrated axi

{- | D: inferred-BSRAM write-back cache over ROM-initialized external DDR.
The terminal CPU done level requests a one-shot flush. Dump reads then use the
same cache port with done still high; dirty lines are already committed to DDR.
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
  Signal dom DdrAxiIn ->
  ( Signal dom AddressNumber
  , Signal dom Bit
  , Signal dom DdrAxiOut
  , Signal dom Bool
  , Signal dom CacheStats
  )
logicBoardCachedDdr initialNet initialRootNodeAddress initialMemoryManager calibrated axi =
  (root, tx, axiOut, memoryFailed, cacheStats)
 where
  (root, tx, (axiOut, memoryFailed, cacheStats)) =
    logicBoardWithMemory @portsNumber @nodesNumber @edgesNumber @agentType
      backend
      initialRootNodeAddress
      initialMemoryManager
  backend request done =
    (mux failed (pure (FromMem False Nothing)) memory, flushed .&&. (not <$> failed), (bus, failed, stats))
   where
    (memory, lineRequest, flushed, stats) =
      cacheMemory (SNat @CacheSlots) (SNat @CacheLineSize) request done lineMemory
    (lineMemory, bus, failed) =
      initializedDdrLineMemory
        (SNat @CacheLineSize)
        (unconcat (SNat @CacheLineSize) initialNet)
        lineRequest
        calibrated
        axi

createDomain vSystem{vName = "CustomDom", vPeriod = hzToPeriod 50e6, vResetPolarity = ActiveLow}

type PortsNumber = 2
type NodesNumber = 2
type EdgesNumber = 2
type AgentType = AgentSimpleLambda
type Dom = CustomDom
