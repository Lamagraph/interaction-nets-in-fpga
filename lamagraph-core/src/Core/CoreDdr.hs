{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- Uncomment and regenerate HDL to use DDR instead of BRAM.
-- #define USE_DDR

module Core.Core where

import Clash.Annotations.TH
import Clash.Prelude
import Core.CPU
import Core.Concrete.Initial (initialIdApplyToIdMM, initialIdApplyToIdNode)
import Core.Concrete.ReduceRulesLambda
import Core.Memory.Bram
import Core.Memory.Ddr (initializedDdrMemory)
import Core.Memory.Memory
import Core.MemoryManager.MemoryManager
import Core.Node
import INet.Net
import Protocols.Ddr.Helper
import Protocols.Uart.GowinMaster

#ifdef USE_DDR
import Protocols.Ddr.GowinController (gowinControllerDdr)
import Protocols.Ddr.GowinPll (gowinPll)
#endif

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

{- | Backend-independent core and dump. The core owns the port until done;
the dump owns it afterwards. Neither client assumes a memory latency.
-}
logicBoardWithMemory ::
  forall portsNumber nodesNumber edgesNumber agentType dom.
  (BoardConstraints portsNumber nodesNumber edgesNumber agentType dom) =>
  AddressNumber ->
  MemoryManager ->
  Signal dom (FromMem (MemoryCell portsNumber agentType)) ->
  ( Signal dom (ToMem (Index CellsNumber) (MemoryCell portsNumber agentType))
  , Signal dom AddressNumber
  , Signal dom Bit
  )
logicBoardWithMemory initialRootNodeAddress initialMemoryManager memory =
  (request, _nextRootNodeAddress <$> o, tx)
 where
  o =
    mealyCore @portsNumber @nodesNumber @edgesNumber @agentType
      initialMemoryManager
      initialRootNodeAddress
      (CPUIn <$> memory)
  done = _done <$> o

  request = mux done dumpRequest (toMemoryAddress . _toMem <$> o)
  (dumpRequest, nextLoadedNode) = dumpMemory done (fromEnable byteTransmitted) memory
  (tx, byteTransmitted) = transmitNodeByUart nextLoadedNode

  toMemoryAddress (ToMem r) = ToMem (convert <$> r)
  convert (MemRead address) = MemRead (fromIntegral address)
  convert (MemWrite address cell) = MemWrite (fromIntegral address) cell

-- | Original BRAM composition; its public interface is unchanged.
logicBoard ::
  forall portsNumber nodesNumber edgesNumber agentType dom.
  (BoardConstraints portsNumber nodesNumber edgesNumber agentType dom) =>
  Vec CellsNumber (MemoryCell portsNumber agentType) ->
  AddressNumber ->
  MemoryManager ->
  (Signal dom AddressNumber, Signal dom Bit)
logicBoard initialNet initialRootNodeAddress initialMemoryManager = (root, tx)
 where
  (request, root, tx) =
    logicBoardWithMemory @portsNumber @nodesNumber @edgesNumber @agentType
      initialRootNodeAddress
      initialMemoryManager
      memory
  memory = blockRamMemory initialNet request

{- | DDR composition with the same initial image and client protocol as BRAM.
The caller supplies controller calibration/AXI wiring in the UI clock domain.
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
  Signal dom DdrAxiIn ->
  (Signal dom AddressNumber, Signal dom Bit, Signal dom DdrAxiOut, Signal dom Bool)
logicBoardDdr initialNet initialRootNodeAddress initialMemoryManager calibrated axi =
  (root, tx, axiOut, memoryFailed)
 where
  (request, root, tx) =
    logicBoardWithMemory @portsNumber @nodesNumber @edgesNumber @agentType
      initialRootNodeAddress
      initialMemoryManager
      memory
  (memory, axiOut, memoryFailed) = initializedDdrMemory initialNet request calibrated axi

createDomain vSystem{vName = "CustomDom", vPeriod = hzToPeriod 15e6, vResetPolarity = ActiveLow}

-- Domain declarations must match the generated DDR/PLL configuration.
-- These are the demo's memory/UI rates, not clocks derived by Clash.
createDomain vSystem{vName = "DdrMemDom", vPeriod = hzToPeriod 400e6}
createDomain
  vSystem{vName = "DdrUiDom", vPeriod = hzToPeriod 100e6, vResetKind = Asynchronous, vResetPolarity = ActiveHigh}

type PortsNumber = 2
type NodesNumber = 2
type EdgesNumber = 2
type AgentType = AgentSimpleLambda
type Dom = CustomDom

#ifdef USE_DDR

-- The vendor PLL/controller implementations and their constraints must be
-- included in the Gowin project. UART IP must be configured for DdrUiDom.
topEntity ::
  "clk" ::: Clock Dom ->
  "rstn" ::: Reset Dom ->
  "ddr_dq" ::: BiSignalIn 'Floating DdrMemDom 32 ->
  "ddr_dqs" ::: BiSignalIn 'Floating DdrMemDom 4 ->
  "ddr_dqs_n" ::: BiSignalIn 'Floating DdrMemDom 4 ->
  ( "rootNodeAddress" ::: Signal DdrUiDom AddressNumber
  , "res_tx" ::: Signal DdrUiDom Bit
  , "memory_failed" ::: Signal DdrUiDom Bool
  , "ddr_calibrated" ::: Signal DdrUiDom Bool
  , "ddr_addr" ::: Signal DdrMemDom (BitVector 15)
  , "ddr_ba" ::: Signal DdrMemDom (BitVector 3)
  , "ddr_cs_n" ::: Signal DdrMemDom Bit
  , "ddr_ras_n" ::: Signal DdrMemDom Bit
  , "ddr_cas_n" ::: Signal DdrMemDom Bit
  , "ddr_we_n" ::: Signal DdrMemDom Bit
  , "ddr_clk" ::: Signal DdrMemDom Bit
  , "ddr_clk_n" ::: Signal DdrMemDom Bit
  , "ddr_cke" ::: Signal DdrMemDom Bit
  , "ddr_odt" ::: Signal DdrMemDom Bit
  , "ddr_reset_n" ::: Signal DdrMemDom Bit
  , "ddr_dqm" ::: Signal DdrMemDom (BitVector 4)
  , BiSignalOut 'Floating DdrMemDom 32
  , BiSignalOut 'Floating DdrMemDom 4
  , BiSignalOut 'Floating DdrMemDom 4
  )
topEntity clk rst dq dqs dqsN =
  ( root
  , tx
  , memoryFailed
  , calibrated
  , ddrAddr <$> pins
  , ddrBa <$> pins
  , ddrCsN <$> pins
  , ddrRasN <$> pins
  , ddrCasN <$> pins
  , ddrWeN <$> pins
  , ddrClk <$> pins
  , ddrClkN <$> pins
  , ddrCke <$> pins
  , ddrOdt <$> pins
  , ddrResetN <$> pins
  , ddrDqm <$> pins
  , dqOut
  , dqsOut
  , dqsNOut
  )
 where
  (memoryClk, pllLocked) = gowinPll clk rst pllStop
  (uiClk, pllStop, status, axiIn, pins, dqOut, dqsOut, dqsNOut) =
    gowinControllerDdr clk memoryClk rst pllLocked (pure defaultDdrControl) axiOut dq dqs dqsN
  calibrated = initCalibComplete <$> status

  -- Only reset assertion crosses asynchronously. The synchronizer makes
  -- release safe even when the UI clock was stopped during PLL calibration.
  externalReset = unsafeToActiveHigh rst .||. (not <$> pllLocked)
  uiReset = resetSynchronizer uiClk $
    unsafeFromActiveHigh $
      (ddrReset <$> status) .||. unsafeSynchronizer clk uiClk externalReset

  (root, tx, axiOut, memoryFailed) =
    exposeClockResetEnable
      ( logicBoardDdr @PortsNumber @NodesNumber @EdgesNumber @AgentType
          initialIdApplyToIdNode
          0
          initialIdApplyToIdMM
          calibrated
          axiIn
      )
      uiClk
      uiReset
      enableGen

#else

topEntity ::
  "clk" ::: Clock Dom ->
  "rstn" ::: Reset Dom ->
  ( "rootNodeAddress" ::: Signal Dom AddressNumber
  , "res_tx" ::: Signal Dom Bit
  )
topEntity clk rst = (rn, res_tx)
 where
  (rn, res_tx) =
    exposeClockResetEnable
      ( logicBoard @PortsNumber @NodesNumber @EdgesNumber @AgentType
          initialIdApplyToIdNode
          0
          initialIdApplyToIdMM
      )
      clk
      rst
      enableGen

#endif

{-# NOINLINE topEntity #-}
makeTopEntity 'topEntity
