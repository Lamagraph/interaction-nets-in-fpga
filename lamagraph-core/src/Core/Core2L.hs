{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Core.Core2L (topEntity, vDdrMemDom, vDdrUiDom) where

import Clash.Annotations.TH
import Clash.Explicit.Signal (unsafeSynchronizer)
import Clash.Prelude
import Core.Board
import Core.Concrete.Initial (initialIdApplyToIdMM, initialIdApplyToIdNode)
import Core.Memory.Cache (CacheStats (..))
import Protocols.Ddr.GowinController (gowinControllerDdr)
import Protocols.Ddr.GowinPll (gowinPll)
import Protocols.Ddr.Helper

-- Must match the generated DDR/PLL configuration. Clash does not derive these clocks.
createDomain vSystem{vName = "DdrMemDom", vPeriod = hzToPeriod 400e6}
createDomain
  vSystem{vName = "DdrUiDom", vPeriod = hzToPeriod 100e6, vResetKind = Asynchronous, vResetPolarity = ActiveHigh}

topEntity ::
  "clk" ::: Clock Dom ->
  "rstn" ::: Reset Dom ->
  "btnn" ::: Signal Dom Bit ->
  "runn" ::: Signal Dom Bit ->
  "inin" ::: Signal Dom Bit ->
  "ddr_dq" ::: BiSignalIn 'Floating DdrMemDom 32 ->
  "ddr_dqs" ::: BiSignalIn 'Floating DdrMemDom 4 ->
  "ddr_dqs_n" ::: BiSignalIn 'Floating DdrMemDom 4 ->
  ( "res_tx" ::: Signal DdrUiDom Bit
  , "led" ::: Signal DdrUiDom (BitVector 4)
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
topEntity clk rst btn runn inin dq dqs dqsN =
  ( tx
  , led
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

  externalReset = unsafeToActiveHigh rst .||. (not <$> pllLocked)
  uiReset =
    resetSynchronizer uiClk $
      unsafeFromActiveHigh $
        (ddrReset <$> status) .||. unsafeSynchronizer clk uiClk externalReset

  (root, tx, done, axiOut, memoryFailed, stats, initialized) =
    exposeClockResetEnable
      ( logicBoardCachedDdr @PortsNumber @NodesNumber @EdgesNumber @AgentType
          initialIdApplyToIdNode
          0
          initialIdApplyToIdMM
          runRequested
          press
          initCalibrated
          axiIn
      )
      uiClk
      uiReset
      enableGen
  initCalibrated = calibrated .&&. initRequested
  (press, runRequested, initRequested) =
    exposeClockResetEnable
      ( let
          pressNow = buttonPress (unsafeSynchronizer clk uiClk btn)
          runPressed = buttonPress (unsafeSynchronizer clk uiClk runn)
          runLatched = register False (runLatched .||. runPressed)
          initPressed = buttonPress (unsafeSynchronizer clk uiClk inin)
          initLatched = register False (initLatched .||. initPressed)
        in
          (pressNow, runLatched, initLatched)
      )
      uiClk
      uiReset
      enableGen
  led =
    exposeClockResetEnable
      (ledsBoard calibrated initialized done)
      uiClk
      uiReset
      enableGen
  hits = cacheHits <$> stats
  misses = cacheMisses <$> stats
  writeBacks = cacheWriteBacks <$> stats
  waitCycles = cacheWaitCycles <$> stats
{-# NOINLINE topEntity #-}
makeTopEntity 'topEntity
