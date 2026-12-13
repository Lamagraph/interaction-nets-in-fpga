{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Core.Core (module Core.Board, topEntity) where

import Clash.Annotations.TH
import Clash.Prelude
import Core.Board
import Core.Concrete.Initial (initialIdApplyToIdMM, initialIdApplyToIdNode)

topEntity ::
  "clk" ::: Clock Dom ->
  "rstn" ::: Reset Dom ->
  "btnn" ::: Signal Dom Bit ->
  ( "rootNodeAddress" ::: Signal Dom AddressNumber
  , "res_tx" ::: Signal Dom Bit
  , "led" ::: Signal Dom (BitVector 4)
  )
topEntity clk rst btn = (rn, res_tx, led)
 where
  (rn, res_tx, done) =
    exposeClockResetEnable
      ( logicBoard @PortsNumber @NodesNumber @EdgesNumber @AgentType
          initialIdApplyToIdNode
          0
          initialIdApplyToIdMM
          press
      )
      clk
      rst
      enableGen
  press =
    exposeClockResetEnable
      (buttonPress btn)
      clk
      rst
      enableGen
  led =
    exposeClockResetEnable
      (ledsBoard (pure False) (pure False) done)
      clk
      rst
      enableGen
{-# NOINLINE topEntity #-}
makeTopEntity 'topEntity
