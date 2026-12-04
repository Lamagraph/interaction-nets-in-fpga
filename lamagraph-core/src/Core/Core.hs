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
{-# NOINLINE topEntity #-}
makeTopEntity 'topEntity
