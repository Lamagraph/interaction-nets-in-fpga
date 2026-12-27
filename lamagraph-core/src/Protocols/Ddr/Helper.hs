module Protocols.Ddr.Helper (
  DdrAxiOut,
  DdrAxiIn,
  DdrControl (..),
  defaultDdrControl,
  DdrStatus (..),
  DdrPins (..),
) where

import Clash.Prelude
import Protocols.Axi.HelperMM (Axi4M2S, Axi4S2M)

-- | Master-to-controller AXI: 30 address bits, 32 data bytes, 4 ID bits.
type DdrAxiOut = Axi4M2S 30 32 4 0

-- | Controller-to-master AXI, with no user sideband bits.
type DdrAxiIn = Axi4S2M 32 4 0

-- | Maintenance inputs, sampled in the @clk_out@ domain.
data DdrControl = DdrControl
  { selfRefreshRequest :: Bool
  , refreshRequest :: Bool
  , burst :: Bool
  }
  deriving stock (Generic, Eq, Show)
  deriving anyclass (NFDataX, ShowX, BitPack)

-- | Demo settings: no manual refresh requests and vendor @burst = 1@.
defaultDdrControl :: DdrControl
defaultDdrControl = DdrControl False False True

-- | Controller status in the @clk_out@ domain. No reset or CDC is added.
data DdrStatus = DdrStatus
  { ddrReset :: Bool
  , initCalibComplete :: Bool
  , selfRefreshAck :: Bool
  , refreshAck :: Bool
  }
  deriving stock (Generic, Eq, Show)
  deriving anyclass (NFDataX, ShowX, BitPack)

{- | Unidirectional DDR package pins. The differential clock pins are physical
outputs, not the AXI clock. DQ and DQS are separate "Clash.Signal.BiSignal"
connections in the controller facade, never packed into this record.
-}
data DdrPins = DdrPins
  { ddrAddr :: BitVector 15
  , ddrBa :: BitVector 3
  , ddrCsN :: Bit
  , ddrRasN :: Bit
  , ddrCasN :: Bit
  , ddrWeN :: Bit
  , ddrClk :: Bit
  , ddrClkN :: Bit
  , ddrCke :: Bit
  , ddrOdt :: Bit
  , ddrResetN :: Bit
  , ddrDqm :: BitVector 4
  }
  deriving stock (Generic, Eq, Show)
  deriving anyclass (NFDataX, ShowX, BitPack)
