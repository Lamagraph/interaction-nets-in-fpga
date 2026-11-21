module Protocols.Axi.Helper (
  Axi4M2S (..),
  Axi4S2M (..),
  idleMaster,
  idleSlave,
) where

import Clash.Prelude

-- | Master-to-slave signals: AW, W, B-ready, AR and R-ready.
data Axi4M2S (addrWidth :: Nat) (dataBytes :: Nat) (idWidth :: Nat) (userWidth :: Nat) = Axi4M2S
  { awvalid :: Bool
  , awid :: BitVector idWidth
  , awaddr :: BitVector addrWidth
  , awlen :: BitVector 8
  , awsize :: BitVector 3
  , awburst :: BitVector 2
  , awlock :: Bool
  , awcache :: BitVector 4
  , awprot :: BitVector 3
  , awqos :: BitVector 4
  , awregion :: BitVector 4
  , awuser :: BitVector userWidth
  , wvalid :: Bool
  , wdata :: BitVector (8 * dataBytes)
  , wstrb :: BitVector dataBytes
  , wlast :: Bool
  , wuser :: BitVector userWidth
  , bready :: Bool
  , arvalid :: Bool
  , arid :: BitVector idWidth
  , araddr :: BitVector addrWidth
  , arlen :: BitVector 8
  , arsize :: BitVector 3
  , arburst :: BitVector 2
  , arlock :: Bool
  , arcache :: BitVector 4
  , arprot :: BitVector 3
  , arqos :: BitVector 4
  , arregion :: BitVector 4
  , aruser :: BitVector userWidth
  , rready :: Bool
  }
  deriving stock (Generic, Eq, Show)
  deriving anyclass (NFDataX, ShowX, BitPack)

-- | Slave-to-master signals: AW-ready, W-ready, B, AR-ready and R.
data Axi4S2M (dataBytes :: Nat) (idWidth :: Nat) (userWidth :: Nat) = Axi4S2M
  { awready :: Bool
  , wready :: Bool
  , bvalid :: Bool
  , bid :: BitVector idWidth
  , bresp :: BitVector 2
  , buser :: BitVector userWidth
  , arready :: Bool
  , rvalid :: Bool
  , rid :: BitVector idWidth
  , rdata :: BitVector (8 * dataBytes)
  , rresp :: BitVector 2
  , rlast :: Bool
  , ruser :: BitVector userWidth
  }
  deriving stock (Generic, Eq, Show)
  deriving anyclass (NFDataX, ShowX, BitPack)

-- | Quiescent master, with all payload and sideband fields zero.
idleMaster ::
  (KnownNat addrWidth, KnownNat dataBytes, KnownNat idWidth, KnownNat userWidth) =>
  Axi4M2S addrWidth dataBytes idWidth userWidth
idleMaster =
  Axi4M2S
    { awvalid = False
    , awid = 0
    , awaddr = 0
    , awlen = 0
    , awsize = 0
    , awburst = 0
    , awlock = False
    , awcache = 0
    , awprot = 0
    , awqos = 0
    , awregion = 0
    , awuser = 0
    , wvalid = False
    , wdata = 0
    , wstrb = 0
    , wlast = False
    , wuser = 0
    , bready = False
    , arvalid = False
    , arid = 0
    , araddr = 0
    , arlen = 0
    , arsize = 0
    , arburst = 0
    , arlock = False
    , arcache = 0
    , arprot = 0
    , arqos = 0
    , arregion = 0
    , aruser = 0
    , rready = False
    }

-- | Quiescent slave, accepting nothing and producing no responses.
idleSlave ::
  (KnownNat dataBytes, KnownNat idWidth, KnownNat userWidth) =>
  Axi4S2M dataBytes idWidth userWidth
idleSlave = Axi4S2M False False False 0 0 0 False False 0 0 0 False 0
