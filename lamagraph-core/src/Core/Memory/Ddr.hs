module Core.Memory.Ddr (
  DdrPhase (..),
  DdrState (..),
  ddrMemoryStep,
  ddrMemory,
  initializedDdrMemory,
)
where

import Clash.Prelude
import Core.Memory.Memory
import Protocols.Axi.Helper
import Protocols.Ddr.Helper (DdrAxiIn, DdrAxiOut)

{- | Prefetch gives the synchronous ROM one edge at the new address before
its output can be used in a write request.
-}
data LoadState n
  = Prefetch (Index n)
  | WriteRequest (Index n)
  | WriteResponse (Index n)
  | Initialized
  deriving stock (Generic)
  deriving anyclass (NFDataX)

initializeMemory ::
  (HiddenClockResetEnable dom, KnownNat n, 1 <= n, NFDataX cell) =>
  Vec n cell ->
  Signal dom (ToMem (Index n) cell) ->
  Signal dom (FromMem cell) ->
  (Signal dom (ToMem (Index n) cell), Signal dom (FromMem cell))
initializeMemory initial client memory =
  unbundle (maskReset <$> resetting <*> output)
 where
  resetting = unsafeToActiveHigh hasReset
  state = register (Prefetch 0) (advance <$> state <*> memory)
  initialCell = rom initial (bitCoerce . readAddress <$> state)
  output = route <$> state <*> initialCell <*> client <*> memory

  advance current downstream = case current of
    Prefetch address -> WriteRequest address
    WriteRequest address
      | ready downstream -> WriteResponse address
      | otherwise -> current
    WriteResponse address -> case resp downstream of
      Just WriteAck
        | address == maxBound -> Initialized
        | otherwise -> Prefetch (address + 1)
      _ -> current
    Initialized -> Initialized

  readAddress = \case
    Prefetch address -> address
    WriteRequest address -> address
    WriteResponse address -> address
    Initialized -> 0

  route current cell request response = case current of
    WriteRequest address -> (ToMem (Just (MemWrite address cell)), busy)
    Initialized -> (request, response)
    _ -> quiet

  busy = FromMem False Nothing
  quiet = (ToMem Nothing, busy)
  maskReset True _ = quiet
  maskReset False result = result

-- | AW and W are independent; remember each handshake separately.
data DdrPhase addr cell
  = Idle
  | WriteReq addr cell Bool Bool
  | WriteResp
  | ReadReq addr
  | ReadResp
  deriving stock (Generic, Eq, Show)
  deriving anyclass (NFDataX, ShowX)

data DdrState addr cell = DdrState {phase :: DdrPhase addr cell, failed :: Bool}
  deriving stock (Generic, Eq, Show)
  deriving anyclass (NFDataX, ShowX)

wordTransfer :: DdrAxiOut
wordTransfer =
  idleMaster
    { awsize = 5
    , awburst = 1
    , wstrb = maxBound
    , wlast = True
    , arsize = 5
    , arburst = 1
    }

ddrMemoryStep ::
  forall addr cell.
  (BitPack addr, BitPack cell, BitSize addr <= 25, BitSize cell <= 256) =>
  DdrState addr cell ->
  (ToMem addr cell, Bool, DdrAxiIn) ->
  (DdrState addr cell, (FromMem cell, DdrAxiOut, Bool))
ddrMemoryStep (DdrState current err) (ToMem request, calibrated, axi) = case current of
  Idle ->
    let next = case request of
          Just (MemRead a) | calibrated -> ReadReq a
          Just (MemWrite a c) | calibrated -> WriteReq a c False False
          _ -> Idle
     in out next err (FromMem calibrated Nothing) wordTransfer
  WriteReq a c awDone wDone ->
    let awDone' = awDone || awready axi
        wDone' = wDone || wready axi
        next = if awDone' && wDone' then WriteResp else WriteReq a c awDone' wDone'
     in out
          next
          err
          busy
          wordTransfer{awvalid = not awDone, awaddr = byteAddress a, wvalid = not wDone, wdata = word c}
  WriteResp
    | bvalid axi ->
        out Idle (err || bresp axi /= 0 || bid axi /= 0) (FromMem False (Just WriteAck)) wordTransfer{bready = True}
    | otherwise -> out WriteResp err busy wordTransfer{bready = True}
  ReadReq a ->
    let next = if arready axi then ReadResp else ReadReq a
     in out next err busy wordTransfer{arvalid = True, araddr = byteAddress a}
  ReadResp
    | rvalid axi ->
        out
          Idle
          (err || rresp axi /= 0 || rid axi /= 0 || not (rlast axi))
          (FromMem False (Just (ReadData (unpack (resize (rdata axi))))))
          wordTransfer{rready = True}
    | otherwise -> out ReadResp err busy wordTransfer{rready = True}
 where
  busy = FromMem False Nothing
  out next e mem axiOut = (DdrState next e, (mem, axiOut, e))
  byteAddress a = shiftL (resize (pack a)) 5 :: BitVector 30
  word c = resize (pack c) :: BitVector 256

ddrMemory ::
  ( HiddenClockResetEnable dom
  , BitPack addr
  , BitPack cell
  , NFDataX addr
  , NFDataX cell
  , BitSize addr <= 25
  , BitSize cell <= 256
  ) =>
  Signal dom (ToMem addr cell) ->
  Signal dom Bool ->
  Signal dom DdrAxiIn ->
  (Signal dom (FromMem cell), Signal dom DdrAxiOut, Signal dom Bool)
ddrMemory request calibrated axi = unbundle (maskReset <$> resetting <*> output)
 where
  resetting = unsafeToActiveHigh hasReset
  output = mealy ddrMemoryStep (DdrState Idle False) (bundle (request, calibrated, axi))
  maskReset True _ = (FromMem False Nothing, idleMaster, False)
  maskReset False result = result

initializedDdrMemory ::
  ( HiddenClockResetEnable dom
  , KnownNat n
  , 1 <= n
  , BitSize (Index n) <= 25
  , BitPack cell
  , NFDataX cell
  , BitSize cell <= 256
  ) =>
  Vec n cell ->
  Signal dom (ToMem (Index n) cell) ->
  Signal dom Bool ->
  Signal dom DdrAxiIn ->
  (Signal dom (FromMem cell), Signal dom DdrAxiOut, Signal dom Bool)
initializedDdrMemory initial client calibrated axi =
  (mux memoryFailed (pure (FromMem False Nothing)) response, axiOut, memoryFailed)
 where
  (request, response) = initializeMemory initial client memory
  -- An error completes an in-flight response, never an idle request cycle.
  -- Register the stop condition to avoid feedback through the Mealy output.
  stopped = register False memoryFailed
  (memory, axiOut, memoryFailed) =
    ddrMemory (mux stopped (pure (ToMem Nothing)) request) calibrated axi
