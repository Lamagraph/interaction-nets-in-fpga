module Core.Memory.Ddr (
  DdrPhase (..),
  DdrState (..),
  ddrMemoryStep,
  ddrMemory,
  initializedDdrMemory,
  DdrLinePhase (..),
  ddrLineMemoryStep,
  ddrLineMemory,
  initializedDdrLineMemory,
)
where

import Clash.Prelude
import Core.Memory.Init (initializeMemory)
import Core.Memory.Memory
import Protocols.Axi.HelperMM
import Protocols.Ddr.Helper (DdrAxiIn, DdrAxiOut)

-- | AW and W are independent. Remember each handshake separately.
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
  ( Signal dom (FromMem cell)
  , Signal dom DdrAxiOut
  , Signal dom Bool
  , Signal dom Bool
  )
initializedDdrMemory initial client calibrated axi =
  initializedMemoryWith initial (\request -> ddrMemory request calibrated axi) client

initializedMemoryWith ::
  (HiddenClockResetEnable dom, KnownNat entries, 1 <= entries, NFDataX cell) =>
  Vec entries cell ->
  ( Signal dom (ToMem (Index entries) cell) ->
    (Signal dom (FromMem cell), Signal dom DdrAxiOut, Signal dom Bool)
  ) ->
  Signal dom (ToMem (Index entries) cell) ->
  ( Signal dom (FromMem cell)
  , Signal dom DdrAxiOut
  , Signal dom Bool
  , Signal dom Bool
  )
initializedMemoryWith initial backend client =
  (mux memoryFailed (pure (FromMem False Nothing)) response, axiOut, memoryFailed, initialized)
 where
  (request, response, initialized) = initializeMemory initial client memory
  stopped = register False memoryFailed
  (memory, axiOut, memoryFailed) =
    backend (mux stopped (pure (ToMem Nothing)) request)

{- | Only one line is in flight. The write index advances exclusively on W
handshakes. AW completion is tracked independently of the entire W burst.
-}
data DdrLinePhase addr n cell
  = LineIdle
  | LineWriteReq addr (Vec n cell) Bool (Index n) Bool
  | LineWriteResp
  | LineReadReq addr
  | LineReadResp (Index n) (Vec n cell)
  | LineFailed
  deriving stock (Generic, Eq, Show)
  deriving anyclass (NFDataX)

{- | Blocking cache-line backend. Addresses are line indices, mapped to byte
addresses @pack address * n * 32@. Cell zero is transferred first, one
zero-extended cell per 256-bit beat; unused high read bits are discarded.
-}
ddrLineMemoryStep ::
  forall addr n cell.
  ( KnownNat n
  , 1 <= n
  , n <= 128
  , n ~ (2 ^ CLog 2 n)
  , BitPack addr
  , BitPack cell
  , NFDataX addr
  , NFDataX cell
  , BitSize addr + CLog 2 n <= 25
  , BitSize cell <= 256
  ) =>
  DdrLinePhase addr n cell ->
  (ToMem addr (Vec n cell), Bool, DdrAxiIn) ->
  (DdrLinePhase addr n cell, (FromMem (Vec n cell), DdrAxiOut, Bool))
ddrLineMemoryStep current (ToMem pending, calibratedNow, bus) = case current of
  LineIdle ->
    let next = case pending of
          Just (MemRead address) | calibratedNow -> LineReadReq address
          Just (MemWrite address cells) | calibratedNow -> LineWriteReq address cells False 0 False
          _ -> LineIdle
     in out next (FromMem calibratedNow Nothing) transfer
  LineWriteReq address cells awDone beat wDone ->
    let awDone' = awDone || awready bus
        accepted = not wDone && wready bus
        wDone' = wDone || (accepted && beat == maxBound)
        beat' = if accepted && beat /= maxBound then beat + 1 else beat
        next =
          if awDone' && wDone'
            then LineWriteResp
            else LineWriteReq address cells awDone' beat' wDone'
     in out
          next
          busy
          transfer
            { awvalid = not awDone
            , awaddr = byteAddress address
            , wvalid = not wDone
            , wdata = resize (pack (cells !! beat))
            , wlast = beat == maxBound
            }
  LineWriteResp
    | bvalid bus ->
        if bresp bus /= 0 || bid bus /= 0
          then failure transfer{bready = True}
          else out LineIdle (FromMem False (Just WriteAck)) transfer{bready = True}
    | otherwise -> out LineWriteResp busy transfer{bready = True}
  LineReadReq address ->
    out
      (if arready bus then LineReadResp 0 (repeat (unpack 0)) else current)
      busy
      transfer{arvalid = True, araddr = byteAddress address}
  LineReadResp beat cells
    | rvalid bus ->
        let lastBeat = beat == maxBound
            cells' = replace beat (unpack (resize (rdata bus))) cells
         in if rresp bus /= 0 || rid bus /= 0 || rlast bus /= lastBeat
              then failure transfer{rready = True}
              else
                if lastBeat
                  then out LineIdle (FromMem False (Just (ReadData cells'))) transfer{rready = True}
                  else out (LineReadResp (beat + 1) cells') busy transfer{rready = True}
    | otherwise -> out current busy transfer{rready = True}
  LineFailed -> failure idleMaster
 where
  busy = FromMem False Nothing
  transfer =
    wordTransfer
      { awlen = fromInteger (natToNum @n - 1)
      , arlen = fromInteger (natToNum @n - 1)
      , wlast = False
      }
  byteAddress address =
    (resize (pack address) :: BitVector 30) * fromInteger (natToNum @n * 32)
  out next memory axiOut = (next, (memory, axiOut, False))
  failure responseBus = (LineFailed, (busy, responseBus, True))

ddrLineMemory ::
  forall dom n addr cell.
  ( HiddenClockResetEnable dom
  , KnownNat n
  , 1 <= n
  , n <= 128
  , n ~ (2 ^ CLog 2 n)
  , BitPack addr
  , BitPack cell
  , NFDataX addr
  , NFDataX cell
  , BitSize addr + CLog 2 n <= 25
  , BitSize cell <= 256
  ) =>
  SNat n ->
  Signal dom (ToMem addr (Vec n cell)) ->
  Signal dom Bool ->
  Signal dom DdrAxiIn ->
  (Signal dom (FromMem (Vec n cell)), Signal dom DdrAxiOut, Signal dom Bool)
ddrLineMemory _ request calibrated axi = unbundle (maskReset <$> resetting <*> output)
 where
  resetting = unsafeToActiveHigh hasReset
  output = mealy ddrLineMemoryStep LineIdle (bundle (request, calibrated, axi))
  maskReset True _ = (busy, idleMaster, False)
  maskReset False result = result
  busy = FromMem False Nothing

initializedDdrLineMemory ::
  ( HiddenClockResetEnable dom
  , KnownNat lines
  , 1 <= lines
  , KnownNat n
  , 1 <= n
  , n <= 128
  , n ~ (2 ^ CLog 2 n)
  , BitSize (Index lines) + CLog 2 n <= 25
  , BitPack cell
  , NFDataX cell
  , BitSize cell <= 256
  ) =>
  SNat n ->
  Vec lines (Vec n cell) ->
  Signal dom (ToMem (Index lines) (Vec n cell)) ->
  Signal dom Bool ->
  Signal dom DdrAxiIn ->
  ( Signal dom (FromMem (Vec n cell))
  , Signal dom DdrAxiOut
  , Signal dom Bool
  , Signal dom Bool
  )
initializedDdrLineMemory size initial client calibrated axi =
  initializedMemoryWith initial (\request -> ddrLineMemory size request calibrated axi) client
