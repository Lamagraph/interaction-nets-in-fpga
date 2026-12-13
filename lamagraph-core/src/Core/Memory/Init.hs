module Core.Memory.Init (initializeMemory) where

import Clash.Prelude
import Core.Memory.Memory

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
  ( Signal dom (ToMem (Index n) cell)
  , Signal dom (FromMem cell)
  , Signal dom Bool
  )
initializeMemory initial client memory =
  unbundle (maskReset <$> resetting <*> output <*> initialized)
 where
  resetting = unsafeToActiveHigh hasReset
  state = register (Prefetch 0) (advance <$> state <*> memory)
  initialCell = rom initial (bitCoerce . readAddress <$> state)
  output = route <$> state <*> initialCell <*> client <*> memory
  initialized = isInitialized <$> state
  isInitialized Initialized = True
  isInitialized _ = False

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
  maskReset True _ _ = (ToMem Nothing, busy, False)
  maskReset False (request, response) complete = (request, response, complete)
