module Core.Memory.Cache (
  CacheStats (..),
  CachePhase (..),
  CacheState (..),
  initialCacheState,
  cacheStep,
  cacheMemory,
) where

import Clash.Prelude
import Core.Memory.Memory

-- | Wrapping hardware counters, including accesses made by the dump client.
data CacheStats = CacheStats
  { cacheHits :: Unsigned 32
  -- ^ Accepted accesses whose valid slot matches the requested line.
  , cacheMisses :: Unsigned 32
  -- ^ Accepted accesses requiring a line fill (once per access).
  , cacheWriteBacks :: Unsigned 32
  -- ^ Acknowledged dirty-line writes, including flush.
  , cacheWaitCycles :: Unsigned 32
  -- ^ Busy cycles: lookup, eviction, fill and flush; excludes idle and reply.
  }
  deriving stock (Generic, Eq, Show)
  deriving anyclass (NFDataX, ShowX)

data CachePhase lines lineSize slots cell
  = CacheIdle
  | Lookup (MemReq (Index (lines * lineSize)) cell)
  | EvictRequest (MemReq (Index (lines * lineSize)) cell) (Index lines) (Vec lineSize cell)
  | EvictWait (MemReq (Index (lines * lineSize)) cell)
  | FillRequest (MemReq (Index (lines * lineSize)) cell)
  | FillWait (MemReq (Index (lines * lineSize)) cell)
  | Reply (MemResp cell)
  | FlushRead (Index slots)
  | FlushCheck (Index slots)
  | FlushRequest (Index slots) (Index lines) (Vec lineSize cell)
  | FlushWait (Index slots)
  deriving stock (Generic, Eq, Show)
  deriving anyclass (NFDataX)

data CacheState lines lineSize slots cell = CacheState
  { cachePhase :: CachePhase lines lineSize slots cell
  , validSlots :: Vec slots Bool
  , dirtySlots :: Vec slots Bool
  , flushSeen :: Bool
  , flushComplete :: Bool
  , statistics :: CacheStats
  }
  deriving stock (Generic, Eq, Show)
  deriving anyclass (NFDataX)

initialCacheState ::
  (KnownNat lines, KnownNat lineSize, KnownNat slots) =>
  CacheState lines lineSize slots cell
initialCacheState =
  CacheState CacheIdle (repeat False) (repeat False) False False (CacheStats 0 0 0 0)

{- | One cache transaction at a time. The returned RAM ports are a read
address and an optional write, so a hit can read and update a line in the
same cycle.
-}
cacheStep ::
  forall lines lineSize slots cell.
  ( KnownNat lines
  , KnownNat lineSize
  , KnownNat slots
  , 1 <= lines
  , 1 <= lineSize
  , 1 <= slots
  , lines ~ (2 ^ CLog 2 lines)
  , lineSize ~ (2 ^ CLog 2 lineSize)
  , slots ~ (2 ^ CLog 2 slots)
  , slots <= lines
  , NFDataX cell
  ) =>
  Bool ->
  CacheState lines lineSize slots cell ->
  ToMem (Index (lines * lineSize)) cell ->
  Bool ->
  FromMem (Vec lineSize cell) ->
  (Index lines, Vec lineSize cell) ->
  ( CacheState lines lineSize slots cell
  , FromMem cell
  , ToMem (Index lines) (Vec lineSize cell)
  , Bool
  , Index slots
  , Maybe (Index slots, (Index lines, Vec lineSize cell))
  )
cacheStep resetActive old (ToMem request) flushRequested memory (storedTag, cells)
  | resetActive = (initialCacheState, busy, ToMem Nothing, False, 0, Nothing)
  | otherwise = case cachePhase old of
      CacheIdle
        | flushRequested && not (flushSeen old) ->
            emit (base{cachePhase = FlushRead 0, flushSeen = True, flushComplete = False}) busy Nothing 0 Nothing
        | otherwise -> case request of
            Nothing -> emit base (FromMem True Nothing) Nothing 0 Nothing
            Just r -> emit (base{cachePhase = Lookup r}) (FromMem True Nothing) Nothing (slot (address r)) Nothing
      Lookup r
        | validSlots old !! index && storedTag == wanted ->
            let updated = applyWrite r cells
                stats = statistics base
                next =
                  base
                    { cachePhase = Reply (reply r updated)
                    , dirtySlots = if isWrite r then replace index True (dirtySlots old) else dirtySlots old
                    , statistics = stats{cacheHits = cacheHits stats + 1}
                    }
                write = if isWrite r then Just (index, (wanted, updated)) else Nothing
             in emit next busy Nothing index write
        | otherwise ->
            let stats = statistics base
                nextPhase
                  | validSlots old !! index && dirtySlots old !! index = EvictRequest r storedTag cells
                  | otherwise = FillRequest r
             in emit (base{cachePhase = nextPhase, statistics = stats{cacheMisses = cacheMisses stats + 1}}) busy Nothing index Nothing
       where
        index = slot (address r)
        wanted = lineAddress (address r)
      EvictRequest r tag victim ->
        emit
          (base{cachePhase = if ready memory then EvictWait r else cachePhase old})
          busy
          (Just (MemWrite tag victim))
          0
          Nothing
      EvictWait r -> case resp memory of
        Just WriteAck ->
          emit
            (countWriteBack base{cachePhase = FillRequest r, dirtySlots = replace (slot (address r)) False (dirtySlots old)})
            busy
            Nothing
            0
            Nothing
        _ -> quiet base
      FillRequest r ->
        emit
          (base{cachePhase = if ready memory then FillWait r else cachePhase old})
          busy
          (Just (MemRead (lineAddress (address r))))
          0
          Nothing
      FillWait r -> case resp memory of
        Just (ReadData fetched) ->
          let index = slot (address r)
              updated = applyWrite r fetched
              next =
                base
                  { cachePhase = Reply (reply r updated)
                  , validSlots = replace index True (validSlots old)
                  , dirtySlots = replace index (isWrite r) (dirtySlots old)
                  }
           in emit next busy Nothing index (Just (index, (lineAddress (address r), updated)))
        _ -> quiet base
      Reply response -> emit (base{cachePhase = CacheIdle}) (FromMem False (Just response)) Nothing 0 Nothing
      FlushRead index -> emit (base{cachePhase = FlushCheck index}) busy Nothing index Nothing
      FlushCheck index
        | validSlots old !! index && dirtySlots old !! index ->
            emit (base{cachePhase = FlushRequest index storedTag cells}) busy Nothing index Nothing
        | otherwise -> quiet (advanceFlush index base)
      FlushRequest index tag victim ->
        emit
          (base{cachePhase = if ready memory then FlushWait index else cachePhase old})
          busy
          (Just (MemWrite tag victim))
          index
          Nothing
      FlushWait index -> case resp memory of
        Just WriteAck -> quiet (advanceFlush index (countWriteBack base{dirtySlots = replace index False (dirtySlots old)}))
        _ -> quiet base
 where
  address (MemRead a) = a
  address (MemWrite a _) = a
  -- Widen before arithmetic: the constants can equal the size of Index's range.
  wideAddress a = fromIntegral a :: Unsigned (CLog 2 (lines * lineSize) + 1)
  wideLineSize = natToNum @lineSize :: Unsigned (CLog 2 (lines * lineSize) + 1)
  wideSlots = natToNum @slots :: Unsigned (CLog 2 (lines * lineSize) + 1)
  lineAddress a = fromIntegral (wideAddress a `div` wideLineSize) :: Index lines
  offset a = fromIntegral (wideAddress a `mod` wideLineSize) :: Index lineSize
  slot a = fromIntegral (wideAddress a `div` wideLineSize `mod` wideSlots) :: Index slots
  applyWrite req line = case req of
    MemWrite a cell -> replace (offset a) cell line
    MemRead _ -> line
  reply req line = case req of
    MemRead a -> ReadData (line !! offset a)
    MemWrite _ _ -> WriteAck
  isWrite (MemWrite _ _) = True
  isWrite _ = False

  oldStats = statistics old
  waiting = case cachePhase old of
    CacheIdle -> False
    Reply _ -> False
    _ -> True
  base =
    old
      { flushSeen = flushSeen old && flushRequested
      , statistics = oldStats{cacheWaitCycles = cacheWaitCycles oldStats + if waiting then 1 else 0}
      }
  emit next response lower readIndex write = (next, response, ToMem lower, flushComplete old && not startingFlush, readIndex, write)
  startingFlush = case cachePhase old of
    CacheIdle -> flushRequested && not (flushSeen old)
    _ -> False
  quiet next = emit next busy Nothing 0 Nothing

  busy = FromMem False Nothing
  countWriteBack s = s{statistics = (statistics s){cacheWriteBacks = cacheWriteBacks (statistics s) + 1}}
  advanceFlush index s
    | index == maxBound = s{cachePhase = CacheIdle, flushComplete = True}
    | otherwise = s{cachePhase = FlushRead (index + 1)}

{- | Blocking direct-mapped write-back/write-allocate cache. Both interfaces
allow one transaction in flight. Lower addresses select cells inside a line;
line and slot counts must be powers of two, so division/modulo become wiring.
-}
cacheMemory ::
  forall lines lineSize slots cell dom.
  ( HiddenClockResetEnable dom
  , KnownNat lines
  , KnownNat lineSize
  , KnownNat slots
  , 1 <= lines
  , 1 <= lineSize
  , 1 <= slots
  , lines ~ (2 ^ CLog 2 lines)
  , lineSize ~ (2 ^ CLog 2 lineSize)
  , slots ~ (2 ^ CLog 2 slots)
  , slots <= lines
  , NFDataX cell
  ) =>
  SNat slots ->
  SNat lineSize ->
  Signal dom (ToMem (Index (lines * lineSize)) cell) ->
  Signal dom Bool ->
  Signal dom (FromMem (Vec lineSize cell)) ->
  ( Signal dom (FromMem cell)
  , Signal dom (ToMem (Index lines) (Vec lineSize cell))
  , Signal dom Bool
  , Signal dom CacheStats
  )
cacheMemory _ _ client flush downstream =
  (upstream, requests, completed, statistics <$> state)
 where
  resetting = unsafeToActiveHigh hasReset
  state = register initialCacheState nextState
  (nextState, upstream, requests, completed, readSlot, writeSlot) =
    unbundle
      (cacheStep @lines @lineSize @slots @cell <$> resetting <*> state <*> client <*> flush <*> downstream <*> ramData)
  initialRam :: Vec slots (Index lines, Vec lineSize cell)
  initialRam = repeat (0, repeat (deepErrorX "invalid cache line"))
  ramData = blockRam initialRam readSlot writeSlot
