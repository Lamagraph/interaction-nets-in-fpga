{-# LANGUAGE NoStarIsType #-}

module Tests.Core.Unit.Cache (cacheUnitTests) where

import Clash.Prelude
import Core.Memory.Bram (blockRamMemory)
import Core.Memory.Cache
import Core.Memory.Memory
import Test.Tasty
import Test.Tasty.HUnit
import qualified Prelude as P

type Cell = Unsigned 8

type Lines = 4

type LineSize = 2

type Slots = 2

type CellAddress = Index (Lines * LineSize)

type LineVec = Vec LineSize Cell

type CacheRequest = ToMem CellAddress Cell

type CacheResult = (FromMem Cell, ToMem (Index Lines) LineVec, Bool, CacheStats)

initialLines :: Vec Lines LineVec
initialLines =
  (10 :> 11 :> Nil)
    :> (20 :> 21 :> Nil)
    :> (30 :> 31 :> Nil)
    :> (40 :> 41 :> Nil)
    :> Nil

cacheIdle :: CacheRequest
cacheIdle = ToMem Nothing

-- | Present each request until the cache reports it accepted, then move on.
driveRequests ::
  (HiddenClockResetEnable dom, NFDataX addr, NFDataX cell) =>
  [MemReq addr cell] ->
  Signal dom Bool ->
  Signal dom (ToMem addr cell)
driveRequests = mealy step
 where
  step [] _ = ([], ToMem Nothing)
  step (request : rest) accepted =
    (if accepted then rest else request : rest, ToMem (Just request))

requestTrace :: Int -> [Bool] -> [MemReq CellAddress Cell] -> [Bool] -> [CacheResult]
requestTrace cycles resets requests flushes =
  sampleN @System cycles
    $ withClockResetEnable
      clockGen
      (unsafeFromActiveHigh (fromList (resets P.++ P.repeat False)))
      enableGen
    $ let (upstream, lineRequests, completed, statistics) =
            cacheMemory (SNat @Slots) (SNat @LineSize) client flushSignal downstream
          downstream = blockRamMemory initialLines lineRequests
          client = driveRequests requests (ready <$> upstream)
          flushSignal = fromList (flushes P.++ P.repeat False)
       in bundle (upstream, lineRequests, completed, statistics)

clientTrace :: Int -> [Bool] -> [CacheRequest] -> [Bool] -> [CacheResult]
clientTrace cycles resets clients flushes =
  sampleN @System cycles
    $ withClockResetEnable
      clockGen
      (unsafeFromActiveHigh (fromList (resets P.++ P.repeat False)))
      enableGen
    $ let (upstream, lineRequests, completed, statistics) =
            cacheMemory (SNat @Slots) (SNat @LineSize) client flushSignal downstream
          downstream = blockRamMemory initialLines lineRequests
          client = fromList (clients P.++ P.repeat cacheIdle)
          flushSignal = fromList (flushes P.++ P.repeat False)
       in bundle (upstream, lineRequests, completed, statistics)

requestTestTemplate ::
  TestName ->
  Int ->
  [Bool] ->
  [MemReq CellAddress Cell] ->
  [Bool] ->
  ([CacheResult] -> Assertion) ->
  TestTree
requestTestTemplate testName cycles resets requests flushes check =
  testCase testName $ check (requestTrace cycles resets requests flushes)

clientTestTemplate ::
  TestName ->
  Int ->
  [Bool] ->
  [CacheRequest] ->
  [Bool] ->
  ([CacheResult] -> Assertion) ->
  TestTree
clientTestTemplate testName cycles resets clients flushes check =
  testCase testName $ check (clientTrace cycles resets clients flushes)

cacheResponses :: [CacheResult] -> [MemResp Cell]
cacheResponses trace = [response | (memory, _, _, _) <- trace, Just response <- [resp memory]]

downstreamRequests :: [CacheResult] -> [MemReq (Index Lines) LineVec]
downstreamRequests trace = [request | (_, ToMem (Just request), _, _) <- trace]

completionFlags :: [CacheResult] -> [Bool]
completionFlags trace = [completed | (_, _, completed, _) <- trace]

finalStats :: [CacheResult] -> CacheStats
finalStats trace = let (_, _, _, stats) = P.last trace in stats

readMissTest :: TestTree
readMissTest =
  requestTestTemplate
    "a read miss fills the line and answers from the fetched data"
    8
    []
    [MemRead 1]
    []
    $ \trace -> do
      let memories = [memory | (memory, _, _, _) <- trace]
      memories P.!! 0 @?= FromMem True Nothing -- CacheIdle
      memories P.!! 1 @?= FromMem False Nothing -- Lookup
      memories P.!! 2 @?= FromMem False Nothing -- FillRequest
      memories P.!! 3 @?= FromMem False Nothing -- FillWait
      memories P.!! 4 @?= FromMem False (Just (ReadData 11)) -- Reply
      memories P.!! 5 @?= FromMem True Nothing -- CacheIdle
      downstreamRequests trace @?= [MemRead 0]
      finalStats trace @?= CacheStats 0 1 0 3

readHitTest :: TestTree
readHitTest =
  requestTestTemplate
    "a read hit answers from the filled line without touching the backing memory"
    9
    []
    [MemRead 1, MemRead 0]
    []
    $ \trace -> do
      cacheResponses trace @?= [ReadData 11, ReadData 10]
      downstreamRequests trace @?= [MemRead 0]
      finalStats trace @?= CacheStats 1 1 0 4

writeHitFlushTest :: TestTree
writeHitFlushTest =
  requestTestTemplate
    "a write hit only dirties the slot; flush writes the merged line"
    20
    []
    [MemRead 1, MemWrite 0 99]
    (P.replicate 10 False P.++ [True])
    $ \trace -> do
      cacheResponses trace @?= [ReadData 11, WriteAck]
      downstreamRequests trace @?= [MemRead 0, MemWrite 0 (99 :> 11 :> Nil)]
      completionFlags trace P.!! 17 @?= True
      finalStats trace @?= CacheStats 1 1 1 10

writeMissTest :: TestTree
writeMissTest =
  requestTestTemplate
    "a write miss fills first, merges the cell and leaves the line dirty"
    14
    []
    [MemWrite 1 99]
    (P.replicate 6 False P.++ [True])
    $ \trace -> do
      cacheResponses trace @?= [WriteAck]
      downstreamRequests trace @?= [MemRead 0, MemWrite 0 (10 :> 99 :> Nil)]
      completionFlags trace P.!! 13 @?= True
      finalStats trace @?= CacheStats 0 1 1 9

dirtyEvictionTest :: TestTree
dirtyEvictionTest =
  requestTestTemplate
    "a conflicting address evicts the dirty line before filling"
    16
    []
    [MemRead 1, MemWrite 0 99, MemRead 5]
    []
    $ \trace -> do
      cacheResponses trace @?= [ReadData 11, WriteAck, ReadData 31]
      downstreamRequests trace
        @?= [MemRead 0, MemWrite 0 (99 :> 11 :> Nil), MemRead 2]
      finalStats trace @?= CacheStats 1 2 1 9

resetTest :: TestTree
resetTest =
  clientTestTemplate
    "reset invalidates the cache, discards dirty data and clears counters"
    15
    [False, False, False, False, False, False, True]
    clients
    (P.repeat False)
    $ \trace -> do
      cacheResponses trace @?= [WriteAck, ReadData 10]
      downstreamRequests trace @?= [MemRead 0, MemRead 0]
      finalStats trace @?= CacheStats 0 1 0 3
 where
  clients =
    P.replicate 4 (ToMem (Just (MemWrite 0 99)))
      P.++ P.replicate 3 cacheIdle
      P.++ P.replicate 5 (ToMem (Just (MemRead 0)))
      P.++ P.replicate 2 cacheIdle

cacheUnitTests :: TestTree
cacheUnitTests =
  testGroup
    "Cache"
    [ readMissTest
    , readHitTest
    , writeHitFlushTest
    , writeMissTest
    , dirtyEvictionTest
    , resetTest
    ]
