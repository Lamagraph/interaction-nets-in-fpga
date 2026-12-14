module Tests.Core.Unit.Bram (bramUnitTests) where

import Clash.Prelude
import Core.Memory.Bram
import Core.Memory.Init
import Core.Memory.Memory
import Data.Maybe (mapMaybe)
import Test.Tasty
import Test.Tasty.HUnit
import qualified Prelude as P

type Cell = Unsigned 8

type Request = ToMem (Index 3) (Maybe Cell)

type Response = FromMem (Maybe Cell)

initialMemory :: Vec 3 (Maybe Cell)
initialMemory = Just 11 :> Nothing :> Just 33 :> Nil

idle :: Request
idle = ToMem Nothing

available :: Response
available = FromMem True Nothing

readResponse :: Maybe Cell -> Response
readResponse cell = FromMem True (Just (ReadData cell))

writeResponse :: Response
writeResponse = FromMem True (Just WriteAck)

backendTrace :: [Bool] -> [Request] -> [Response]
backendTrace resets requests =
  sampleN @System (P.length requests)
    $ withClockResetEnable
      clockGen
      (unsafeFromActiveHigh (fromList (resets P.++ P.repeat False)))
      enableGen
      (blockRamMemory initialMemory (fromList (requests P.++ P.repeat idle)))

backendTestTemplate :: TestName -> [Bool] -> [Request] -> [Response] -> TestTree
backendTestTemplate testName resets requests expected =
  testCase testName $ backendTrace resets requests @?= expected

idleBackendTest :: TestTree
idleBackendTest =
  backendTestTemplate
    "idle has no spurious responses"
    []
    (P.replicate 5 idle)
    (P.replicate 5 available)

readLatencyBackendTest :: TestTree
readLatencyBackendTest =
  backendTestTemplate
    "read responses arrive exactly one cycle after acceptance"
    []
    [ToMem (Just (MemRead 0)), idle, idle, ToMem (Just (MemRead 2)), idle, idle]
    [available, readResponse (Just 11), available, available, readResponse (Just 33), available]

writeThenReadBackendTest :: TestTree
writeThenReadBackendTest =
  backendTestTemplate
    "writes acknowledge and subsequent reads see the write"
    []
    [ToMem (Just (MemWrite 0 (Just 55))), idle, ToMem (Just (MemRead 0)), idle, idle]
    [available, writeResponse, available, readResponse (Just 55), available]

busyBackendTest :: TestTree
busyBackendTest =
  backendTestTemplate
    "requests during a response are not accepted"
    []
    [ ToMem (Just (MemWrite 0 (Just 55)))
    , ToMem (Just (MemWrite 0 (Just 99)))
    , ToMem (Just (MemRead 0))
    , idle
    , idle
    ]
    [available, writeResponse, writeResponse, readResponse (Just 99), available]

emptyCellBackendTest :: TestTree
emptyCellBackendTest =
  backendTestTemplate
    "empty cells are read data, and writing Nothing clears a cell"
    []
    [ ToMem (Just (MemRead 1))
    , idle
    , ToMem (Just (MemWrite 1 (Just 7)))
    , idle
    , ToMem (Just (MemRead 1))
    , idle
    , ToMem (Just (MemWrite 1 Nothing))
    , idle
    , ToMem (Just (MemRead 1))
    , idle
    ]
    [ available
    , readResponse Nothing
    , available
    , writeResponse
    , available
    , readResponse (Just 7)
    , available
    , writeResponse
    , available
    , readResponse Nothing
    ]

resetCancelBackendTest :: TestTree
resetCancelBackendTest =
  backendTestTemplate
    "reset cancels a response and suppresses writes"
    [False, True, False, False, False]
    [ ToMem (Just (MemRead 0))
    , ToMem (Just (MemWrite 0 (Just 99)))
    , ToMem (Just (MemRead 0))
    , idle
    , idle
    ]
    [available, FromMem False Nothing, available, readResponse (Just 11), available]

resetPreserveWriteBackendTest :: TestTree
resetPreserveWriteBackendTest =
  backendTestTemplate
    "reset preserves an already accepted write"
    [False, True, False, False]
    [ToMem (Just (MemWrite 0 (Just 55))), idle, ToMem (Just (MemRead 0)), idle]
    [available, FromMem False Nothing, available, readResponse (Just 55)]

backendTests :: TestTree
backendTests =
  testGroup
    "blockRamMemory"
    [ idleBackendTest
    , readLatencyBackendTest
    , writeThenReadBackendTest
    , busyBackendTest
    , emptyCellBackendTest
    , resetCancelBackendTest
    , resetPreserveWriteBackendTest
    ]

dumpPopulatedTest :: TestTree
dumpPopulatedTest =
  testCase "backend and dump stream populated cells in order under throttling" $ do
    requests @?= [MemRead 0, MemRead 1, MemRead 2]
    nodes @?= [Nothing, Nothing, Nothing, Just 11, Nothing, Nothing, Nothing, Nothing, Just 33, Just 33]
 where
  requests = mapMaybe (req . fst) trace
  nodes = P.map snd trace
  trace =
    sampleN @System 10
      $ withClockResetEnable clockGen (unsafeFromActiveHigh (pure False)) enableGen
      $ let memory = blockRamMemory initialMemory reqs
            (reqs, outNodes) = dumpMemory start consumed memory
            start = fromList (True : P.repeat False)
            consumed =
              fromList ([False, False, False, True, False, False, False, False, False, True] P.++ P.repeat False)
         in bundle (reqs, outNodes)

dumpTests :: TestTree
dumpTests = testGroup "dumpMemory" [dumpPopulatedTest]

initializeMemoryTest :: TestTree
initializeMemoryTest =
  testCase "writes every cell, holds the client off, then reports complete" $ do
    requests
      @?= [ ToMem Nothing
          , ToMem (Just (MemWrite 0 (Just 11)))
          , ToMem Nothing
          , ToMem Nothing
          , ToMem (Just (MemWrite 1 (Just 22)))
          , ToMem Nothing
          , ToMem (Just (MemRead 0))
          , ToMem (Just (MemRead 0))
          ]
    responses
      @?= [ FromMem False Nothing
          , FromMem False Nothing
          , FromMem False Nothing
          , FromMem False Nothing
          , FromMem False Nothing
          , FromMem False Nothing
          , available
          , readResponse (Just 11)
          ]
    initialized @?= [False, False, False, False, False, False, True, True]
 where
  requests = [request | (request, _, _) <- trace]
  responses = [response | (_, response, _) <- trace]
  initialized = [status | (_, _, status) <- trace]
  trace =
    sampleN @System 8
      $ withClockResetEnable clockGen (unsafeFromActiveHigh (pure False)) enableGen
      $ let memory = blockRamMemory (repeat Nothing) request
            client = pure (ToMem (Just (MemRead 0)) :: ToMem (Index 2) (Maybe Cell))
            (request, response, status) = initializeMemory initialNet client memory
         in bundle (request, response, status)
  initialNet = Just 11 :> Just 22 :> Nil :: Vec 2 (Maybe Cell)

initializationTests :: TestTree
initializationTests = testGroup "initializeMemory" [initializeMemoryTest]

bramUnitTests :: TestTree
bramUnitTests = testGroup "Bram" [backendTests, dumpTests, initializationTests]
