module Tests.Core.Unit.Ddr (ddrUnitTests) where

import Clash.Prelude
import Core.Memory.Ddr (ddrLineMemory)
import Core.Memory.Memory
import Data.Maybe (fromMaybe)
import Protocols.Axi.Helper
import Protocols.Ddr.Helper (DdrAxiIn, DdrAxiOut)
import Test.Tasty
import Test.Tasty.HUnit
import qualified Prelude as P

type Cell = Unsigned 8

type Address = Index 4

type Line = Vec 2 Cell

type LineRequest = ToMem Address Line

type LineInput = (LineRequest, Bool, DdrAxiIn)

type LineResult = (FromMem Line, DdrAxiOut, Bool)

available :: FromMem a
available = FromMem True Nothing

busy :: FromMem a
busy = FromMem False Nothing

readResponse :: a -> FromMem a
readResponse cell = FromMem False (Just (ReadData cell))

writeAck :: FromMem a
writeAck = FromMem False (Just WriteAck)

idleRequest :: ToMem addr cell
idleRequest = ToMem Nothing

idleBus :: DdrAxiIn
idleBus = idleSlave

idleLineInput :: LineInput
idleLineInput = (idleRequest, True, idleBus)

lineTrace :: [Bool] -> [LineInput] -> [LineResult]
lineTrace resets inputs =
  sampleN @System (P.length inputs)
    $ withClockResetEnable
      clockGen
      (unsafeFromActiveHigh (fromList (resets P.++ P.repeat False)))
      enableGen
    $ let (response, axiOut, failed) =
            ddrLineMemory
              (SNat @2)
              (fromList (P.map (\(request, _, _) -> request) inputs P.++ P.repeat idleRequest))
              (fromList (P.map (\(_, calibrated, _) -> calibrated) inputs P.++ P.repeat False))
              (fromList (P.map (\(_, _, axi) -> axi) inputs P.++ P.repeat idleBus))
       in bundle (response, axiOut, failed)

lineTestTemplate :: TestName -> [Bool] -> [LineInput] -> ([LineResult] -> Assertion) -> TestTree
lineTestTemplate testName resets inputs check =
  testCase testName $ check (lineTrace resets inputs)

lineResponses :: [LineResult] -> [FromMem Line]
lineResponses trace = [response | (response, _, _) <- trace]

lineAxiOutputs :: [LineResult] -> [DdrAxiOut]
lineAxiOutputs trace = [axi | (_, axi, _) <- trace]

lineFailures :: [LineResult] -> [Bool]
lineFailures trace = [failed | (_, _, failed) <- trace]

hasBusActivity :: DdrAxiOut -> Bool
hasBusActivity axi =
  awvalid axi || wvalid axi || arvalid axi || bready axi || rready axi

lineWriteTest :: TestTree
lineWriteTest =
  lineTestTemplate "a line write sends one W beat per cell and acknowledges B" [] inputs $ \trace -> do
    let bus = lineAxiOutputs trace
    lineResponses trace @?= [available, busy, busy, writeAck, available]
    P.map awvalid bus @?= [False, True, False, False, False]
    P.map wvalid bus @?= [False, True, True, False, False]
    P.map wlast bus @?= [False, False, True, False, False]
    awaddr (bus P.!! 1) @?= 64
    wdata (bus P.!! 1) @?= 0xAA
    wdata (bus P.!! 2) @?= 0xBB
    P.map awlen bus @?= P.replicate 5 1
    bready (bus P.!! 3) @?= True
    lineFailures trace @?= P.replicate 5 False
 where
  inputs =
    [ (ToMem (Just (MemWrite 1 (0xAA :> 0xBB :> Nil))), True, idleBus)
    , (idleRequest, True, idleBus{awready = True, wready = True})
    , (idleRequest, True, idleBus{wready = True})
    , (idleRequest, True, idleBus{bvalid = True})
    , idleLineInput
    ]

lineReadTest :: TestTree
lineReadTest =
  lineTestTemplate "a line read issues AR and assembles the R beats in order" [] inputs $ \trace -> do
    let bus = lineAxiOutputs trace
    lineResponses trace
      @?= [ available
          , busy
          , busy
          , readResponse (0xAA :> 0xBB :> Nil)
          , available
          ]
    P.map arvalid bus @?= [False, True, False, False, False]
    araddr (bus P.!! 1) @?= 128
    P.map arlen bus @?= P.replicate 5 1
    P.map rready bus @?= [False, False, True, True, False]
    lineFailures trace @?= P.replicate 5 False
 where
  inputs =
    [ (ToMem (Just (MemRead 2)), True, idleBus)
    , (idleRequest, True, idleBus{arready = True})
    , (idleRequest, True, idleBus{rvalid = True, rdata = 0xAA, rlast = False})
    , (idleRequest, True, idleBus{rvalid = True, rdata = 0xBB, rlast = True})
    , idleLineInput
    ]

lineLatencyTest :: TestTree
lineLatencyTest =
  lineTestTemplate
    "a write and a subsequent read complete after about 30 cycles of AXI latency"
    []
    inputs
    $ \trace -> do
      let responses = lineResponses trace
          bus = lineAxiOutputs trace
      responses P.!! 31 @?= busy
      responses P.!! 32 @?= writeAck
      responses P.!! 65 @?= busy
      responses P.!! 66 @?= readResponse (0x11 :> 0x22 :> Nil)
      responses P.!! 67 @?= available
      awaddr (bus P.!! 1) @?= 64
      wdata (bus P.!! 1) @?= 0x11
      wdata (bus P.!! 2) @?= 0x22
      araddr (bus P.!! 35) @?= 64
      lineFailures trace @?= P.replicate 68 False
 where
  inputs = timedInputs 68 events
  events :: [(Int, LineInput)]
  events =
    [ (0, (ToMem (Just (MemWrite 1 (0x11 :> 0x22 :> Nil))), True, idleBus))
    , (1, (idleRequest, True, idleBus{awready = True, wready = True}))
    , (2, (idleRequest, True, idleBus{wready = True}))
    , (32, (idleRequest, True, idleBus{bvalid = True}))
    , (34, (ToMem (Just (MemRead 1)), True, idleBus))
    , (35, (idleRequest, True, idleBus{arready = True}))
    , (65, (idleRequest, True, idleBus{rvalid = True, rdata = 0x11, rlast = False}))
    , (66, (idleRequest, True, idleBus{rvalid = True, rdata = 0x22, rlast = True}))
    ]
  timedInputs :: Int -> [(Int, LineInput)] -> [LineInput]
  timedInputs cycles events' = P.map pick [0 .. cycles - 1]
   where
    pick tick = fromMaybe idleLineInput (P.lookup tick events')

lineErrorTest :: TestTree
lineErrorTest =
  lineTestTemplate "a premature rlast latches the line transfer failure" [] inputs $ \trace -> do
    let bus = lineAxiOutputs trace
    lineResponses trace @?= [available, busy, busy, busy]
    P.map rready bus @?= [False, False, True, False]
    P.map hasBusActivity bus @?= [False, True, True, False]
    lineFailures trace @?= [False, False, True, True]
 where
  inputs =
    [ (ToMem (Just (MemRead 0)), True, idleBus)
    , (idleRequest, True, idleBus{arready = True})
    , (idleRequest, True, idleBus{rvalid = True, rlast = True})
    , idleLineInput
    ]

lineResetTest :: TestTree
lineResetTest =
  lineTestTemplate
    "reset masks the response and bus outputs and cancels the transfer"
    [False, True, False]
    inputs
    $ \trace -> do
      let bus = lineAxiOutputs trace
      lineResponses trace @?= [available, busy, available]
      P.map hasBusActivity bus @?= [False, False, False]
      bus P.!! 1 @?= idleMaster
      lineFailures trace @?= [False, False, False]
 where
  inputs =
    [ (ToMem (Just (MemRead 0)), True, idleBus)
    , idleLineInput
    , idleLineInput
    ]

ddrUnitTests :: TestTree
ddrUnitTests =
  testGroup
    "Ddr"
    [ lineWriteTest
    , lineReadTest
    , lineLatencyTest
    , lineErrorTest
    , lineResetTest
    ]
