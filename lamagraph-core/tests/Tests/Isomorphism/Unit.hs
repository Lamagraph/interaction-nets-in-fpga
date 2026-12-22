module Tests.Isomorphism.Unit (isomorphismUnitTests) where

import qualified Clash.Prelude as C
import Core.Concrete.Initial (
  initialEpsAppToIdNode,
  initialEpsAppToIdSimpleNode,
  initialIdApplyToIdNode,
  initialIdEraseNode,
  initialLoopEdge,
 )
import Core.Concrete.ReduceRulesLambda (AgentSimpleLambda (..))
import Core.Node
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase)
import Tests.Isomorphism.AbstractNet (mapIds)
import Tests.Isomorphism.Assertions (assertIsomorphic, assertNetsIsomorphic, assertNetsNotIsomorphic)
import Tests.Isomorphism.Cells (fromCells)
import Prelude

type Cells = C.Vec CellsNumber (Maybe (Node 2 AgentSimpleLambda))

place :: [(Int, Node 2 AgentSimpleLambda)] -> Cells
place = foldr (\(i, n) cells -> C.replace i (Just n) cells) (C.repeat Nothing)

addr :: Int -> AddressNumber
addr = fromIntegral

applyErase :: Int -> Int -> Cells
applyErase a e = place [(a, apply), (e, erase)]
 where
  apply = Node NotConnected (Just (Connected (Port (addr e) Primary)) C.:> Just NotConnected C.:> C.Nil) Apply
  erase = Node (Connected (Port (addr a) (Id 0))) (C.repeat Nothing) Erase

applyEraseOtherPort :: Int -> Int -> Cells
applyEraseOtherPort a e = place [(a, apply), (e, erase)]
 where
  apply = Node NotConnected (Just NotConnected C.:> Just (Connected (Port (addr e) Primary)) C.:> C.Nil) Apply
  erase = Node (Connected (Port (addr a) (Id 1))) (C.repeat Nothing) Erase

fork :: Int -> Int -> Int -> Cells
fork a e b = place [(a, apply), (e, erase), (b, lambda)]
 where
  apply =
    Node
      NotConnected
      (Just (Connected (Port (addr e) Primary)) C.:> Just (Connected (Port (addr b) Primary)) C.:> C.Nil)
      Apply
  erase = Node (Connected (Port (addr a) (Id 0))) (C.repeat Nothing) Erase
  lambda = Node (Connected (Port (addr a) (Id 1))) (C.repeat (Just NotConnected)) Abstract

forkSwapped :: Int -> Int -> Int -> Cells
forkSwapped a e b = place [(a, apply), (e, erase), (b, lambda)]
 where
  apply =
    Node
      NotConnected
      (Just (Connected (Port (addr b) Primary)) C.:> Just (Connected (Port (addr e) Primary)) C.:> C.Nil)
      Apply
  erase = Node (Connected (Port (addr a) (Id 1))) (C.repeat Nothing) Erase
  lambda = Node (Connected (Port (addr a) (Id 0))) (C.repeat (Just NotConnected)) Abstract

initialNets :: [(String, Cells)]
initialNets =
  [ ("id apply id", initialIdApplyToIdNode)
  , ("eps app id", initialEpsAppToIdNode)
  , ("eps app id simple", initialEpsAppToIdSimpleNode)
  , ("id erase", initialIdEraseNode)
  , ("loop edge", fmap (fmap _containedNode) initialLoopEdge)
  ]

relabelings :: [(String, AddressNumber -> AddressNumber)]
relabelings =
  [ ("shift", (+ 5))
  , ("reflect", (15 -))
  , ("multiply", \a -> 3 * a + 1)
  ]

initialNetsRenumbered :: TestTree
initialNetsRenumbered =
  testGroup
    "initial nets keep their shape when renumbered"
    [ testCase (name ++ ", " ++ label) (assertIsomorphic net (mapIds f net))
    | (name, cells) <- initialNets
    , let net = fromCells cells
    , (label, f) <- relabelings
    ]

isomorphismUnitTests :: TestTree
isomorphismUnitTests =
  testGroup
    "Isomorphism"
    [ testCase "the same net" $
        assertNetsIsomorphic (fork 0 1 2) (fork 0 1 2)
    , testCase "agents at other addresses" $
        assertNetsIsomorphic (applyErase 0 1) (applyErase 5 9)
    , testCase "the order of agents in memory is reversed" $
        assertNetsIsomorphic (applyErase 0 1) (applyErase 1 0)
    , testCase "three agents at other addresses" $
        assertNetsIsomorphic (fork 0 1 2) (fork 7 3 12)
    , testCase "the free port is on another position" $
        assertNetsNotIsomorphic (applyErase 0 1) (applyEraseOtherPort 0 1)
    , testCase "the auxiliary ports lead to swapped agents" $
        assertNetsNotIsomorphic (fork 0 1 2) (forkSwapped 0 1 2)
    , testCase "an agent is missing" $
        assertNetsNotIsomorphic (fork 0 1 2) (applyErase 0 1)
    , initialNetsRenumbered
    ]
