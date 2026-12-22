{-# LANGUAGE OverloadedStrings #-}

module Tests.Isomorphism.Properties (isomorphismProperties) where

import Control.Monad (foldM)
import Core.Concrete.ReduceRulesLambda (AgentSimpleLambda (..))
import Data.Either (isLeft)
import Data.List (permutations)
import qualified Data.Map.Strict as M
import Hedgehog (Gen, Property, assert, forAll, forAllWith, property, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testPropertyNamed)
import Tests.Isomorphism.AbstractNet
import Tests.Isomorphism.Check
import Prelude

type Net = AbstractNet Int AgentSimpleLambda

type Slot = (Int, Int)

pool :: [Int]
pool = [0 .. 99]

arity :: AgentSimpleLambda -> Int
arity Erase = 1
arity _ = 3

showNet :: Net -> String
showNet = show . M.toList . netAgents

genLinks :: Int -> Gen ([AgentSimpleLambda], [(Slot, Slot)])
genLinks n = do
  firstAgent <- Gen.element [Apply, Abstract, Erase]
  (agents, free, links) <- foldM grow ([firstAgent], slotsOf 0 firstAgent, []) [1 .. n - 1]
  shuffled <- Gen.shuffle free
  extra <- pairUp shuffled
  pure (agents, links ++ extra)
 where
  slotsOf k a = [(k, s) | s <- [0 .. arity a - 1]]
  grow (agents, free, links) k = do
    agent <- Gen.element (if length free <= 1 then [Apply, Abstract] else [Apply, Abstract, Erase])
    f <- Gen.element free
    s <- Gen.element [0 .. arity agent - 1]
    let own = [slot | slot@(_, i) <- slotsOf k agent, i /= s]
    pure (agents ++ [agent], filter (/= f) free ++ own, links ++ [(f, (k, s))])
  pairUp (a : b : rest) = do
    keep <- Gen.bool
    more <- pairUp rest
    pure (if keep then (a, b) : more else more)
  pairUp _ = pure []

assemble :: [AgentSimpleLambda] -> [(Slot, Slot)] -> [Int] -> Net
assemble agents links ids =
  AbstractNet (M.fromList [(ids !! k, mkAgent k a) | (k, a) <- zip [0 ..] agents])
 where
  conn = M.fromList (concatMap (\(x, y) -> [(x, y), (y, x)]) links)
  portAt k s = maybe Free (\(j, t) -> Linked (ids !! j) t) (M.lookup (k, s) conn)
  mkAgent k a = Agent a [portAt k s | s <- [0 .. arity a - 1]]

genNet :: Int -> Gen Net
genNet maxNodes = do
  n <- Gen.int (Range.linear 1 maxNodes)
  (agents, links) <- genLinks n
  ids <- Gen.shuffle pool
  pure (assemble agents links ids)

relabel :: [Int] -> Int -> Int
relabel shuffled a = M.findWithDefault a a (M.fromList (zip pool shuffled))

flipLabel :: AgentSimpleLambda -> AgentSimpleLambda
flipLabel Apply = Abstract
flipLabel _ = Apply

flipAt :: Int -> Net -> Net
flipAt a (AbstractNet agents) =
  AbstractNet (M.adjust (\agent -> agent{agentLabel = flipLabel (agentLabel agent)}) a agents)

bruteForce :: Net -> Net -> Bool
bruteForce net1 net2 =
  M.size (netAgents net1) == M.size (netAgents net2)
    && any try (permutations (M.keys (netAgents net2)))
 where
  keys1 = M.keys (netAgents net1)
  try p =
    let table = M.fromList (zip keys1 p)
     in mapIds (\a -> M.findWithDefault a a table) net1 == net2

genPair :: Gen (Net, Net)
genPair = do
  net1 <- genNet 5
  net2 <- Gen.choice [renumbered net1, flipped net1, genNet 5]
  pure (net1, net2)
 where
  renumbered net = (\shuffled -> mapIds (relabel shuffled) net) <$> Gen.shuffle pool
  flipped net = (`flipAt` net) <$> Gen.element (M.keys (netAgents net))

prop_renumbering :: Property
prop_renumbering = property $ do
  net <- forAllWith showNet (genNet 40)
  shuffled <- forAll (Gen.shuffle pool)
  checkIsomorphism net (mapIds (relabel shuffled) net) === Right ()

prop_label_change :: Property
prop_label_change = property $ do
  net <- forAllWith showNet (genNet 40)
  address <- forAll (Gen.element (M.keys (netAgents net)))
  assert (isLeft (checkIsomorphism net (flipAt address net)))

prop_brute_force :: Property
prop_brute_force = property $ do
  (net1, net2) <- forAllWith (\(a, b) -> showNet a ++ "\n" ++ showNet b) genPair
  isIsomorphic net1 net2 === bruteForce net1 net2

isomorphismProperties :: TestTree
isomorphismProperties =
  testGroup
    "Isomorphism, random nets"
    [ testPropertyNamed "renumbering keeps the net" "prop_renumbering" prop_renumbering
    , testPropertyNamed "changing an agent breaks the isomorphism" "prop_label_change" prop_label_change
    , testPropertyNamed "agrees with brute force on small nets" "prop_brute_force" prop_brute_force
    ]
