module Tests.Isomorphism.Assertions (
  assertIsomorphic,
  assertNetsIsomorphic,
  assertNetsNotIsomorphic,
) where

import Clash.Prelude (KnownNat, Vec)
import Core.Node (Node)
import Test.Tasty.HUnit (Assertion, assertFailure)
import Tests.Isomorphism.AbstractNet (AbstractNet)
import Tests.Isomorphism.Cells (fromCells)
import Tests.Isomorphism.Check (Mismatch (..), checkIsomorphism)
import Prelude

assertNetsIsomorphic ::
  (KnownNat n, KnownNat m, KnownNat p, Eq a) =>
  Vec n (Maybe (Node p a)) ->
  Vec m (Maybe (Node p a)) ->
  Assertion
assertNetsIsomorphic expected actual = assertIsomorphic (fromCells expected) (fromCells actual)

assertNetsNotIsomorphic ::
  (KnownNat n, KnownNat m, KnownNat p, Eq a) =>
  Vec n (Maybe (Node p a)) ->
  Vec m (Maybe (Node p a)) ->
  Assertion
assertNetsNotIsomorphic expected actual =
  case checkIsomorphism (fromCells expected) (fromCells actual) of
    Left _ -> pure ()
    Right () -> assertFailure "nets are isomorphic, but a mismatch was expected"

assertIsomorphic ::
  (Ord i, Ord j, Show i, Show j, Eq l) =>
  AbstractNet i l ->
  AbstractNet j l ->
  Assertion
assertIsomorphic expected actual =
  case checkIsomorphism expected actual of
    Right () -> pure ()
    Left mismatch -> assertFailure ("nets are not isomorphic: " ++ describe mismatch)

describe :: (Show i, Show j) => Mismatch i j -> String
describe NoStartNode =
  "no node of the actual net matches the starting node of the expected net (same agent, free port at the same position)"
describe (MissingInFirst a) =
  "the expected net has no node " ++ show a
describe (MissingInSecond b) =
  "the actual net has no node " ++ show b
describe (LabelMismatch a b) =
  "agents differ: node "
    ++ show a
    ++ " in the expected net, node "
    ++ show b
    ++ " in the actual net"
describe (PortMismatch a b k) =
  "port "
    ++ show k
    ++ " differs between node "
    ++ show a
    ++ " (expected net) and node "
    ++ show b
    ++ " (actual net); port 0 is the primary port"
describe (MappingConflict a b) =
  "node "
    ++ show a
    ++ " (expected net) and node "
    ++ show b
    ++ " (actual net) cannot be matched: one of them is already matched with another node"
describe (Disconnected n1 n2 matched) =
  "not every node is reachable from the start: the expected net has "
    ++ show n1
    ++ " nodes, the actual net has "
    ++ show n2
    ++ ", matched "
    ++ show matched
