module Tests.Isomorphism.Assertions (
  assertNetsIsomorphic,
  assertNetsNotIsomorphic,
) where

import Clash.Prelude (KnownNat, Vec)
import Core.Node (Node)
import Test.Tasty.HUnit (Assertion, assertFailure)
import Tests.Isomorphism.Check (Mismatch (..), Side (..), checkIsomorphism)
import Tests.Isomorphism.NetSnapshot (fromVec)
import Prelude

assertNetsIsomorphic ::
  (KnownNat n, KnownNat m, KnownNat p, Eq a) =>
  Vec n (Maybe (Node p a)) ->
  Vec m (Maybe (Node p a)) ->
  Assertion
assertNetsIsomorphic expected actual =
  case checkIsomorphism (fromVec expected) (fromVec actual) of
    Right () -> pure ()
    Left mismatch -> assertFailure ("nets are not isomorphic: " ++ describe mismatch)

assertNetsNotIsomorphic ::
  (KnownNat n, KnownNat m, KnownNat p, Eq a) =>
  Vec n (Maybe (Node p a)) ->
  Vec m (Maybe (Node p a)) ->
  Assertion
assertNetsNotIsomorphic expected actual =
  case checkIsomorphism (fromVec expected) (fromVec actual) of
    Left _ -> pure ()
    Right () -> assertFailure "nets are isomorphic, but a mismatch was expected"

sideName :: Side -> String
sideName FirstNet = "expected"
sideName SecondNet = "actual"

describe :: Mismatch -> String
describe NoStartNode =
  "no node of the actual net matches the starting node of the expected net (same agent, free port at the same position)"
describe (MissingNode side addr) =
  "the " ++ sideName side ++ " net has no node at address " ++ show addr
describe (LabelMismatch a b) =
  "agents differ: address "
    ++ show a
    ++ " in the expected net, address "
    ++ show b
    ++ " in the actual net"
describe (PortMismatch a b i) =
  "port "
    ++ show i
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
