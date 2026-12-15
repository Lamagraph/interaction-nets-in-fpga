{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}

{- |
Module      : Tests.NetSpec.Rule
Description : Unit tests: the rule EDSL class in "NetSpec.Rule" (toy backend)
-}
module Tests.NetSpec.Rule (ruleTests) where

import Clash.Prelude (Vec (Nil, (:>)), natVal)
import Clash.Promoted.Nat (SNat (SNat))
import Clash.Sized.Vector (unsafeFromList)
import qualified Clash.Sized.Vector as Vec
import Control.Monad (forM_)
import Control.Monad.Identity (Identity)
import Control.Monad.State (evalState, execState, runState)
import Control.Monad.Trans.State (StateT, get, modify, put)
import NetSpec.Agents (AgentLabel (..))
import NetSpec.Agents.TH (declareAgents)
import NetSpec.Rule (RuleBackend (..))
import Test.Tasty
import Test.Tasty.HUnit
import Prelude

$( declareAgents
     "RuleTestLabels"
     [ ("Apply", 2)
     , ("Erase", 0)
     ]
 )

{- | Toy backend state: the created agents (in creation order) and the
recorded wires.
-}
data ToyState = ToyState
  { _toyAgents :: [Int]
  , _toyWires :: [((Int, Int), (Int, Int))]
  }
  deriving (Show, Eq)

instance RuleBackend (StateT ToyState Identity) where
  -- \| The toy port: (agent index, port index), port 0 the principal port.
  type Port (StateT ToyState Identity) = (Int, Int)
  type AgentSet (StateT ToyState Identity) = RuleTestLabels
  fresh ::
    forall sing.
    (AgentLabel sing RuleTestLabels) =>
    sing ->
    StateT ToyState Identity ((Int, Int), Vec (AgentArityOf sing) (Int, Int))
  fresh _sing = do
    st <- get
    let i = length (_toyAgents st)
        arity = fromIntegral (natVal (SNat @(AgentArityOf sing)))
        secs = [(i, j) | j <- [1 .. arity]]
    put st{_toyAgents = _toyAgents st ++ [i]}
    pure ((i, 0), unsafeFromList secs)
  wire p1 p2 = modify $ \st -> st{_toyWires = _toyWires st ++ [(p1, p2)]}
  mapPorts = forM_

{- | A small rule body: two fresh agents, pairwise wiring of the pair's
ports, and a 'mapPorts' pass over one fresh agent's secondary ports. The
'AgentLabel' constraint is pushed out to the signature and solved at the
instantiation site, where the backend's 'AgentSet' is concrete.
-}
toyBody ::
  forall m.
  (Monad m, RuleBackend m, AgentLabel (Agent 'ApplyKind) (AgentSet m)) =>
  Vec 2 (Port m) ->
  Vec 2 (Port m) ->
  m ()
toyBody (l1 :> l2 :> Nil) (r1 :> r2 :> Nil) = do
  (p1, s1) <- fresh (Apply :: Agent 'ApplyKind)
  (p2, s2) <- fresh (Apply :: Agent 'ApplyKind)
  wire l1 r1
  wire l2 r2
  wire p1 (Vec.head s2)
  mapPorts s1 $ \port -> wire port p2
toyBody _ _ = error "toyBody: expected two arity-2 port vectors"

ruleTests :: TestTree
ruleTests =
  testGroup
    "NetSpec.Rule"
    [ testCase "fresh returns the principal port and arity-sized secondary ports" $
        runState (fresh (Apply :: Agent 'ApplyKind)) (ToyState [] [])
          @?= (((0, 0), (0, 1) :> (0, 2) :> Nil), ToyState [0] [])
    , testCase "fresh for an arity-0 agent returns an empty port vector" $
        runState (fresh (Erase :: Agent 'EraseKind)) (ToyState [] [])
          @?= (((0, 0), Nil), ToyState [0] [])
    , testCase "fresh allocates agents in creation order" $
        let (p1, _) = evalState (fresh (Apply :: Agent 'ApplyKind)) (ToyState [] [])
            (p2, _) = evalState (fresh (Erase :: Agent 'EraseKind)) (ToyState [0] [])
         in (p1, p2) @?= ((0, 0), (1, 0))
    , testCase "a body wires through the backend in call order" $
        let st = execState (toyBody ((9, 0) :> (9, 1) :> Nil) ((8, 0) :> (8, 1) :> Nil)) (ToyState [] [])
         in _toyWires st
              @?= [ ((9, 0), (8, 0))
                  , ((9, 1), (8, 1))
                  , ((0, 0), (1, 1))
                  , ((0, 1), (1, 0))
                  , ((0, 2), (1, 0))
                  ]
    , testCase "mapPorts threads the backend state left to right" $
        let st = execState (mapPorts ((0, 1) :> (0, 2) :> Nil) (\port -> wire port (1, 0))) (ToyState [] [])
         in _toyWires st @?= [((0, 1), (1, 0)), ((0, 2), (1, 0))]
    ]
