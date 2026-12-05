{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}

{- |
Module      : Tests.NetSpec.Assembler
Description : Unit tests: subprogram composition in "NetSpec.Assembler"
-}
module Tests.NetSpec.Assembler (assemblerTests) where

import Clash.Prelude (Vec (Nil, (:>)))
import Data.Map (Map)
import qualified Data.Map as Map
import NetSpec.Agents (AgentLabel (..))
import NetSpec.Agents.TH (declareAgents)
import NetSpec.Assembler
import NetSpec.Config
import Test.Tasty
import Test.Tasty.HUnit
import Prelude

$( declareAgents
     "PeanoLabels"
     [ ("Zero", 0)
     , ("Suc", 1)
     , ("Add", 2)
     ]
 )

type T = Term Agent PeanoLabels

zero :: T
zero = TAgent Zero Nil

suc :: T -> T
suc t = TAgent Suc (t :> Nil)

add :: T -> T -> T
add x y = TAgent Add (x :> y :> Nil)

{- | The subprogram computing 1 = Suc(Zero), exposing the result as
port 0.
-}
oneCfg :: Config Agent PeanoLabels
oneCfg = Config [TVar 0] [(suc zero, TVar 0)]

{- | The subprogram computing Add(x, y), exposing the summands as
ports 0, 1 and the result as port 2.
-}
addCfg :: Config Agent PeanoLabels
addCfg = Config [TVar 0, TVar 1, TVar 2] [(add (TVar 0) (TVar 1), TVar 2)]

assemblerTests :: TestTree
assemblerTests =
  testGroup
    "NetSpec.Assembler"
    [ testCase "instantiate renames every name" $
        do
          let (cfg', m) = instantiate oneCfg
          m @?= Map.fromList [(0, 1)]
          cfg' @?= Config [TVar 1] [(suc zero, TVar 1)]
    , testCase "fresh names never collide and keep the order" $
        do
          let cfg = Config [TVar 2, TVar 5, TVar 9] [(add (TVar 2) (TVar 5), TVar 9)]
              (cfg', m) = instantiate cfg
          m @?= Map.fromList [(2, 10), (5, 11), (9, 12)]
          cfg'
            @?= Config
              [TVar 10, TVar 11, TVar 12]
              [(add (TVar 10) (TVar 11), TVar 12)]
    , testCase "instantiate preserves nested structure" $
        do
          let cfg = Config [TVar 0] [(suc (suc (TVar 0)), zero)]
              (cfg', m) = instantiate cfg
          m @?= Map.fromList [(0, 1)]
          cfg' @?= Config [TVar 1] [(suc (suc (TVar 1)), zero)]
    , testCase "instantiate on an empty configuration" $
        instantiate (Config [] [] :: Config Agent PeanoLabels)
          @?= (Config [] [] :: Config Agent PeanoLabels, Map.empty)
    , testCase "freePorts of the one subprogram" $
        freePorts oneCfg
          @?= [(0, AtAgent (SomeAgent Suc) Principal)]
    , testCase "freePorts of the add subprogram" $
        freePorts addCfg
          @?= [ (0, AtAgent (SomeAgent Add) (Aux 0))
              , (1, AtAgent (SomeAgent Add) (Aux 1))
              , (2, AtAgent (SomeAgent Add) Principal)
              ]
    , testCase "freePorts reports the innermost agent for nested names" $
        do
          let cfg = Config [TVar 0] [(add (suc (TVar 0)) zero, zero)]
          freePorts cfg @?= [(0, AtAgent (SomeAgent Suc) (Aux 0))]
    , testCase "freePorts excludes bound names" $
        do
          let cfg = Config [TVar 0] [(add (TVar 1) (TVar 1), TVar 0)]
          freePorts cfg @?= [(0, AtAgent (SomeAgent Add) Principal)]
    , testCase "freePorts classifies a bare wire end" $
        do
          let cfg =
                Config [TVar 0, TVar 1] [(TVar 0, TVar 1)] ::
                  Config Agent PeanoLabels
          freePorts cfg @?= [(0, AtBoundary), (1, AtBoundary)]
    ]
