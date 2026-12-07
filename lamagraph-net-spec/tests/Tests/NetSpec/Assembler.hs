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
import NetSpec.Validate (ValidationError (DanglingName, TooManyOccurrences))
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
    , testCase "compose glues a one into an add (Peano step)" $
        compose [(0, 0)] oneCfg addCfg
          @?= Right
            ( Config
                [TVar 4, TVar 5]
                [(suc zero, TVar 6), (add (TVar 6) (TVar 4), TVar 5)]
            )
    , testCase "compose glues two ones into an add (Peano two)" $
        do
          let m1 =
                Config [TVar 4, TVar 5] [(suc zero, TVar 6), (add (TVar 6) (TVar 4), TVar 5)]
          freePorts m1
            @?= [ (4, AtAgent (SomeAgent Add) (Aux 1))
                , (5, AtAgent (SomeAgent Add) Principal)
                ]
          compose [(0, 4)] oneCfg m1
            @?= Right
              ( Config
                  [TVar 8]
                  [ (suc zero, TVar 10)
                  , (suc zero, TVar 9)
                  , (add (TVar 9) (TVar 10), TVar 8)
                  ]
              )
    , testCase "compose solves name capture" $
        do
          let capA = Config [TVar 3] [(add (TVar 5) (TVar 5), TVar 3)]
              capB = Config [TVar 7] [(add (TVar 3) (TVar 3), TVar 7)]
          compose [(3, 7)] capA capB
            @?= Right
              ( Config
                  []
                  [(add (TVar 7) (TVar 7), TVar 10), (add (TVar 8) (TVar 8), TVar 10)]
              )
    , testCase "compose reports an unknown port" $
        do
          compose [(99, 0)] oneCfg addCfg @?= Left (UnknownPort LeftConfig 99)
          compose [(0, 99)] oneCfg addCfg @?= Left (UnknownPort RightConfig 99)
    , testCase "compose reports a duplicate binding" $
        compose [(0, 0), (0, 1)] oneCfg addCfg @?= Left (DuplicateBinding LeftConfig 0)
    , testCase "compose reports an invalid glued result in original names" $
        do
          let badA = Config [] [(suc zero, TVar 0), (zero, TVar 9)]
          compose [(0, 0)] badA addCfg @?= Left (InvalidGluedResult [DanglingName 9])
    , testCase "compose with an empty map is the disjoint union" $
        compose [] oneCfg addCfg
          @?= Right
            ( Config
                [TVar 1, TVar 3, TVar 4, TVar 5]
                [(suc zero, TVar 1), (add (TVar 3) (TVar 4), TVar 5)]
            )
    , testCase "compose rejects a shared port name in a disjoint union" $
        compose [] oneCfg oneCfg
          @?= Left (InvalidGluedResult [TooManyOccurrences 0 4])
    ]
