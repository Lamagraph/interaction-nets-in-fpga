{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}

{- |
Module      : Tests.NetSpec.Config
Description : Unit tests: the net syntax in "NetSpec.Config"
-}
module Tests.NetSpec.Config (configTests) where

import Clash.Prelude (Vec (Nil, (:>)), toList)
import NetSpec.Agents (AgentLabel (..))
import NetSpec.Agents.TH (declareAgents)
import NetSpec.Config
import Test.Tasty
import Test.Tasty.HUnit
import Prelude

$( declareAgents
     "TestLabels"
     [ ("Apply", 2)
     , ("Abs", 2)
     , ("Erase", 0)
     ]
 )

type T = Term Agent TestLabels

betaLhs :: T
betaLhs = TAgent Apply (TVar 0 :> TVar 1 :> Nil)

absRhs :: T
absRhs = TAgent Abs (TVar 2 :> TAgent Erase Nil :> Nil)

betaConfig :: Config Agent TestLabels
betaConfig = Config [] [(betaLhs, absRhs)]

configTests :: TestTree
configTests =
  testGroup
    "NetSpec.Config"
    [ testCase "agentOf on an agent term" $
        agentOf betaLhs @?= Just (SomeAgent Apply)
    , testCase "agentOf on a variable" $
        agentOf (TVar 0 :: T) @?= Nothing
    , testCase "termDyn exposes the agent constructor" $
        case termDyn betaLhs of
          DynAgent a ts
            | agentLabel a == ApplyLabel -> toList ts @?= [TVar 0, TVar 1]
            | otherwise -> assertBool "wrong label" False
          DynVar _ -> assertBool "expected DynAgent" False
    , testCase "termDyn exposes the variable constructor" $
        termDyn (TVar 7 :: T) @?= DynVar 7
    , testCase "ppTerm prints a variable" $
        ppTerm (TVar 0 :: T) @?= "0"
    , testCase "ppTerm prints an agent with children" $
        ppTerm betaLhs @?= "ApplyLabel(0, 1)"
    , testCase "ppTerm prints nested terms" $
        ppTerm absRhs @?= "AbsLabel(2, EraseLabel())"
    , testCase "ppConfig prints the head/body notation" $
        ppConfig betaConfig
          @?= "⟨  | ApplyLabel(0, 1) = AbsLabel(2, EraseLabel()) ⟩"
    , testCase "ppConfig prints an interface" $
        ppConfig (Config [TVar 3, TVar 4] [(betaLhs, absRhs)])
          @?= "⟨ 3, 4 | ApplyLabel(0, 1) = AbsLabel(2, EraseLabel()) ⟩"
    , testCase "ppConfig prints an empty configuration" $
        ppConfig (Config [] [] :: Config Agent TestLabels) @?= "⟨ | ⟩"
    , testCase "Eq distinguishes terms" $
        do
          betaLhs @?= TAgent Apply (TVar 0 :> TVar 1 :> Nil)
          assertBool "Apply and Abs terms differ" $
            betaLhs /= TAgent Abs (TVar 0 :> TVar 1 :> Nil)
          assertBool "different names differ" $ (TVar 0 :: T) /= TVar 1
    , testCase "Show agrees with the pretty-printers" $
        do
          show betaLhs @?= ppTerm betaLhs
          show betaConfig @?= ppConfig betaConfig
    ]
