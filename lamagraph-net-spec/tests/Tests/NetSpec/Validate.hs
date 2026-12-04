{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}

{- |
Module      : Tests.NetSpec.Validate
Description : Unit tests: structural validation in "NetSpec.Validate"
-}
module Tests.NetSpec.Validate (validateTests) where

import Clash.Prelude (Vec (Nil, (:>)))
import Data.Map (Map)
import qualified Data.Map as Map
import NetSpec.Agents (AgentLabel (..))
import NetSpec.Agents.TH (declareAgents)
import NetSpec.Config
import NetSpec.Validate
import Test.Tasty
import Test.Tasty.HUnit
import Prelude

$( declareAgents
     "ValLabels"
     [ ("A", 2)
     , ("B", 0)
     ]
 )

type T = Term Agent ValLabels

a :: T -> T -> T
a x y = TAgent A (x :> y :> Nil)

b :: T
b = TAgent B Nil

validateTests :: TestTree
validateTests =
  testGroup
    "NetSpec.Validate"
    [ testCase "valid closed net" $
        do
          validate (Config [] [(a (TVar 0) (TVar 1), a (TVar 0) (TVar 1))])
            @?= Right (Map.fromList [(0, 2), (1, 2)])
          assertBool "closed" $
            isClosed (Config [] [(a (TVar 0) (TVar 1), a (TVar 0) (TVar 1))])
    , testCase "valid open net" $
        do
          let cfg = Config [TVar 0, TVar 1] [(a (TVar 0) (TVar 1), b)]
          validate cfg @?= Right (Map.fromList [(0, 2), (1, 2)])
          assertBool "not closed" $ not (isClosed cfg)
          freeNames cfg @?= [0, 1]
    , testCase "name occurring three times" $
        validate (Config [TVar 1] [(a (TVar 0) (TVar 0), a (TVar 0) (TVar 1))])
          @?= Left [TooManyOccurrences 0 3]
    , testCase "dangling names" $
        validate (Config [] [(a (TVar 0) (TVar 1), b)])
          @?= Left [DanglingName 0, DanglingName 1]
    , testCase "interface-only name" $
        validate (Config [TVar 0] [(a (TVar 1) (TVar 1), b)])
          @?= Left [InterfaceOnlyName 0]
    , testCase "name twice in interface" $
        validate (Config [TVar 0, TVar 0] [(a (TVar 1) (TVar 1), b)])
          @?= Left [InterfaceOnlyName 0]
    , testCase "empty configuration" $
        do
          validate (Config [] [] :: Config Agent ValLabels) @?= Right Map.empty
          assertBool "closed" $
            isClosed (Config [] [] :: Config Agent ValLabels)
    , testCase "errors accumulate" $
        validate (Config [] [(a (TVar 0) (TVar 0), a (TVar 0) (TVar 1))])
          @?= Left [TooManyOccurrences 0 3, DanglingName 1]
    ]
