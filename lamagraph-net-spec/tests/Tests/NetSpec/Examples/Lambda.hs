{- |
Module      : Tests.NetSpec.Examples.Lambda
Description : Unit tests: lambda-calculus example nets in
"NetSpec.Examples.Lambda"
-}
module Tests.NetSpec.Examples.Lambda (lambdaExampleTests) where

import NetSpec.Assembler (PortKind (..), PortSite (..), freePorts)
import NetSpec.Config (Config (..), SomeAgent (..), Term (..))
import NetSpec.Examples.Lambda
import NetSpec.Lambda (Agent (Apply))
import NetSpec.Validate (freeNames, validate)
import Test.Tasty
import Test.Tasty.HUnit
import Prelude

lambdaExampleTests :: TestTree
lambdaExampleTests =
  testGroup
    "NetSpec.Examples.Lambda"
    [ testCase "every example validates" $
        do
          mapM_
            ( \cfg -> case validate cfg of
                Right _ -> return ()
                Left errs -> assertBool ("validation failed: " ++ show errs) False
            )
            [identity, selfApplyIdentity, erasedApplication, selfApply, applySub, composedSelfApplyIdentity]
    , testCase "identity exposes the result" $
        freeNames identity @?= [0]
    , testCase "selfApplyIdentity exposes the result" $
        freeNames selfApplyIdentity @?= [5]
    , testCase "erasedApplication is closed" $
        freeNames erasedApplication @?= []
    , testCase "selfApply exposes the result" $
        freeNames selfApply @?= [0]
    , testCase "applySub exposes result, argument, and function" $
        freeNames applySub @?= [0, 1, 2]
    , testCase "composedSelfApplyIdentity is the identity applied to an open argument" $
        do
          composedSelfApplyIdentity
            @?= Config
              [TVar 3, TVar 4]
              [(abstract (TVar 2) (TVar 2), TVar 5), (apply (TVar 3) (TVar 4), TVar 5)]
          freePorts composedSelfApplyIdentity
            @?= [ (3, AtAgent (SomeAgent Apply) (Aux 0))
                , (4, AtAgent (SomeAgent Apply) (Aux 1))
                ]
    ]
