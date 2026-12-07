{- |
Module      : Tests.NetSpec.Examples.Peano
Description : Unit tests: Peano example nets in "NetSpec.Examples.Peano"
-}
module Tests.NetSpec.Examples.Peano (peanoExampleTests) where

import NetSpec.Assembler (PortKind (..), PortSite (..), freePorts)
import NetSpec.Config (Config (..), SomeAgent (..), Term (..))
import NetSpec.Examples.Peano
import NetSpec.Validate (freeNames, validate)
import Test.Tasty
import Test.Tasty.HUnit

-- Hide Prelude.succ: GHC reports the imported 'succ' and Prelude.succ
-- as ambiguous.
import Prelude hiding (succ)

peanoExampleTests :: TestTree
peanoExampleTests =
  testGroup
    "NetSpec.Examples.Peano"
    [ testCase "every example validates" $
        do
          mapM_
            ( \cfg -> case validate cfg of
                Right _ -> return ()
                Left errs -> assertBool ("validation failed: " ++ show errs) False
            )
            [oneSub, addSub, plusOne, onePlusZero, runningExample, two]
    , testCase "plusOne exposes the result and the second summand" $
        freeNames plusOne @?= [1, 2]
    , testCase "onePlusZero exposes the second summand" $
        freeNames onePlusZero @?= [1]
    , testCase "runningExample exposes the result" $
        freeNames runningExample @?= [0]
    , testCase "two is 1 + 1 with a single result port" $
        do
          two
            @?= Config
              [TVar 2]
              [ (succ zero, TVar 5)
              , (succ zero, TVar 4)
              , (add (TVar 2) (TVar 5), TVar 4)
              ]
          freePorts two @?= [(2, AtAgent (SomeAgent Add) (Aux 0))]
    ]
