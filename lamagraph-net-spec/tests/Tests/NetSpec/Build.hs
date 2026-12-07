{- |
Module      : Tests.NetSpec.Build
Description : Unit tests: the do-notation builder in "NetSpec.Build"
-}
module Tests.NetSpec.Build (buildTests) where

import NetSpec.Assembler (ComposeError (DuplicateBinding, UnknownPort), Side (LeftConfig))
import NetSpec.Build
import NetSpec.Config (Config (..), Name, Term (..))
import NetSpec.Examples.Peano (
  Agent (..),
  PeanoLabels,
  add,
  addSub,
  oneSub,
  succ,
  zero,
 )
import NetSpec.Validate (freeNames, validate)
import Test.Tasty
import Test.Tasty.HUnit

-- Hide Prelude.succ: GHC reports the imported 'succ' and Prelude.succ
-- as ambiguous.
import Prelude hiding (succ)

-- | 'oneSub' as a builder action: the result is exposed.
oneP :: NetT Agent PeanoLabels Name
oneP = single (runSub oneSub [] [])

{- | 'addSub' as a builder action: both summands are given (ports 2
and 1 of 'addSub'), the result is exposed.
-}
addP :: Name -> Name -> NetT Agent PeanoLabels Name
addP first second = single (runSub addSub [2, 1] [first, second])

buildTests :: TestTree
buildTests =
  testGroup
    "NetSpec.Build"
    [ testCase "building the same net twice gives the same configuration" $
        do
          let two = build $ do
                a <- oneP
                b <- oneP
                addP a b
          two
            @?= Config
              [TVar 3]
              [ (succ zero, TVar 6)
              , (succ zero, TVar 7)
              , (add (TVar 3) (TVar 7), TVar 6)
              ]
    , testCase "unglued ports stay in the interface, glued wires leave it" $
        do
          let two = build $ do
                a <- oneP
                b <- oneP
                addP a b
          freeNames two @?= [3]
    , testCase "a subprogram's names are renamed away from the accumulator's" $
        buildEither (do a <- oneP; b <- oneP; pure (a, b))
          @?= Right
            ( Config
                [TVar 1, TVar 2]
                [(succ zero, TVar 1), (succ zero, TVar 2)]
            , (1, 2)
            )
    , testCase "runSub returns the remaining ports in the subprogram's interface order" $
        buildEither (do a <- oneP; _ <- oneP; runSub addSub [2] [a])
          @?= Right
            ( Config
                [TVar 2, TVar 3, TVar 4]
                [ (succ zero, TVar 6)
                , (succ zero, TVar 2)
                , (add (TVar 3) (TVar 4), TVar 6)
                ]
            , [3, 4]
            )
    , testCase "runSub reports a port/wire length mismatch" $
        buildEither (runSub oneSub [0] []) @?= Left (BadPortCount 1 0)
    , testCase "runSub reports an unknown port" $
        buildEither (runSub oneSub [99] [0]) @?= Left (ComposeFailed (UnknownPort LeftConfig 99))
    , testCase "runSub reports a duplicate binding" $
        buildEither (runSub addSub [2, 2] [1, 2]) @?= Left (ComposeFailed (DuplicateBinding LeftConfig 2))
    , testCase "single expects exactly one port" $
        do
          let s0 :: NetT Agent PeanoLabels Name
              s0 = single (pure [])
              s2 :: NetT Agent PeanoLabels Name
              s2 = single (pure [1, 2])
              s1 :: NetT Agent PeanoLabels Name
              s1 = single (pure [7])
          buildEither s0 @?= Left (BadPortCount 1 0)
          buildEither s2 @?= Left (BadPortCount 1 2)
          buildEither s1 @?= Right (Config [] [], 7)
    , testCase "every built net validates" $
        do
          let two = build $ do
                a <- oneP
                b <- oneP
                addP a b
          case validate two of
            Right _ -> return ()
            Left errs -> assertBool ("validation failed: " ++ show errs) False
    ]
