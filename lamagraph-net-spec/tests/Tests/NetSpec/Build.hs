{- |
Module      : Tests.NetSpec.Build
Description : Unit tests: the do-notation builder in "NetSpec.Build"
-}
module Tests.NetSpec.Build (buildTests) where

import NetSpec.Assembler (
  ComposeError (DuplicateBinding, UnknownPort),
  ConnectError (ConnectNotFree, ConnectSelf),
  Side (LeftConfig),
 )
import NetSpec.Build
import NetSpec.Config (Config (..), Name, Term (..))
import NetSpec.Examples.Peano (
  Agent (..),
  PeanoLabels,
  add,
  addP,
  addSub,
  oneP,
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

-- The result type of the negative tests' programs (each returns @()@); the
-- annotation pins the agent and label so the error's 'Show' is unambiguous.
type Res = Either BuildError (Config Agent PeanoLabels, ())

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
    , testCase "newNode returns the subprogram's ports in interface order" $
        buildEither (newNode addSub)
          @?= Right (Config [TVar 1, TVar 2, TVar 3] [(add (TVar 1) (TVar 2), TVar 3)], [1, 2, 3])
    , testCase "interface sets the declared port order" $
        buildEither (do [r, s, f] <- newNode addSub; interface [f, r, s]; pure [f, r, s])
          @?= Right (Config [TVar 3, TVar 1, TVar 2] [(add (TVar 1) (TVar 2), TVar 3)], [3, 1, 2])
    , testCase "connect merges two free wires; the merged wire leaves the interface" $
        buildEither (do [r, s, f] <- newNode addSub; [o] <- newNode oneSub; connect f o; interface [r, s]; pure [r, s])
          @?= Right (Config [TVar 1, TVar 2] [(add (TVar 1) (TVar 2), TVar 3), (succ zero, TVar 3)], [1, 2])
    , testCase "connect rejects a self-connection" $
        case (buildEither (do [r, _s, _f] <- newNode addSub; connect r r) :: Res) of
          Left (ConnectFailed (ConnectSelf _)) -> return ()
          other -> assertBool ("expected ConnectSelf, got " ++ show other) False
    , testCase "connect rejects reusing an already-consumed wire" $
        case (buildEither (do [r, s, f] <- newNode addSub; [o] <- newNode oneSub; connect f o; connect f r) :: Res) of
          Left (ConnectFailed (ConnectNotFree _)) -> return ()
          other -> assertBool ("expected ConnectNotFree, got " ++ show other) False
    , testCase "connect rejects a wire that is not a free port" $
        case (buildEither (connect 99 100) :: Res) of
          Left (ConnectFailed (ConnectNotFree _)) -> return ()
          other -> assertBool ("expected ConnectNotFree, got " ++ show other) False
    , testCase "interface rejects a duplicate port" $
        case (buildEither (do [r, _s, _f] <- newNode addSub; interface [r, r]) :: Res) of
          Left (InterfaceDuplicate _) -> return ()
          other -> assertBool ("expected InterfaceDuplicate, got " ++ show other) False
    , testCase "interface rejects a port that is not free" $
        case (buildEither (do [r, s, _f] <- newNode addSub; interface [r, s, 99]) :: Res) of
          Left (InterfaceNotFree _) -> return ()
          other -> assertBool ("expected InterfaceNotFree, got " ++ show other) False
    , testCase "interface rejects omitting a free port" $
        case (buildEither (do [r, s, _f] <- newNode addSub; interface [r, s]) :: Res) of
          Left (InterfaceMissing _) -> return ()
          other -> assertBool ("expected InterfaceMissing, got " ++ show other) False
    , testCase "interface rejects an empty list when free ports remain" $
        case (buildEither (do [_r, _s, _f] <- newNode addSub; interface []) :: Res) of
          Left (InterfaceMissing _) -> return ()
          other -> assertBool ("expected InterfaceMissing, got " ++ show other) False
    ]
