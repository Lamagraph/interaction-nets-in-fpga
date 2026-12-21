{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeApplications #-}

{- | Unit tests: the dispatch generator in "INet.Edsl.Dispatch".

The lambda set in "INet.Define" proves the generator on the real rule set. This
module declares a different two-agent set and a two-entry table (one entry
with a nonzero allocation count), then checks that the generated @ruleFor@
handles the canonical orientation, the mirrored orientation, and the missing
pair, and that the generated @INet@ instance emits the allocation counts from
the table.
-}
module Tests.Core.Unit.EdslDispatch (
  edslDispatchTests,
) where

import Clash.Prelude (Vec)
import INet.Edsl (AgentLabel (..), SomeRule (..))
import INet.Edsl.Agents (declareAgents)
import INet.Edsl.Dispatch (declareINet)
import INet.Edsl.Instance ()
import INet.Net (INet (..))
import NetSpec.Rule (RuleBackend (Port), rule)
import Test.Tasty
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Prelude

$( declareAgents
     "DispatchLabel"
     [ ("Copy", 1)
     , ("Drop", 0)
     ]
 )

-- | A minimal rule body: dispatch and allocation only, no net semantics.
copyDropBody :: forall m. (Monad m, RuleBackend m) => Vec 1 (Port m) -> Vec 1 (Port m) -> m ()
copyDropBody _ _ = pure ()

{- | A second body with a nonzero allocation count, to pin the literal
emission in @getAddressesAllocationCount@.
-}
copyCopyBody :: forall m. (Monad m, RuleBackend m) => Vec 1 (Port m) -> Vec 1 (Port m) -> m ()
copyCopyBody _ _ = pure ()

$( declareINet
     "DispatchLabel"
     1
     1
     1
     [ rule "Copy" "Drop" 0 [|copyDropBody|]
     , rule "Copy" "Copy" 1 [|copyCopyBody|]
     ]
 )

assertHit :: Maybe (SomeRule 1 1 1 DispatchLabel) -> IO ()
assertHit = \case
  Just (SomeRule _) -> pure ()
  Nothing -> assertFailure "expected a rule"

assertMiss :: Maybe (SomeRule 1 1 1 DispatchLabel) -> IO ()
assertMiss = \case
  Nothing -> pure ()
  Just _ -> assertFailure "expected no rule"

edslDispatchTests :: TestTree
edslDispatchTests =
  testGroup
    "rule-table generator (INet.Edsl.Dispatch)"
    [ testCase "singletons map to the generated runtime labels" $ do
        agentLabel Copy @?= CopyLabel
        agentLabel Drop @?= DropLabel
    , testCase "canonical orientation hits" $
        assertHit (ruleFor CopyLabel DropLabel)
    , testCase "mirrored orientation hits" $
        assertHit (ruleFor DropLabel CopyLabel)
    , testCase "self-pair orientation hits" $
        assertHit (ruleFor CopyLabel CopyLabel)
    , testCase "missing pair has no rule" $
        assertMiss (ruleFor DropLabel DropLabel)
    , testCase "allocation counts come from the table" $ do
        getAddressesAllocationCount @DispatchLabel @1 @1 @1 CopyLabel DropLabel @?= 0
        getAddressesAllocationCount @DispatchLabel @1 @1 @1 DropLabel CopyLabel @?= 0
        getAddressesAllocationCount @DispatchLabel @1 @1 @1 CopyLabel CopyLabel @?= 1
    ]
