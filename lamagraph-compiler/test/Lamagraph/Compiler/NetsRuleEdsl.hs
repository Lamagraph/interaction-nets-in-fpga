{- | Tests for the software rule table ('Lamagraph.Compiler.Nets.LambdaRules').

The anchor: @selfApplyIdentity@ (spec) = @initialIdApplyToIdNode@ (hardware)
= @lLambdaNet1@ (software) — the same net in three encodings. Here the
@lLambdaNet1@ shape is reduced both by the legacy hand-written rule (via the
'ruleToTable' adapter) and by the generated software table; both must reach
the same normal form.
-}
module Lamagraph.Compiler.NetsRuleEdsl (netsRuleEdslTests) where

import Relude

import Data.List (nub)
import Data.Map.Strict qualified as Map
import UnliftIO.Exception (try)

import Lamagraph.Compiler.Nets.Examples (LLambda (..), lLambdaNet1, lLambdaRule)
import Lamagraph.Compiler.Nets.LambdaRules (lambdaRuleTable)
import Lamagraph.Compiler.Nets.Processing (configurationToNet, netToConfiguration, update)
import Lamagraph.Compiler.Nets.Reduction (reduce)
import Lamagraph.Compiler.Nets.RuleEdsl (ruleToTable)
import Lamagraph.Compiler.Nets.Types
import NetSpec.Lambda (LambdaLabels (..))
import Test.Tasty
import Test.Tasty.HUnit

netsRuleEdslTests :: TestTree
netsRuleEdslTests =
  testGroup
    "NetsRuleEdsl"
    [ testCase "the soft table matches the legacy rule on the lLambdaNet1 shape" $ do
        (legacyNet, _) <-
          runINsMachine $ netToConfiguration lLambdaNet1 >>= reduce (ruleToTable lLambdaRule) >>= update >>= configurationToNet
        (softNet, _) <-
          runINsMachine $ netToConfiguration lambdaNet1 >>= reduce lambdaRuleTable >>= update >>= configurationToNet
        let legacy = normalizeVars (llambdaNetToLambda legacyNet)
            soft = normalizeVars softNet
        terms legacy @?= terms soft
        equations legacy @?= equations soft
    , testCase "the lLambdaNet1 shape reduces to (\\x. x)" $ do
        (softNet, _) <-
          runINsMachine $ netToConfiguration lambdaNet1 >>= reduce lambdaRuleTable >>= update >>= configurationToNet
        let soft = normalizeVars softNet
            expected = normalizeVars (Net{terms = [Agent AbstractLabel [Var 3, Var 3]], equations = []})
        terms soft @?= terms expected
        equations soft @?= equations expected
    , testCase "erasedApplication reduces to the empty net" $ do
        (net, _) <-
          runINsMachine $ netToConfiguration erasedApplicationNet >>= reduce lambdaRuleTable >>= update >>= configurationToNet
        terms net @?= ([] :: [Term LambdaLabels])
        equations net @?= ([] :: [(Term LambdaLabels, Term LambdaLabels)])
    , testCase "selfApply is inert and stabilizes" $ do
        (conf, _) <- runINsMachine $ netToConfiguration selfApplyNet >>= reduce lambdaRuleTable
        heap conf
          @?= Map.singleton
            3
            ( AnnTerm
                [Just 1, Just 2, Just 5, Just 4, Nothing]
                (Agent AbstractLabel [Agent DuplicateLabel [Agent ApplyLabel [Var 1, Var 2], Var 5], Var 4])
            )
        phi conf @?= Map.fromList [(0, 3), (3, 0), (1, 4), (4, 1), (2, 5), (5, 2)]
        iface conf @?= [AnnTerm [] (Var 0)]
        stack conf @?= Nothing :| []
        cycles conf @?= Map.empty
        threadState conf @?= Delist
    , testCase "a pair without a rule throws CannotApplyAnyRuleException" $ do
        let net = Net{terms = [], equations = [(Agent ApplyLabel [Var 0, Var 1], Agent ApplyLabel [Var 0, Var 1])]}
        threw <-
          try (runINsMachine $ netToConfiguration net >>= reduce lambdaRuleTable) ::
            IO (Either (INsException LambdaLabels) (Configuration LambdaLabels, INsMachineStats))
        case threw of
          Left (CannotApplyAnyRuleException _) -> pure ()
          Left other -> assertFailure ("unexpected exception: " ++ show other)
          Right _ -> assertFailure "expected CannotApplyAnyRuleException"
    ]

-- The @lLambdaNet1@ shape in the spec label set: (λx.x)(λy.y) = r.
lambdaNet1 :: Net LambdaLabels
lambdaNet1 =
  Net
    { terms = [Var 1]
    , equations = [(Agent AbstractLabel [Var 2, Var 2], Agent ApplyLabel [Var 1, Agent AbstractLabel [Var 3, Var 3]])]
    }

-- @(λx.x)⊥@, closed: the abstraction applied to the erasing term.
erasedApplicationNet :: Net LambdaLabels
erasedApplicationNet =
  Net
    { terms = []
    , equations = [(Agent AbstractLabel [Var 0, Var 0], Agent ApplyLabel [Agent EraseLabel [], Agent EraseLabel []])]
    }

-- @λx.x x@ with a 'Duplicate' fan: inert (no top-level redex), exposes the
-- result.
selfApplyNet :: Net LambdaLabels
selfApplyNet =
  Net
    { terms = [Var 0]
    , equations = [(Agent AbstractLabel [Agent DuplicateLabel [Agent ApplyLabel [Var 1, Var 2], Var 2], Var 1], Var 0)]
    }

-- Map the legacy 2-agent labels to the spec 4-agent labels.
llambdaToLambda :: Term LLambda -> Term LambdaLabels
llambdaToLambda = \case
  Var v -> Var v
  Agent App aux -> Agent ApplyLabel (map llambdaToLambda aux)
  Agent Abs aux -> Agent AbstractLabel (map llambdaToLambda aux)

llambdaNetToLambda :: Net LLambda -> Net LambdaLabels
llambdaNetToLambda Net{terms, equations} = Net{terms = map llambdaToLambda terms, equations = map (bimap llambdaToLambda llambdaToLambda) equations}

-- Rename variables canonically (order of first appearance) so nets that
-- differ only in the fresh-variable numbering compare equal.
normalizeVars :: Net label -> Net label
normalizeVars Net{terms, equations} =
  let vars = nub (concatMap varsOf terms ++ concatMap (varsOf . fst) equations ++ concatMap (varsOf . snd) equations)
      subst = Map.fromList (zip vars [0 ..])
      rename = \case
        Var v -> Var (subst Map.! v)
        Agent l aux -> Agent l (map rename aux)
   in Net{terms = map rename terms, equations = map (bimap rename rename) equations}

varsOf :: Term label -> [Var]
varsOf = \case
  Var v -> [v]
  Agent _ aux -> concatMap varsOf aux
