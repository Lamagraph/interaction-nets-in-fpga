{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

{- | The software backend for the spec-level rule EDSL.

A rule body written once over the "NetSpec.Rule" 'RuleBackend' class runs
here against the abstract machine: 'SoftRuleM' is layered over
'INsMachine', so a body shares the machine's fresh-variable counter and
reduction statistics.

The port type is @Maybe (Term label)@: a port is the term sitting on the
connection, or 'Nothing' for a free or void slot. 'wire' connects two port
ends by appending the direct active pair @(annotateTerm t1, annotateTerm
t2)@ to the new-stack-pairs state — no fresh-variable + @phi@ intermediates
(the encoding the hand-written @lLambdaRule@ used); a 'Nothing' end is a
no-op. 'fresh' creates an agent term whose ports are fresh variables.

'RuleTable' dispatch is static: 'declareRuleTable' expands a "NetSpec.Rule"
rule table into one case branch per entry (plus the mirrored branch, as in
the hardware dispatch), and 'ruleToTable' adapts a legacy 'Rule' function
so the pre-EDSL rule sets keep working unchanged.
-}
module Lamagraph.Compiler.Nets.RuleEdsl (
  SoftRuleState,
  SoftRuleM,
  RuleTable,
  portsVec,
  declareRuleTable,
  ruleToTable,
) where

import Relude hiding (natVal)

import Clash.Prelude (SNat (..), Vec, natVal)
import Clash.Sized.Vector qualified as Vec
import Data.List (nub)
import Data.String.Interpolate (i)
import Language.Haskell.TH
import NetSpec.Agents (AgentLabel (..))
import NetSpec.Rule (RuleBackend (..), RuleDecl (..))

import Lamagraph.Compiler.MonadFresh qualified as MF
import Lamagraph.Compiler.Nets.Types
import Lamagraph.Compiler.Nets.Utils (annotateTerm)

------------------------------
-- The software rule monad --
------------------------------

{- | The result a rule body accumulates: the new stack pairs (I_S) and the
new involution pairs (Phi_S) — the legacy 'Rule' result type.
-}
type SoftRuleState label = ([(AnnTerm label, AnnTerm label)], Map Var Var)

{- | The backend monad for spec-level rule bodies. The underlying layer is
'INsMachine' (@ReaderT INsEnv IO@), so 'MF.fresh' inside a body draws from
the machine's counter.
-}
type SoftRuleM label = StateT (SoftRuleState label) (ReaderT INsEnv IO)

{- | Static dispatch over agent pairs: the left label and its auxiliary
ports, the right label and its auxiliary ports, and the body to run for
the pair — 'Nothing' for a pair with no rule.
-}
type RuleTable label = label -> [Term label] -> label -> [Term label] -> Maybe (SoftRuleM label ())

instance RuleBackend (SoftRuleM label) where
  type Port (SoftRuleM label) = Maybe (Term label)
  type AgentSet (SoftRuleM label) = label

  fresh ::
    forall a.
    (AgentLabel a label) =>
    a ->
    SoftRuleM label (Maybe (Term label), Vec (AgentArityOf a) (Maybe (Term label)))
  fresh sing = do
    let arity = fromIntegral (natVal (SNat @(AgentArityOf a))) :: Int
    vars <- replicateM arity (lift MF.fresh)
    pure (Just (Agent (agentLabel sing) (map Var vars)), Vec.unsafeFromList (map (Just . Var) vars))

  wire (Just t1) (Just t2) = modify $ \(pairs, phi) -> (pairs <> [(annotateTerm t1, annotateTerm t2)], phi)
  wire _ _ = pure ()

  mapPorts vec action = mapM_ action (Vec.toList vec)

{- | Convert the machine's natural-arity auxiliary-port list to the body's
fixed-width port vector: the width is inferred from the body's parameter
type (type-level arity is preserved end to end), a short list is padded
with 'Nothing' (mirrors the hardware's fixed-width secondaries), and a
long list is a malformed net — an explicit error, never a silent
truncation.
-}
portsVec :: forall n label. (KnownNat n) => [Term label] -> Vec n (Maybe (Term label))
portsVec aux
  | length aux > width = error [i|portsVec: #{length aux} auxiliary ports, body width is #{width}|]
  | otherwise = Vec.unsafeFromList (map Just aux ++ replicate (width - length aux) Nothing)
 where
  width = fromIntegral (natVal (SNat @n)) :: Int

---------------------------------
-- Table generation and adapter --
---------------------------------

{- | Expand a "NetSpec.Rule" rule table into a static 'RuleTable' binding
named @bindingName@ over the label type @labelTypeName@: one case branch per
entry (the label constructors are @\<rdLeft\>Label@ / @\<rdRight\>Label@),
the mirrored branch with the port vectors swapped for non-self pairs, and
'Nothing' for a pair with no entry. Fails the splice on an empty table or a
duplicated unordered pair.
-}
declareRuleTable :: String -> String -> [RuleDecl] -> Q [Dec]
declareRuleTable bindingName labelTypeName ruleDecls
  | null ruleDecls = fail "declareRuleTable: the rule table is empty"
  | otherwise = do
      bodies <- traverse rdBody ruleDecls
      let entries = zip ruleDecls bodies
          pairs = map (\RuleDecl{..} -> sort [rdLeft, rdRight]) ruleDecls
      when (length (nub pairs) /= length pairs) $ fail "declareRuleTable: duplicated unordered pair"
      let tableName = mkName bindingName
          lArg = mkName "leftLabel"
          lauxArg = mkName "leftAux"
          rArg = mkName "rightLabel"
          rauxArg = mkName "rightAux"
          portsVecOf arg = AppE (VarE 'portsVec) (VarE arg)
          entryBranches (RuleDecl{..}, bodyExp) =
            let lName = mkName (rdLeft ++ "Label")
                rName = mkName (rdRight ++ "Label")
                canonical =
                  Match
                    (TupP [ConP lName [] [], ConP rName [] []])
                    (NormalB (AppE (ConE 'Just) (AppE (AppE bodyExp (portsVecOf lauxArg)) (portsVecOf rauxArg))))
                    []
                mirrored
                  | rdLeft == rdRight = []
                  | otherwise =
                      [ Match
                          (TupP [ConP rName [] [], ConP lName [] []])
                          (NormalB (AppE (ConE 'Just) (AppE (AppE bodyExp (portsVecOf rauxArg)) (portsVecOf lauxArg))))
                          []
                      ]
             in canonical : mirrored
          branches = concatMap entryBranches entries ++ [Match WildP (NormalB (ConE 'Nothing)) []]
          caseExpr = CaseE (TupE [Just (VarE lArg), Just (VarE rArg)]) branches
      pure
        [ SigD tableName (AppT (ConT ''RuleTable) (ConT (mkName labelTypeName)))
        , FunD
            tableName
            [ Clause
                [VarP lArg, VarP lauxArg, VarP rArg, VarP rauxArg]
                (NormalB caseExpr)
                []
            ]
        ]

{- | Adapt a legacy 'Rule' function to a 'RuleTable': the legacy result
(new stack pairs + new phi pairs) is lifted from the machine layer and
stored as the body's state, so the machine observes exactly the legacy
behavior.
-}
ruleToTable :: Rule label -> RuleTable label
ruleToTable rule l laux r raux = Just $ do
  (pairs, phi) <- lift (rule l laux r raux)
  put (pairs, phi)
