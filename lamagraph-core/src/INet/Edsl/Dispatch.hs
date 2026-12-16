{- |
Module      : INet.Edsl.Dispatch
Description : Template Haskell generator for an EDSL rule table and its @INet@ instance

The rule table of an EDSL agent set is mechanical once the agent declaration
and the rule bodies exist: every entry is a pair of runtime labels, an
allocation count, and a quoted spec-level body, and the @INet@ methods are a
fixed pattern-match over that lookup. This module keeps only the semantic
parts in source: the user writes the rule bodies and one declarative table of
"NetSpec.Rule" 'NetSpec.Rule.RuleDecl' entries; 'declareINet' expands the
list into

* one typed wrapper per entry (@rule0@, @rule1@, …), each
  'ruleFromSecondaries' applied to the quoted body — the explicit signature
  carries the entry's allocation count as the rule's type-level fresh-node
  number;
* @canonicalRule@ — the unordered table, one branch per entry;
* @ruleFor@ — canonical lookup plus the mirrored lookup, so reversed pairs
  need no extra entry;
* the whole @instance INet label nodes edges ports@, with
  @getAddressesAllocationCount@ emitted as a case over the table's allocation
  counts and @makeReduction@ delegating to 'runRule'.

'declareINetDocs' (spliced directly after 'declareINet') attaches haddock
docs to the generated declarations; the generated names are in scope only
from the next splice onward, which is when 'putDoc' can resolve them.

The generated code is the same code that used to be written by hand in
"INet.Define", so it introduces no new runtime constructs for Clash.

== Usage

@
-- the agent set and the table are declared at the spec level ("NetSpec.Lambda")
lambdaRules =
  [ rule "Apply" "Abstract" 0 [|betaBody|]
  , ...
  ]

\$(declareINet
    "LambdaLabels"
    4 2 2
    lambdaRules
)
@

The table is the same 'NetSpec.Rule.RuleDecl' list the software backend
consumes, so the rule set is written once. 'declareINet' takes the runtime
label type name, the three @INet@ ceilings, and the table entries; it fails
the splice on an empty table, an empty label type name, negative ceilings,
an allocation count outside @\[0, nodesNumber\]@, or duplicate unordered
pairs.

Each unordered pair may appear at most once: 'ruleFor' derives the reversed
orientation by mirroring. A missing pair stays a runtime @errorX@, as before.
-}
module INet.Edsl.Dispatch (
  declareINet,
  declareINetDocs,
) where

import Clash.Prelude (errorX)
import Core.Node (LoadedNode (..), Node (..))
import Data.List (nub)
import INet.Edsl (Rule (..), SomeRule (..), mirrorSomeRule, ruleFromSecondaries, runRule)
import INet.Net (INet (..))
import Language.Haskell.TH
import NetSpec.Rule (RuleDecl (..))
import Prelude

-- | The generated wrapper name for table position @i@.
wrapperName :: Int -> Name
wrapperName i = mkName ('r' : 'u' : 'l' : 'e' : show i)

{- | Expand a declarative rule table into typed rule wrappers,
@canonicalRule@, @ruleFor@, and the @INet@ instance for the given label type.

@declareINet labelType nodesNumber edgesNumber portsNumber rules@ takes the
runtime label type name, the three @INet@ ceilings, and the table entries.
It fails the splice on an empty table, an empty label type name, negative
ceilings, an allocation count outside @\[0, nodesNumber\]@, or duplicate
unordered pairs.
-}
declareINet ::
  String ->
  Integer ->
  Integer ->
  Integer ->
  [RuleDecl] ->
  Q [Dec]
declareINet labelTypeName nodesNumber edgesNumber portsNumber ruleDecls = do
  validate
  rules <-
    traverse
      ( \RuleDecl{..} -> do
          body <- rdBody
          pure (rdLeft, rdRight, rdAlloc, body)
      )
      ruleDecls
  pure (wrapperDecls rules ++ canonicalRuleDecl rules ++ ruleForDecl ++ instanceDecl rules)
 where
  validate
    | null labelTypeName = fail "declareINet: empty runtime label type name"
    | null ruleDecls = fail "declareINet: no rule declarations given"
    | nodesNumber < 0 || edgesNumber < 0 || portsNumber < 0 =
        fail "declareINet: node, edge and port ceilings must be non-negative"
    | any badAlloc ruleDecls =
        fail $ "declareINet: an allocation count is outside [0, " ++ show nodesNumber ++ "]"
    | not (null duplicatePairs) =
        fail $ "declareINet: duplicate rule pair(s): " ++ show duplicatePairs
    | otherwise = pure ()

  badAlloc RuleDecl{..} = rdAlloc < 0 || rdAlloc > nodesNumber

  duplicatePairs =
    [ key
    | key <- nub (map pairKey ruleDecls)
    , length (filter (== key) (map pairKey ruleDecls)) > 1
    ]
  pairKey RuleDecl{..} =
    if rdLeft <= rdRight then (rdLeft, rdRight) else (rdRight, rdLeft)

  leftName = mkName "left"
  rightName = mkName "right"
  ruleName = mkName "matchedRule"
  freeAddrsName = mkName "freeAddrs"
  leftNodeName = mkName "leftNode"
  rightNodeName = mkName "rightNode"
  canonicalName = mkName "canonicalRule"
  ruleForName = mkName "ruleFor"

  labelTy = ConT (mkName labelTypeName)
  natTy n = LitT (NumTyLit n)
  someRuleTy =
    foldl
      AppT
      (ConT ''SomeRule)
      [natTy edgesNumber, natTy nodesNumber, natTy portsNumber, labelTy]
  maybeSomeRuleTy = AppT (ConT ''Maybe) someRuleTy
  funTy argument = AppT (AppT ArrowT argument)
  ruleForTy = funTy labelTy (funTy labelTy maybeSomeRuleTy)

  -- \| @Rule alloc edgesNumber nodesNumber portsNumber label@ — the wrapper's
  -- explicit signature; the allocation count is the type-level fresh-node
  -- number 'ruleFromSecondaries' cannot infer from the body.
  wrapperTy alloc =
    foldl
      AppT
      (ConT ''Rule)
      [natTy alloc, natTy edgesNumber, natTy nodesNumber, natTy portsNumber, labelTy]

  wrapperDecls rules =
    concat
      [ [ SigD name (wrapperTy alloc)
        , FunD name [Clause [] (NormalB (AppE (VarE 'ruleFromSecondaries) bodyExp)) []]
        ]
      | (i, (_, _, alloc, bodyExp)) <- zip [0 :: Int ..] rules
      , let name = wrapperName i
      ]

  labelCon name = ConP (mkName (name ++ "Label")) [] []
  canonicalAlt i (left, right, _, _) =
    Match
      (TupP [labelCon left, labelCon right])
      (NormalB (AppE (ConE 'Just) (AppE (ConE 'SomeRule) (VarE (wrapperName i)))))
      []
  noRuleAlt = Match WildP (NormalB (ConE 'Nothing)) []

  canonicalRuleDecl rules =
    [ SigD canonicalName ruleForTy
    , FunD
        canonicalName
        [ Clause
            [VarP leftName, VarP rightName]
            ( NormalB $
                CaseE
                  (TupE [Just (VarE leftName), Just (VarE rightName)])
                  ([canonicalAlt i rule | (i, rule) <- zip [0 :: Int ..] rules] ++ [noRuleAlt])
            )
            []
        ]
    ]

  canonicalCall first = AppE (AppE (VarE canonicalName) first)

  ruleForDecl =
    [ SigD ruleForName ruleForTy
    , FunD
        ruleForName
        [ Clause
            [VarP leftName, VarP rightName]
            ( NormalB $
                CaseE
                  (canonicalCall (VarE leftName) (VarE rightName))
                  [ Match
                      (ConP 'Just [] [VarP ruleName])
                      (NormalB (AppE (ConE 'Just) (VarE ruleName)))
                      []
                  , Match
                      (ConP 'Nothing [] [])
                      ( NormalB $
                          AppE
                            (AppE (VarE 'fmap) (VarE 'mirrorSomeRule))
                            (canonicalCall (VarE rightName) (VarE leftName))
                      )
                      []
                  ]
            )
            []
        ]
    ]

  ruleForCall first = AppE (AppE (VarE ruleForName) first)

  -- \| One case branch per orientation of a table entry; a self-pair
  -- ((Erase, Erase)) contributes a single branch.
  allocationAlt (left, right, alloc, _) =
    let branch = Match (TupP [labelCon left, labelCon right]) (NormalB (LitE (IntegerL alloc))) []
        branchMirrored = Match (TupP [labelCon right, labelCon left]) (NormalB (LitE (IntegerL alloc))) []
     in if left == right
          then [branch]
          else [branch, branchMirrored]
  noAllocationAlt =
    Match WildP (NormalB (AppE (VarE 'errorX) (LitE (StringL "No rule for this pair")))) []

  allocationBody rules =
    CaseE (TupE [Just (VarE leftName), Just (VarE rightName)]) (concatMap allocationAlt rules ++ [noAllocationAlt])

  getAddressesAllocationCountDecl rules =
    FunD
      'getAddressesAllocationCount
      [Clause [VarP leftName, VarP rightName] (NormalB (allocationBody rules)) []]

  nodeLabel expression =
    AppE (VarE '_nodeType) (AppE (VarE '_containedNode) expression)

  makeReductionBody =
    CaseE
      ( ruleForCall
          (nodeLabel (VarE leftNodeName))
          (nodeLabel (VarE rightNodeName))
      )
      [ Match
          (ConP 'Just [] [ConP 'SomeRule [] [VarP ruleName]])
          ( NormalB $
              AppE
                (AppE (AppE (AppE (VarE 'runRule) (VarE freeAddrsName)) (VarE ruleName)) (VarE leftNodeName))
                (VarE rightNodeName)
          )
          []
      , Match
          (ConP 'Nothing [] [])
          (NormalB (AppE (VarE 'errorX) (LitE (StringL "No rule for this pair"))))
          []
      ]

  makeReductionDecl =
    FunD
      'makeReduction
      [ Clause
          [VarP freeAddrsName, VarP leftNodeName, VarP rightNodeName]
          (NormalB makeReductionBody)
          []
      ]

  instanceTy =
    foldl
      AppT
      (ConT ''INet)
      [labelTy, natTy nodesNumber, natTy edgesNumber, natTy portsNumber]
  instanceDecl rules =
    [ InstanceD
        Nothing
        []
        instanceTy
        [getAddressesAllocationCountDecl rules, makeReductionDecl]
    ]

{- | Attach haddock docs to the declarations generated by a 'declareINet'
splice for the given rule table. Splice it directly after the corresponding
'declareINet': the generated names are in scope only from the next splice
onward, which is when 'putDoc' can resolve them.
-}
declareINetDocs :: [RuleDecl] -> Q [Dec]
declareINetDocs ruleDecls = do
  mapM_
    ( \(i, RuleDecl{..}) ->
        putDoc
          (DeclDoc (wrapperName i))
          ( "Generated wrapper for the ("
              ++ rdLeft
              ++ ", "
              ++ rdRight
              ++ ") rule: the table's "
              ++ "spec-level body instantiated for the builder monad; allocates "
              ++ show rdAlloc
              ++ " fresh node(s)."
          )
    )
    (zip [0 :: Int ..] ruleDecls)
  putDoc (DeclDoc (mkName "canonicalRule")) canonicalDoc
  putDoc (DeclDoc (mkName "ruleFor")) ruleForDoc
  pure []
 where
  canonicalDoc =
    "The unordered rule table: one branch per table entry, @Nothing@ for a pair with no rule."
  ruleForDoc =
    "Rule lookup: the canonical-orientation rule, or the mirrored rule for the reversed orientation; @Nothing@ for a pair with no rule."
