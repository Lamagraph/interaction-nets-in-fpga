{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}

{- |
Module      : NetSpec.Examples.Lambda
Description : Lambda-calculus example nets for both backends

Specification-level examples in the net IR: finished configuration
values, no rules, no reduction, no backend runs. These nets are the single
source that will later feed both backends (the software interpreter and
the Clash hardware) through their respective bridges.

Agent set: @Apply@ (arity 2), @Abstract@ (arity 2), @Erase@ (arity 0),
@Duplicate@ (arity 2) — the full lambda alphabet, matching core's
@AgentSimpleLambda@: the shared set for both backends. Port semantics,
per the core beta rule (and the compiler's @lLambdaRule@):

* @Apply(result, arg)@: auxiliary port 0 is the result, auxiliary port
  1 is the argument, and the principal port is the function.
* @Abstract(var, body)@: auxiliary port 0 is the variable, auxiliary
  port 1 is the body, and the principal port is the lambda term.
* @Erase@ is the erasing term (bottom); erasure propagates through
  every connection.
* @Duplicate(copy0, copy1)@ is a fan: the principal port is the source
  wire, the two auxiliary ports are the copies.

The subprograms ('identity', 'applySub') are the building blocks for
composition with the "NetSpec.Build" builder ('identityP', 'applyP',
and 'applyTo' are the corresponding actions); 'selfApplyIdentity' and
'composedSelfApplyIdentity' demonstrate the intended usage as
do-blocks. The builder's 'build' unwraps the error with an explicit
message: the compositions are statically valid, so the failure branch
is unreachable.

Both example modules ("NetSpec.Examples.Peano" and
"NetSpec.Examples.Lambda") export an @Agent@ singleton GADT under the
same fixed name (the name 'declareAgents' generates); import them
qualified when both are in scope.
-}
module NetSpec.Examples.Lambda (
  LambdaLabels,
  AgentKind (..),
  Agent (..),
  T,
  apply,
  abstract,
  erase,
  duplicate,
  identity,
  selfApplyIdentity,
  erasedApplication,
  selfApply,
  applySub,
  identityP,
  applyP,
  applyTo,
  composedSelfApplyIdentity,
) where

import Clash.Prelude (Vec (Nil, (:>)))
import NetSpec.Agents (AgentLabel (..))
import NetSpec.Agents.TH (declareAgentDocs, declareAgents)
import NetSpec.Build (NetT, build, runSub, single)
import NetSpec.Config (Config (..), Name, Term (..))
import Prelude

$( declareAgents
     "LambdaLabels"
     [ ("Apply", 2)
     , ("Abstract", 2)
     , ("Erase", 0)
     , ("Duplicate", 2)
     ]
 )
$(declareAgentDocs "LambdaLabels")

-- | Terms of the lambda-calculus agent set.
type T = Term Agent LambdaLabels

{- | Application: @Apply(result, arg)@, the principal port being the
function.
-}
apply :: T -> T -> T
apply result arg = TAgent Apply (result :> arg :> Nil)

{- | Abstraction: @Abstract(var, body)@, the principal port being the
lambda term.
-}
abstract :: T -> T -> T
abstract var body = TAgent Abstract (var :> body :> Nil)

-- | The erasing term (bottom).
erase :: T
erase = TAgent Erase Nil

{- | A fan duplicating a wire: @Duplicate(copy0, copy1)@, the principal
port being the source wire.
-}
duplicate :: T -> T -> T
duplicate copy0 copy1 = TAgent Duplicate (copy0 :> copy1 :> Nil)

{- | The subprogram for the identity function λx.x, exposing the result
as port 0: @⟨ r | Abstract(x, x) = r ⟩@.
-}
identity :: Config Agent LambdaLabels
identity = Config [TVar 0] [(abstract (TVar 1) (TVar 1), TVar 0)]

{- | Ported from @lLambdaNet1@ in "Lamagraph.Compiler.Nets.Examples":
(λx.x)(λy.y) = r, built with the "NetSpec.Build" builder: two copies
of 'identity' are glued into the function and argument ports of
'applySub', and the result port is exposed.
-}
selfApplyIdentity :: Config Agent LambdaLabels
selfApplyIdentity = build $ do
  fn <- identityP
  arg <- identityP
  applyTo fn arg

-- | (λx.x) applied to the erasing term: (λx.x)⊥ = ⊥. Closed.
erasedApplication :: Config Agent LambdaLabels
erasedApplication = Config [] [(abstract (TVar 0) (TVar 0), apply erase erase)]

{- | λx.x x, encoded with a 'Duplicate' fan: the variable is used
twice, so it is not linear in the plain encoding. Inert: no top-level
redex. Exposes the result (port 0).
-}
selfApply :: Config Agent LambdaLabels
selfApply =
  Config [TVar 0] [(abstract (duplicate (apply (TVar 1) (TVar 2)) (TVar 2)) (TVar 1), TVar 0)]

{- | The subprogram for an application, exposing port 0 as the result,
port 1 as the argument, and port 2 as the function:
@⟨ res, arg, fn | Apply(res, arg) = fn ⟩@.
-}
applySub :: Config Agent LambdaLabels
applySub = Config [TVar 0, TVar 1, TVar 2] [(apply (TVar 0) (TVar 1), TVar 2)]

-- | 'identity' as a builder action: the result is exposed.
identityP :: NetT Agent LambdaLabels Name
identityP = single (runSub identity [] [])

{- | 'applySub' as a builder action: the function is given (port 2 of
'applySub'), the result and the argument are exposed.
-}
applyP :: Name -> NetT Agent LambdaLabels (Name, Name)
applyP fn = do
  ports <- runSub applySub [2] [fn]
  case ports of
    [res, arg] -> pure (res, arg)
    _ -> error "NetSpec.Examples.Lambda: applyP: expected exactly two ports"

{- | 'applySub' as a builder action: both the function (port 2) and the
argument (port 1) of 'applySub' are given, the result is exposed.
-}
applyTo :: Name -> Name -> NetT Agent LambdaLabels Name
applyTo fn arg = single (runSub applySub [2, 1] [fn, arg])

{- | Composition demo: 'identity' glued into 'applySub's function
port — the active net (λx.x)(arg) = res, built with the
"NetSpec.Build" builder. Exposes the result and the argument.
-}
composedSelfApplyIdentity :: Config Agent LambdaLabels
composedSelfApplyIdentity = build $ do
  fn <- identityP
  applyP fn
