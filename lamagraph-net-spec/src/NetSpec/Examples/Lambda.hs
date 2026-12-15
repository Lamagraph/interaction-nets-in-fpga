{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}

{- |
Module      : NetSpec.Examples.Lambda
Description : Lambda-calculus example nets for both backends

Specification-level examples in the net IR: finished configuration
values, no reduction, no backend runs. These nets are the single
source that will later feed both backends (the software interpreter and
the Clash hardware) through their respective bridges. The module also
holds the spec-level rule bodies of the lambda alphabet, written once
over the "NetSpec.Rule" 'RuleBackend' class and instantiated by each
backend ('betaBody' for now, the rest of the alphabet to follow).

Agent set: @Apply@ (arity 2), @Abstract@ (arity 2), @Erase@ (arity 0),
@Duplicate@ (arity 2) — the full lambda alphabet; this is the shared agent
set for both backends (core's @INet@ instance in "INet.Define" uses it
directly). Port semantics, per the core beta rule (and the compiler's
@lLambdaRule@):

* @Apply(result, arg)@: auxiliary port 0 is the result, auxiliary port
  1 is the argument, and the principal port is the function.
* @Abstract(var, body)@: auxiliary port 0 is the variable, auxiliary
  port 1 is the body, and the principal port is the lambda term.
* @Erase@ is the erasing term (bottom); erasure propagates through
  every connection.
* @Duplicate(copy0, copy1)@ is a fan: the principal port is the source
  wire, the two auxiliary ports are the copies.

The subprograms ('identity', 'applySub') are the building blocks for
composition with the "NetSpec.Build" builder; 'selfApplyIdentity' and
'composedSelfApplyIdentity' demonstrate the intended usage as
wiring-style do-blocks ('newNode' to instantiate a subprogram,
'connect' to merge two wires, 'interface' to declare the open ports).
The builder's 'build' unwraps the error with an explicit message: the
compositions are statically valid, so the failure branch is
unreachable.

Both example modules ("NetSpec.Examples.Peano" and
"NetSpec.Examples.Lambda") export an @Agent@ singleton GADT under the
same fixed name (the name 'declareAgents' generates); import them
qualified when both are in scope.
-}
module NetSpec.Examples.Lambda (
  LambdaLabels (..),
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
  composedSelfApplyIdentity,
  betaBody,
) where

import Clash.Prelude (Vec (Nil, (:>)))
import qualified Clash.Sized.Vector as Vec
import NetSpec.Agents (AgentLabel (..))
import NetSpec.Agents.TH (declareAgentDocs, declareAgents)
import NetSpec.Build (build, connect, interface, newNode)
import NetSpec.Config (Config (..), Term (..))
import NetSpec.Rule (RuleBackend (..))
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
  [fnId] <- newNode identity
  [argId] <- newNode identity
  [res, arg, fn] <- newNode applySub
  connect fn fnId
  connect arg argId
  interface [res]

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

{- | Composition demo: 'identity' glued into 'applySub's function
port — the active net (λx.x)(arg) = res, built with the
"NetSpec.Build" builder. Exposes the result and the argument.
-}
composedSelfApplyIdentity :: Config Agent LambdaLabels
composedSelfApplyIdentity = build $ do
  [fnId] <- newNode identity
  [res, arg, fn] <- newNode applySub
  connect fn fnId
  interface [res, arg]

{- | Beta: @Apply >< Abstract@, hardware-agnostic.

Connects the two connections leaving the applied function's secondary
slots to the two leaving the abstraction's, pairwise; nothing is
created. Written once at the spec level over the 'RuleBackend' class:
each backend instantiates it for its own monad and port type.
-}
betaBody :: forall m. (Monad m, RuleBackend m) => Vec 2 (Port m) -> Vec 2 (Port m) -> m ()
betaBody leftPorts rightPorts = mapPorts (Vec.zip leftPorts rightPorts) (uncurry wire)
