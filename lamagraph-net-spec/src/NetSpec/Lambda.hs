{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module      : NetSpec.Lambda
Description : The lambda-calculus agent set and its rule alphabet, spec-level

The shared lambda agent set (@LambdaLabels@: @Apply@, @Abstract@, @Erase@,
@Duplicate@) and the full rule alphabet, written once at the spec level over
the "NetSpec.Rule" 'RuleBackend' class and instantiated by each backend:
core's generated @INet@ instance (through its 'RuleBackend' instance for the
builder monad) and the compiler's software interpreter. The rule table
('lambdaRules') is the single source of truth both backends' dispatch
generators consume.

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

The bodies take the pair's secondary-port vectors at the set's port
ceiling (2): an agent with fewer secondary ports sees its missing slots
as free ports, and wiring a free port is a no-op on that side. The
per-pair allocation counts in 'lambdaRules' are the numbers of fresh
nodes the bodies actually create: beta 0, erase\/erase 0,
erase-vs-arity-2-partner 2 (one eraser per secondary port of the
partner), duplicate-vs-@Apply@\/@Abstract@ 4 (two copies plus one fan
per secondary port).
-}
module NetSpec.Lambda (
  LambdaLabels (..),
  AgentKind (..),
  Agent (..),
  betaBody,
  eraseAnyBody,
  eraseEraseBody,
  eraseAgainst,
  dupAnyBody,
  lambdaRules,
) where

import Clash.Prelude (KnownNat, Vec)
import qualified Clash.Sized.Vector as Vec
import NetSpec.Agents (AgentLabel (..))
import NetSpec.Agents.TH (declareAgentDocs, declareAgents)
import NetSpec.Rule (RuleBackend (..), RuleDecl (..), rule)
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

{- | Beta: @Apply >< Abstract@, hardware-agnostic.

Connects the two connections leaving the applied function's secondary
slots to the two leaving the abstraction's, pairwise; nothing is
created. Written once at the spec level over the 'RuleBackend' class:
each backend instantiates it for its own monad and port type.
-}
betaBody :: forall m. (Monad m, RuleBackend m) => Vec 2 (Port m) -> Vec 2 (Port m) -> m ()
betaBody leftPorts rightPorts = mapPorts (Vec.zip leftPorts rightPorts) (uncurry wire)

{- | Erase: @Erase >< X@, and also the erasure half of @Duplicate >< Erase@.

One fresh @Erase@ per secondary port of @X@: its principal port takes over
the wire the dying @X@ held, so erasure propagates along every connection
instead of leaving dangling ends; a free or void slot yields a fresh eraser
whose principal stays unconnected. The traversal is generic over the partner
arity.
-}
eraseAnyBody ::
  forall m partnerArity.
  (Monad m, RuleBackend m, AgentLabel (Agent 'EraseKind) (AgentSet m), KnownNat partnerArity) =>
  Vec partnerArity (Port m) ->
  m ()
eraseAnyBody ports = mapPorts ports $ \port -> do
  (principal, _) <- fresh Erase
  wire port principal

{- | @Erase >< Erase@: two erasers annihilate. No nodes, no wires, no pool
addresses; both agents have arity 0, so there is nothing to traverse.
-}
eraseEraseBody :: forall m. (Monad m, RuleBackend m) => Vec 2 (Port m) -> Vec 2 (Port m) -> m ()
eraseEraseBody _ _ = pure ()

{- | The ceiling-width table form of the erasure body: @Erase >< X@ for an
arity-2 @X@. The left vector is @Erase@'s (empty, padded) and is ignored.
-}
eraseAgainst ::
  forall m.
  (Monad m, RuleBackend m, AgentLabel (Agent 'EraseKind) (AgentSet m)) =>
  Vec 2 (Port m) ->
  Vec 2 (Port m) ->
  m ()
eraseAgainst _ = eraseAnyBody

{- | Duplicate: @Duplicate >< X@ for @X@ in @{Apply, Abstract}@.

Creates two copies of @X@ (same label, hence same arity) and one @Duplicate@
fan per secondary port of @X@: the fan's principal takes over the connection
from the original slot (a free or void slot leaves it unconnected), and its
two secondary ports reach the matching slots of the two copies. The body is
generic in the copied agent's arity; for this set it takes four pool
addresses: two copies plus two fans.
-}
dupAnyBody ::
  forall m copiedAgentKind.
  ( Monad m
  , RuleBackend m
  , AgentLabel (Agent copiedAgentKind) (AgentSet m)
  , AgentLabel (Agent 'DuplicateKind) (AgentSet m)
  ) =>
  Agent copiedAgentKind ->
  Vec 2 (Port m) ->
  Vec (AgentArityOf (Agent copiedAgentKind)) (Port m) ->
  m ()
dupAnyBody copyAgent branchPorts xPorts = do
  (primA, copyA) <- fresh copyAgent
  (primB, copyB) <- fresh copyAgent
  wire (Vec.head branchPorts) primA
  wire (Vec.head (Vec.tail branchPorts)) primB
  mapPorts (Vec.zip3 xPorts copyA copyB) $ \(xp, ca, cb) -> do
    (primF, fanP) <- fresh Duplicate
    wire xp primF
    wire (Vec.head fanP) ca
    wire (Vec.head (Vec.tail fanP)) cb

{- | The lambda rule table: every unordered pair once, the allocation count
and the spec-level body per entry. The reversed orientation is derived by
each backend's dispatch (mirroring); a pair with no entry is rejected.
-}
lambdaRules :: [RuleDecl]
lambdaRules =
  [ rule "Apply" "Abstract" 0 [|betaBody|]
  , rule "Erase" "Erase" 0 [|eraseEraseBody|]
  , rule "Erase" "Apply" 2 [|eraseAgainst|]
  , rule "Erase" "Abstract" 2 [|eraseAgainst|]
  , rule "Erase" "Duplicate" 2 [|eraseAgainst|]
  , rule "Duplicate" "Apply" 4 [|dupAnyBody Apply|]
  , rule "Duplicate" "Abstract" 4 [|dupAnyBody Abstract|]
  ]
