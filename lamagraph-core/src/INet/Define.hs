{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# OPTIONS_GHC -Wno-orphans #-}

{- |
Module      : INet.Define
Description : Worked example: the lambda-calculus rule table wired into the @INet@ instance

This module is the example for "INet.Edsl": it wires the spec-level rule
table of the lambda alphabet ("NetSpec.Lambda" 'lambdaRules') into the
@INet LambdaLabels 4 2 2@ instance. That instance is what @topEntity@
synthesizes; design, limits, and the relation to the hand-written reference
set: @docs/edsl.md@.

The agent set and the rule bodies are declared once at the spec level in
"NetSpec.Lambda" (@LambdaLabels@, the singletons @Apply@, @Abstract@,
@Erase@, @Duplicate@, the bodies, and the table) and imported here — the
same declaration serves both backends. Do not confuse it with the
three-constructor @AgentSimpleLambda@ (@Apply@, @Abstract@, @Erase@) of
"Core.Concrete.ReduceRulesLambda", the hand-written two-address reference
instance kept for processor-level tests; the two are unrelated and there is
no conversion between them.

== Why this agent set

@Apply@ and @Abstract@ are the arity-2 agents of the lambda encoding: their
principal ports form the active pair, and their two secondary ports carry the
argument and the body. @Erase@ has arity 0 and acts only through its principal
port. @Duplicate@ is an ordinary declared arity-2 agent, not built-in
machinery: its rules use the same primitives as every other rule, and it is
what makes sharing explicit.

== Why the instance ceilings are @4 2 2@

The class order is @INet agentType nodesNumber edgesNumber portsNumber@.

* /4 nodes/ — @dupAnyBody@ creates two copies plus one fan per secondary port
  of the copied agent; the widest copied agent has two secondary ports, so
  @2 + 2 = 4@. Every other rule creates at most two nodes.
* /2 edges/ — an @Edge@ is produced only by an external-to-external wire or a
  free-to-external wire (the latter stays dangling); only beta does that, at
  most twice; erase and duplicate write into fresh-node accumulators and emit
  no edges.
* /2 ports/ — the maximum secondary arity of the set (@Apply@, @Abstract@,
  @Duplicate@); @Erase@ pads both slots with @Nothing@.

The per-pair allocation counts live in the table entries
("NetSpec.Lambda" 'lambdaRules'): beta 0, erase\/erase 0,
erase-vs-non-erase 2 (one eraser per secondary port of the other agent),
duplicate-vs-@Apply@\/@Abstract@ 4. Each count is the number of addresses the
corresponding body actually takes from the pool; the generator emits it as a
literal in @getAddressesAllocationCount@ and as the wrapper's
@freshNodesNumber@ type parameter.

== Why the rules look the way they do

* /Beta/ connects the two wires leaving the applied function's secondary slots
  to the two leaving the abstraction's, pairwise. The body only zips the port
  vectors, so the mirrored orientation is the same body with the arguments
  swapped; nothing is allocated.
* /Erase/ must not leave the surviving agent's wires dangling: for each of its
  secondary slots the body raises a fresh @Erase@ whose principal port takes
  over the connection when the slot is connected; an unconnected slot yields an
  unconnected eraser. @Erase >< Erase@ has nothing to preserve and annihilates.
  The traversal is generic over the partner arity and uses
  `NetSpec.Rule.mapPorts`, which threads the builder state through
  'Vec.mapAccumL', so it stays synthesizable
  (no lists, no monadic folds).
* /Duplicate/ copies the other agent twice and, for every secondary slot, adds
  a @Duplicate@ fan: the fan's principal takes over the slot's connection when
  there is one (otherwise it stays unconnected), and its two secondary ports
  reach the matching slots of the copies. The copied label is the
  non-@Duplicate@ half of the pair, so one body serves both orientations.
  Copies and fans are wired entirely through accumulators, hence no external
  edges.
* @Duplicate >< Duplicate@ has no rule on purpose — duplicating a duplicator
  needs a different theory — and dispatch rejects it with @errorX@ before any
  allocation. Every pair containing @Erase@ is an erasure: the table lists the
  canonical @Erase >< X@ orientation, and @Duplicate >< Erase@ resolves to it
  through the mirrored lookup in @ruleFor@ (its padding slots yield dangling
  erasers, as the unit tests pin) rather than copying an eraser.

__Why the instance is generated.__ The rule bodies and the table live at the
spec level ("NetSpec.Lambda"); `INet.Edsl.Dispatch.declareINet` expands the
table into the typed rule wrappers, @canonicalRule@, @ruleFor@, and the
@INet@ instance, so no dispatch arm or allocation-count method is written by
hand.

== Pinned by tests

The exact output shapes are fixed by the unit tests under
@tests/Tests/Core/Unit/EdslRulesUnit/@, and the shared rules are compared
against the hand-written set by the property suite. For example, the Apply/Erase
fixture with pool @{6,5}@ reduces to two fresh erasers: @Erase@ at 6 wired to
@2.Id1@ and @Erase@ at 5 wired to @2.Id0@, with no edges (@Erase.hs@).
-}
module INet.Define where

import INet.Edsl.Dispatch (declareINet, declareINetDocs)
import INet.Edsl.Instance ()
import NetSpec.Lambda (LambdaLabels (..), lambdaRules)

$( declareINet
     "LambdaLabels"
     4
     2
     2
     lambdaRules
 )
$(declareINetDocs lambdaRules)
