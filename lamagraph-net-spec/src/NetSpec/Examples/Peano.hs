{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}

{- |
Module      : NetSpec.Examples.Peano
Description : Peano-arithmetic example nets for both backends

Specification-level examples in the net IR: finished configuration
values, no rules, no reduction, no backend runs. These nets are the single
source that will later feed both backends (the software interpreter and
the Clash hardware) through their respective bridges.

Agent set: @Zero@ (arity 0), @Succ@ (arity 1), @Add@ (arity 2),
matching the compiler's @Peano@ set. Port semantics, per
Fernández–Mackie Ex. 2 (and the compiler's @peanoRule@):

* @Succ(x)@ is @x + 1@; @Zero@ is @0@.
* @Add(result, second)@: auxiliary port 0 is the result, auxiliary
  port 1 is the second summand, and the principal port is the first
  summand — an equation @Add(r, s) = t@ reads as @t + s = r@.

The subprograms ('oneSub', 'zeroSub', 'addSub') are the building
blocks for composition with the "NetSpec.Build" builder; 'plusOne',
'two', and 'runningExample' demonstrate the intended usage as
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
module NetSpec.Examples.Peano (
  PeanoLabels,
  AgentKind (..),
  Agent (..),
  T,
  zero,
  succ,
  add,
  one,
  oneSub,
  zeroSub,
  addSub,
  plusOne,
  onePlusZero,
  runningExample,
  two,
) where

import Clash.Prelude (Vec (Nil, (:>)))
import NetSpec.Agents (AgentLabel (..))
import NetSpec.Agents.TH (declareAgentDocs, declareAgents)
import NetSpec.Build (build, connect, interface, newNode)
import NetSpec.Config (Config (..), Term (..))

-- Hide Prelude.succ: GHC reports the local 'succ' and Prelude.succ as
-- ambiguous (a local definition does not shadow the import).
import Prelude hiding (succ)

$( declareAgents
     "PeanoLabels"
     [ ("Zero", 0)
     , ("Succ", 1)
     , ("Add", 2)
     ]
 )
$(declareAgentDocs "PeanoLabels")

-- | Terms of the Peano agent set.
type T = Term Agent PeanoLabels

-- | 0.
zero :: T
zero = TAgent Zero Nil

-- | @x + 1@.
succ :: T -> T
succ t = TAgent Succ (t :> Nil)

{- | Addition: @Add(result, second)@, the principal port being the
first summand.
-}
add :: T -> T -> T
add x y = TAgent Add (x :> y :> Nil)

-- | 1.
one :: T
one = succ zero

{- | The subprogram computing 1, exposing the result as port 0:
@⟨ r | Succ(Zero) = r ⟩@.
-}
oneSub :: Config Agent PeanoLabels
oneSub = Config [TVar 0] [(one, TVar 0)]

{- | The subprogram computing 0, exposing the result as port 0:
@⟨ r | Zero = r ⟩@.
-}
zeroSub :: Config Agent PeanoLabels
zeroSub = Config [TVar 0] [(zero, TVar 0)]

{- | The subprogram computing an addition, exposing port 0 as the
result, port 1 as the second summand, and port 2 as the first summand:
@⟨ res, sec, fst | Add(res, sec) = fst ⟩@.
-}
addSub :: Config Agent PeanoLabels
addSub = Config [TVar 0, TVar 1, TVar 2] [(add (TVar 0) (TVar 1), TVar 2)]

{- | @1 + x = y@, built by composing 'oneSub' and 'addSub': the constant
1 is wired into the first-summand port of the addition, leaving the
result and the second summand open. The same net as @peanoNet1@ in
"Lamagraph.Compiler.Nets.Examples".
-}
plusOne :: Config Agent PeanoLabels
plusOne = build $ do
  [res, second, first] <- newNode addSub
  [o] <- newNode oneSub
  connect first o
  interface [res, second]

{- | Ported from @peanoNet2@ in "Lamagraph.Compiler.Nets.Examples":
@1 + x = 0@, exposing the second summand (port 1).
-}
onePlusZero :: Config Agent PeanoLabels
onePlusZero = Config [TVar 1] [(one, add zero (TVar 1))]

{- | The running example of the design doc (§2.5),
@(1+1) + (1+0)@, built with the "NetSpec.Build" builder: the two inner
additions (1+1 and 1+0) are glued into the two summand ports of the
outer addition, so the net computes @r = 3@. Exposes the result.
-}
runningExample :: Config Agent PeanoLabels
runningExample = build $ do
  [a1] <- newNode oneSub
  [a2] <- newNode oneSub
  [b1] <- newNode oneSub
  [b2] <- newNode zeroSub
  [a, aSecond, aFirst] <- newNode addSub
  connect aFirst a1
  connect aSecond a2
  [b, bSecond, bFirst] <- newNode addSub
  connect bFirst b1
  connect bSecond b2
  [r, rSecond, rFirst] <- newNode addSub
  connect rFirst a
  connect rSecond b
  interface [r]

{- | 2 = 1 + 1, built with the "NetSpec.Build" builder: two copies of
'oneSub' are glued into the two summand ports of 'addSub', and the
result port is exposed.
-}
two :: Config Agent PeanoLabels
two = build $ do
  [a] <- newNode oneSub
  [b] <- newNode oneSub
  [res, second, first] <- newNode addSub
  connect first a
  connect second b
  interface [res]
