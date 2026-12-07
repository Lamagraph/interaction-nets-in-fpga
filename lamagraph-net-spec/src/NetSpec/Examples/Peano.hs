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

The subprograms ('oneSub', 'addSub') are the building blocks for
composition with the "NetSpec.Build" builder ('oneP' and 'addP' are
the corresponding actions); 'two' demonstrates the intended usage
(encoding 1 twice and gluing the two copies into an addition) as a
do-block. The builder's 'build' unwraps the error with an explicit
message: the compositions are statically valid, so the failure branch
is unreachable.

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
  addSub,
  oneP,
  addP,
  plusOne,
  onePlusZero,
  runningExample,
  two,
) where

import Clash.Prelude (Vec (Nil, (:>)))
import NetSpec.Agents (AgentLabel (..))
import NetSpec.Agents.TH (declareAgentDocs, declareAgents)
import NetSpec.Build (NetT, build, runSub, single)
import NetSpec.Config (Config (..), Name, Term (..))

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

{- | The subprogram computing an addition, exposing port 0 as the
result, port 1 as the second summand, and port 2 as the first summand:
@⟨ res, sec, fst | Add(res, sec) = fst ⟩@.
-}
addSub :: Config Agent PeanoLabels
addSub = Config [TVar 0, TVar 1, TVar 2] [(add (TVar 0) (TVar 1), TVar 2)]

-- | 'oneSub' as a builder action: the result is exposed.
oneP :: NetT Agent PeanoLabels Name
oneP = single (runSub oneSub [] [])

{- | 'addSub' as a builder action: both summands are given (ports 2
and 1 of 'addSub'), the result is exposed.
-}
addP :: Name -> Name -> NetT Agent PeanoLabels Name
addP first second = single (runSub addSub [2, 1] [first, second])

{- | Ported from @peanoNet1@ in "Lamagraph.Compiler.Nets.Examples":
@1 + x = y@, exposing the result (port 1) and the second summand
(port 2).
-}
plusOne :: Config Agent PeanoLabels
plusOne = Config [TVar 1, TVar 2] [(one, add (TVar 1) (TVar 2))]

{- | Ported from @peanoNet2@ in "Lamagraph.Compiler.Nets.Examples":
@1 + x = 0@, exposing the second summand (port 1).
-}
onePlusZero :: Config Agent PeanoLabels
onePlusZero = Config [TVar 1] [(one, add zero (TVar 1))]

{- | The running example of the design doc (§2.5),
@(1+1) + (1+0)@: the outer addition's result is the inner addition's
first summand, so the net computes @r = 3@. Exposes the result
(port 0).
-}
runningExample :: Config Agent PeanoLabels
runningExample =
  Config
    [TVar 0]
    [ (add (add (TVar 0) (TVar 1)) one, one)
    , (add (TVar 1) zero, one)
    ]

{- | 2 = 1 + 1, built with the "NetSpec.Build" builder: two copies of
'oneSub' are glued into the two summand ports of 'addSub', and the
result port is exposed.
-}
two :: Config Agent PeanoLabels
two = build $ do
  a <- oneP
  b <- oneP
  addP a b
