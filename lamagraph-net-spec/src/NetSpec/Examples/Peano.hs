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
composition with "NetSpec.Assembler" 'compose'; 'two' demonstrates the
intended usage (encoding 1 once and gluing two copies into an
addition). The composition demos unwrap the 'compose' result with an
explicit error: the compositions are statically valid, so the failure
branch is unreachable.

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
  plusOne,
  onePlusZero,
  runningExample,
  two,
) where

import Clash.Prelude (Vec (Nil, (:>)))
import NetSpec.Agents (AgentLabel (..))
import NetSpec.Agents.TH (declareAgentDocs, declareAgents)
import NetSpec.Assembler (PortKind (Aux), PortSite (AtAgent), compose, freePorts)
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

{- | 2 = 1 + 1, built by composing two 'oneSub's into 'addSub': the
first copy is glued to the first-summand port (2), the second to the
remaining second-summand port, and the result port is exposed.
-}
two :: Config Agent PeanoLabels
two =
  case compose [(0, 2)] oneSub addSub of
    Left e -> error ("NetSpec.Examples.Peano: two: " ++ show e)
    Right m1 ->
      let secondPort = portAt (Aux 1) (freePorts m1)
       in case compose [(0, secondPort)] oneSub m1 of
            Left e -> error ("NetSpec.Examples.Peano: two: " ++ show e)
            Right m2 -> m2

{- | The unique port of the given kind; the demos apply it to
configurations with exactly one such port.
-}
portAt :: PortKind -> [(Name, PortSite Agent PeanoLabels)] -> Name
portAt k ps =
  case [n | (n, AtAgent _ k') <- ps, k' == k] of
    [n] -> n
    _ -> error ("NetSpec.Examples.Peano: portAt: expected exactly one port of kind " ++ show k)
