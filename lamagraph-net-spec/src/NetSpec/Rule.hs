{- |
Module      : NetSpec.Rule
Description : Hardware-agnostic rule EDSL: the 'RuleBackend' class

A reduction rule is a graph rewrite: the two agents of an active pair are
consumed and replaced by fresh agents and wires. The semantics of a rule do
not depend on the backend that executes it — the software interpreter and the
Clash reducer both run the same rule body. This module is the shared layer:
the 'RuleBackend' class a rule body is polymorphic over.

A rule body is a monadic action that names the fresh agents it creates
('fresh') and the wires it adds ('wire'); 'mapPorts' threads the action over
a fixed-size vector of ports. The backend decides what a port is ('Port')
and how the actions are executed; the body only passes ports around — it
never inspects them.

Rule bodies keep their natural type-level arity types: 'fresh' returns a
secondary-port vector sized by the type-level arity of the agent singleton,
and a body that traverses its partner's ports is polymorphic in that arity.
There is deliberately no uniform body type and no fixed maximum-arity
padding at the body level.

The principal port of a fresh agent is returned as a 'Port' (not a
backend-specific address): the backend wraps its allocation handle into a
port.
-}
module NetSpec.Rule (
  RuleBackend (..),
  RuleDecl (..),
  rule,
) where

import Clash.Prelude (KnownNat, Type, Vec)
import Language.Haskell.TH (Exp, Q)
import NetSpec.Agents (AgentLabel (AgentArityOf))
import Prelude

{- | A backend that executes rule bodies.

A rule body is an action polymorphic in this class; it receives the pair's
secondary ports as arguments (the backend's runner injects them), creates
fresh agents with 'fresh', and connects port ends with 'wire':

@
betaBody :: forall m. (Monad m, RuleBackend m) =>
  Vec 2 (Port m) -> Vec 2 (Port m) -> m ()
betaBody l r = wire (l !! 0) (r !! 0) >> wire (l !! 1) (r !! 1)
@

The @Monad m@ superclass is what lets bodies use do-notation; the backend
monad itself is an implementation detail the body never names.
-}
class (Monad m) => RuleBackend m where
  {- | The backend's port type. Opaque to the body: a body only passes
    ports around ('wire', 'mapPorts'), never inspects them.
  -}
  type Port m :: Type

  {- | The agent set the backend executes: the label type of the
    'AgentLabel' instances its 'fresh' resolves against. A backend monad
    is always parameterized by one agent set, so the set is a property of
    the monad, not of the call.
  -}
  type AgentSet m :: Type

  {- | Create a fresh agent of the given kind. Returns the principal port
    and the secondary ports in auxiliary-port order, the vector sized by the
    type-level arity of the agent singleton.
  -}
  fresh :: (AgentLabel a (AgentSet m)) => a -> m (Port m, Vec (AgentArityOf a) (Port m))

  {- | Connect two port ends. A port the backend regards as free (no end to
    connect) is a no-op on that side; each backend documents its own
    convention.
  -}
  wire :: Port m -> Port m -> m ()

  {- | Run an action for every element of a fixed-size vector, threading
    the backend state left to right. The element type is unconstrained:
    bodies zip tuples of ports (e.g. via 'Clash.Sized.Vector.zip3') and
    traverse them in one pass.
  -}
  mapPorts :: forall n a. (KnownNat n) => Vec n a -> (a -> m ()) -> m ()

{- | One rule-table entry: the left and right runtime label names (without
the @Label@ suffix), the number of fresh nodes the rule creates, and the
quoted spec-level body.

The table is the single source of truth for the rule set: the hardware
generator (`INet.Edsl.Dispatch.declareINet`, spliced where the @INet@
instance lives) and the software dispatch (the compiler rule table) expand
the same list, so each rule is written once. @rdAlloc@ is the value the
backend allocation-count lookup must return for the pair — the number of
addresses the body actually takes from the pool.
-}
data RuleDecl = RuleDecl
  { rdLeft :: String
  , rdRight :: String
  , rdAlloc :: Integer
  , rdBody :: Q Exp
  }

-- | Smart constructor for a @RuleDecl@.
rule :: String -> String -> Integer -> Q Exp -> RuleDecl
rule = RuleDecl
