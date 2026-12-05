{-# LANGUAGE PolyKinds #-}

{- |
Module      : NetSpec.Assembler
Description : Subprogram composition for the net IR

A configuration with a non-empty interface is a /subprogram/: its
interface names are open ports. This module provides the primitives
for gluing subprograms together: the port-site vocabulary
('PortKind', 'PortSite'), deterministic fresh-name renaming
('instantiate'), and composition through an explicit name map.

Positional composition (pair the i-th free port with the i-th) is
deliberately not offered: it is ambiguous whenever the two subprograms
expose their ports in different orders or with different arities, and
an explicit map is no longer inconvenient once the ports are known
(see "NetSpec.Validate" 'freeNames').

Name capture is handled by 'instantiate': before gluing, both operands
are renamed to fresh, mutually disjoint names, so a glued wire can never
collide with an internal wire of either operand. All name allocation is
deterministic (fresh names are derived from the maximum name present),
so the whole module is pure.
-}
module NetSpec.Assembler (
  PortKind (..),
  PortSite (..),
  Side (..),
  ComposeError (..),
  instantiate,
) where

import Clash.Prelude (Type)
import Data.List (nub, sort)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import NetSpec.Config (Config (..), Name, SomeAgent (..), Term (..), namesInTerm)
import NetSpec.Validate (ValidationError)
import Prelude

{- | The kind of an agent port: the principal port, or auxiliary port
numbered in auxiliary-port order (0-based).
-}
data PortKind
  = -- | The principal port (the root of an agent term).
    Principal
  | -- | Auxiliary port @k@ (0-based, auxiliary-port order).
    Aux Int
  deriving (Show, Eq)

-- | Where the single body occurrence of a free port is.
data PortSite (f :: k -> Type) (l :: Type)
  = {- | The occurrence is a bare variable at the root of an equation
    side (a wire end with no agent behind it).
    -}
    AtBoundary
  | {- | The occurrence is a port of an agent occurrence: its principal
    port or one of its auxiliary ports.
    -}
    AtAgent (SomeAgent f l) PortKind
  deriving (Show, Eq)

-- | Which side of a composition an error refers to.
data Side
  = -- | The first argument of 'compose'.
    LeftConfig
  | -- | The second argument of 'compose'.
    RightConfig
  deriving (Show, Eq)

-- | A failure of 'compose'.
data ComposeError
  = {- | A mapped name is not a connectable port (a name occurring
    exactly once in the body) of that configuration.
    -}
    UnknownPort Side Name
  | -- | A name is mapped to two different partners on the same side.
    DuplicateBinding Side Name
  | -- | The glued configuration failed structural validation.
    InvalidGluedResult [ValidationError]
  deriving (Show, Eq)

{- | Rename every name of a configuration to a fresh one, returning the
renamed configuration and the old-to-new name map.

Fresh names are allocated deterministically: if the configuration's
names are @n₁ < … < nₖ@ and @m@ is the largest (0 for a configuration
with no names), then @nᵢ@ is mapped to @m + i@. The assignment is
order-preserving, and the fresh names never collide with the old ones.

Renaming both operands of a composition to fresh names makes their name
spaces disjoint, which is what keeps gluing from capturing internal
wires (see 'compose').
-}
instantiate :: Config f l -> (Config f l, Map Name Name)
instantiate cfg = (renameConfig subst cfg, renameMap)
 where
  allNames = nub (sort (concatMap namesInTerm (allTerms cfg)))
  m = case allNames of
    [] -> 0
    ns -> maximum ns
  renameMap = Map.fromList [(n, m + i) | (i, n) <- zip [1 ..] allNames]
  subst n = fromMaybe n (Map.lookup n renameMap)
  allTerms Config{..} = cInterface ++ [t | (s, u) <- cEquations, t <- [s, u]]

renameTerm :: (Name -> Name) -> Term f l -> Term f l
renameTerm f (TVar n) = TVar (f n)
renameTerm f (TAgent a ts) = TAgent a (fmap (renameTerm f) ts)

renameConfig :: (Name -> Name) -> Config f l -> Config f l
renameConfig f Config{..} =
  Config
    { cInterface = fmap (renameTerm f) cInterface
    , cEquations = [(renameTerm f s, renameTerm f u) | (s, u) <- cEquations]
    }
