{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module      : Core.Concrete.FromConfig
Description : Compile an assembled net spec into the initial hardware state

The loader that "Core.Concrete.Initial" awaits: a pure function that compiles
an assembled "NetSpec.Config" into the initial RAM state — the node vector
plus the "MemoryManager.MemoryManager" (busy map and active-pairs map) that
"Core.Core.logicBroad" consumes.

Address allocation is deterministic: agent occurrences are numbered in
equation order, term preorder (an agent first, then its children left to
right). Port wiring follows the symmetric convention of "Core.Node": a
connection between A's port p and B's port q is stored on A as
'Connected' (Port addrB q) and on B as 'Connected' (Port addrA p), so a
loaded net passes 'netSymmetryErrors' by construction. Free (interface)
ports are 'NotConnected'; the head of each principal-principal pair (the
address marked in the active-pairs map) is the lower address.

A shared subterm is not shared in the net: every agent occurrence is a
distinct node, so the same term reused in several equations loads as
several identically wired nodes. The 'PortWiredTwice' check is defensive —
a well-formed term wires each port site at most once by construction.

Host-side only: this module is never elaborated into hardware. Its result is
evaluated at GHC compile time by the splices in "Core.Concrete.TopState"
and spliced into @topEntity@ as literals — the Clash elaborator sees
constants, not the loader's computation.
-}
module Core.Concrete.FromConfig (
  LoadError (..),
  loadConfig,
) where

import Clash.Prelude (KnownNat, Nat, SNat (..), Vec, def, imap, natVal, toList)
import qualified Clash.Prelude as C (replicate)
import Core.MemoryManager.MemoryManager (MemoryManager (MemoryManager))
import Core.Node
import Data.List (foldl', nub)
import Data.Maybe (listToMaybe)
import Data.Proxy (Proxy (..))
import NetSpec.Agents (AgentLabel (..))
import NetSpec.Config (Config (..), Name, Term (..))
import NetSpec.Validate (ValidationError, validate)
import Prelude

-- | Why a configuration cannot be loaded.
data LoadError (portsNumber :: Nat)
  = -- | The configuration fails the wire-discipline validation.
    InvalidConfig [ValidationError]
  | -- | More agent occurrences than cells (the count).
    TooManyNodes Int
  | -- | An agent whose secondary arity exceeds the port ceiling (the occurrence index).
    ArityTooLarge Int
  | -- | A port site wired twice (the occurrence index, the port).
    PortWiredTwice Int (IdOfPort portsNumber)
  | -- | An interface term that is not a variable (the interface index).
    NonVarInterface Int
  deriving (Show, Eq)

-- | A port of an occurrence: the principal one or a secondary by index.
data PortId = Prim | Sec Int
  deriving (Show, Eq, Ord)

-- | A port site: an occurrence index and its port.
type Site = (Int, PortId)

-- | An agent occurrence: its runtime label and its secondary arity.
data Occ l = Occ
  { occLabel :: l
  , occArity :: Int
  }

-- | The secondary arity of an agent singleton, as a value.
occArityOf :: forall a l. (AgentLabel a l) => a -> Int
occArityOf _ = fromIntegral (natVal (Proxy @(AgentArityOf a)))

{- | The occurrences of one term in preorder (an agent first, then its
children left to right, recursively).
-}
occurrencesOf :: Term f l -> [Occ l]
occurrencesOf (TVar _) = []
occurrencesOf (TAgent a ts) =
  Occ (agentLabel a) (occArityOf a) : concatMap occurrencesOf (toList ts)

{- | Walk one agent term: its occurrence index, the wire ends and direct
wires it contributes, and the next free occurrence index.
-}
walkAgent ::
  forall f l a.
  (AgentLabel a l) =>
  a ->
  Vec (AgentArityOf a) (Term f l) ->
  Int ->
  (Int, [(Name, Site)], [(Site, Site)], Int)
walkAgent _ ts occ = (occ, ends, direct, occEnd)
 where
  (ends, direct, occEnd) =
    foldl'
      ( \acc (i, child) ->
          let (e, d, o) = acc
           in case child of
                TVar n -> (e ++ [(n, (occ, Sec i))], d, o)
                TAgent a' ts' ->
                  let (childOcc, e', d', o') = walkAgent a' ts' o
                   in (e ++ e', d ++ d' ++ [((occ, Sec i), (childOcc, Prim))], o')
      )
      ([], [], occ + 1)
      (zip [0 ..] (toList ts))

{- | The wire contributions of one equation: the principal pairing of the two
sides plus the occurrences of both sides (the left side first).
-}
walkEquation ::
  (Term f l, Term f l) ->
  Int ->
  ([(Name, Site)], [(Site, Site)], Int)
walkEquation (s, u) occ =
  case (s, u) of
    (TAgent a ts, TAgent a' ts') ->
      let (occS, eS, dS, occMid) = walkAgent a ts occ
          (occU, eU, dU, occEnd) = walkAgent a' ts' occMid
       in (eS ++ eU, dS ++ dU ++ [((occS, Prim), (occU, Prim))], occEnd)
    (TAgent a ts, TVar n) ->
      let (occS, eS, dS, occEnd) = walkAgent a ts occ
       in (eS ++ [(n, (occS, Prim))], dS, occEnd)
    (TVar n, TAgent a' ts') ->
      let (occU, eU, dU, occEnd) = walkAgent a' ts' occ
       in ((n, (occU, Prim)) : eU, dU, occEnd)
    (TVar _, TVar _) -> ([], [], occ)

{- | Walk all equations: the occurrence count, the wire ends and the direct
wires.
-}
walkAll :: [(Term f l, Term f l)] -> Int -> (Int, [(Name, Site)], [(Site, Site)])
walkAll [] occ = (occ, [], [])
walkAll (eq : rest) occ =
  let (e, d, o) = walkEquation eq occ
      (o', e', d') = walkAll rest o
   in (o', e ++ e', d ++ d')

{- | Compile an assembled configuration into the initial hardware state: the
node vector (address = occurrence index, equation order, term preorder)
and the memory manager (busy map plus the active-pairs map, the lower
address of each principal-principal pair marked as the head).
-}
loadConfig ::
  forall portsNumber f l.
  (KnownNat portsNumber) =>
  Config f l ->
  Either (LoadError portsNumber) (Vec CellsNumber (Maybe (Node portsNumber l)), MemoryManager)
loadConfig cfg
  | Just err <- firstError = Left err
  | otherwise = Right (net, mm)
 where
  portsCeiling = fromIntegral (natVal (Proxy @portsNumber))
  cellsCeiling = fromIntegral (natVal (Proxy @CellsNumber))

  occs = concatMap (\(s, u) -> occurrencesOf s ++ occurrencesOf u) (cEquations cfg)
  n = length occs
  (_, wireEnds, directWires) = walkAll (cEquations cfg) 0

  firstArityViolation =
    listToMaybe [i | i <- [0 .. n - 1], occArity (occs !! i) > portsCeiling]
  firstNonVarInterface =
    listToMaybe [i | i <- [0 .. length (cInterface cfg) - 1], isAgentTerm (cInterface cfg !! i)]

  usedSites =
    [site | (_name, site) <- wireEnds]
      ++ [site | (site1, site2) <- directWires, site <- [site1, site2]]
  firstWiredTwice =
    listToMaybe [site | site <- nub usedSites, length (filter (== site) usedSites) > 1]

  firstError :: Maybe (LoadError portsNumber)
  firstError =
    case validate cfg of
      Left errs -> Just (InvalidConfig errs)
      Right _
        | n > cellsCeiling -> Just (TooManyNodes n)
        | Just i <- firstArityViolation -> Just (ArityTooLarge i)
        | Just i <- firstNonVarInterface -> Just (NonVarInterface i)
        | Just (o, pid) <- firstWiredTwice -> Just (PortWiredTwice o (toIdOfPort pid))
        | otherwise -> Nothing

  -- (site, the site on the other end of its wire), both directions
  partners :: [(Site, Site)]
  partners = pairs ++ [(b, a) | (a, b) <- pairs]

  -- the sites of every wire, grouped by name (one or two ends)
  wires :: [(Name, [Site])]
  wires =
    [ (name, ends)
    | name <- nub [nm | (nm, _) <- wireEnds]
    , let ends = [site | (nm, site) <- wireEnds, nm == name]
    ]

  pairs :: [(Site, Site)]
  pairs =
    [(site1, site2) | (_name, sites) <- wires, [site1, site2] <- [sites]]
      ++ directWires

  connAt :: Site -> Connection portsNumber
  connAt site =
    case lookup site partners of
      Just (other, pid) -> Connected (Port (fromIntegral other) (toIdOfPort pid))
      Nothing -> NotConnected

  net :: Vec CellsNumber (Maybe (Node portsNumber l))
  net = imap (\i _ -> nodeAt (fromEnum i)) (def :: Vec CellsNumber (Maybe (Node portsNumber l)))
   where
    nodeAt i
      | i >= n = Nothing
      | otherwise = Just (Node (connAt (i, Prim)) (secPorts i) (occLabel (occs !! i)))

    secPorts i = imap (\k _ -> secSlot (fromEnum k)) (def :: Vec portsNumber (Maybe (Connection portsNumber)))
     where
      secSlot k
        | k < occArity (occs !! i) = Just (connAt (i, Sec k))
        | otherwise = Nothing

  mm :: MemoryManager
  mm = MemoryManager busy active
   where
    busy = imap (\i _ -> fromEnum i < n) (C.replicate (SNat @CellsNumber) False)
    active = imap (\i _ -> isHead (fromEnum i)) (C.replicate (SNat @CellsNumber) False)

    isHead i =
      case lookup (i, Prim) partners of
        Just (j, Prim) -> i < j
        _ -> False

-- | The hardware port id of a host-side port.
toIdOfPort ::
  (KnownNat portsNumber) =>
  PortId ->
  IdOfPort portsNumber
toIdOfPort Prim = Primary
toIdOfPort (Sec i) = Id (toEnum i)

-- | Whether a term is an agent application (as opposed to a variable).
isAgentTerm :: Term f l -> Bool
isAgentTerm (TVar _) = False
isAgentTerm (TAgent _ _) = True
