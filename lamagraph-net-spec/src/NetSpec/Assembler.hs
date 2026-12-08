{-# LANGUAGE PolyKinds #-}

{- |
Module      : NetSpec.Assembler
Description : Subprogram composition for the net IR

A configuration with a non-empty interface is a /subprogram/: its
interface names are open ports. This module provides the primitives
for gluing subprograms together: the port-site vocabulary
('PortKind', 'PortSite'), locating the free ports of a configuration
('freePorts'), deterministic fresh-name renaming ('instantiate'), and
'compose', which glues two configurations through an explicit name
map.

Positional composition (pair the i-th free port with the i-th) is
deliberately not offered: it is ambiguous whenever the two subprograms
expose their ports in different orders or with different arities, and
an explicit map is no longer inconvenient once the ports are known
(see "NetSpec.Validate" freeNames). 'composeInto' glues a subprogram
into an accumulator, preserving the accumulator's names, so that
successive compositions compose against a stable frame of reference
(this is what "NetSpec.Build" relies on). 'connectWires' merges two free
wires of a single configuration into one internal wire (the low-level
operation behind "NetSpec.Build" 'connect').

Name capture is handled by 'instantiate': before gluing, both operands
are renamed to fresh names, the second operand starting beyond the
first's fresh range, so the operands' name spaces are disjoint and a
glued wire can never collide with an internal wire of either operand.
All name allocation is deterministic (fresh names are derived from the
maximum name present), so the whole module is pure.
-}
module NetSpec.Assembler (
  PortKind (..),
  PortSite (..),
  Side (..),
  ComposeError (..),
  ConnectError (..),
  compose,
  composeInto,
  connectWires,
  freePorts,
  instantiate,
) where

import Clash.Prelude (Type, toList)
import Data.List (nub, sort, sortOn)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import NetSpec.Config (
  Config (..),
  Name,
  SomeAgent (..),
  Term (..),
  nameCounts,
  namesInTerm,
 )
import NetSpec.Validate (ValidationError (..), errName, validate)
import Prelude

{- | The kind of an agent port: the principal port, or auxiliary port
numbered in auxiliary-port order (0-based).
-}
data PortKind
  = {- | The principal port of an agent: the free name is a bare
    variable paired against the agent in an equation.
    -}
    Principal
  | -- | Auxiliary port @k@ (0-based, auxiliary-port order).
    Aux Int
  deriving (Show, Eq)

-- | Where the single body occurrence of a free port is.
data PortSite (f :: k -> Type) (l :: Type)
  = {- | A bare wire end: the free name is a bare variable paired
    against another bare variable in an equation (no agent behind
    it).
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

-- | A failure of 'connectWires'.
data ConnectError
  = -- | A wire is connected to itself.
    ConnectSelf Name
  | {- | A wire to connect is not a connectable (free) port of the
    configuration.
    -}
    ConnectNotFree Name
  | -- | The merged configuration failed structural validation.
    ConnectInvalid [ValidationError]
  deriving (Show, Eq)

{- | Rename every name of a configuration to a fresh one, returning the
renamed configuration and the old-to-new name map.

Fresh names are allocated deterministically: if the configuration's
names are @n₁ < … < nₖ@ and @m@ is the largest (0 for a configuration
with no names), then @nᵢ@ is mapped to @m + i@. The assignment is
order-preserving, and the fresh names never collide with the old ones.
-}
instantiate :: Config f l -> (Config f l, Map Name Name)
instantiate cfg = instantiateFrom (m + 1) cfg
 where
  m = maximum (concatMap namesInTerm (allTerms cfg) ++ [0])

{- | Rename every name of a configuration to fresh names starting at
@start@ (assigned in ascending order of the old names), returning the
renamed configuration and the old-to-new name map. 'instantiate' is
this with @start@ just beyond the configuration's largest name.

'compose' instantiates the second operand with a @start@ just beyond
the first operand's fresh range, which is what keeps the two operands'
name spaces disjoint and gluing capture-safe (see 'compose').
-}
instantiateFrom :: Name -> Config f l -> (Config f l, Map Name Name)
instantiateFrom start cfg = (renameConfig subst cfg, renameMap)
 where
  allNames = nub (sort (concatMap namesInTerm (allTerms cfg)))
  renameMap = Map.fromList [(n, start + i - 1) | (i, n) <- zip [1 ..] allNames]
  subst n = fromMaybe n (Map.lookup n renameMap)

{- | All terms of a configuration: the interface terms plus both sides
of every equation.
-}
allTerms :: Config f l -> [Term f l]
allTerms cfg = cInterface cfg ++ [t | (s, u) <- cEquations cfg, t <- [s, u]]

{- | The free ports of a configuration, paired with the site of their
single body occurrence, sorted by name.

A free port is a name occurring exactly once in the body; in a valid
configuration these are exactly the interface names. The site
classifies where that body occurrence is: a port of an agent
occurrence (its principal port, when the name is a bare variable
paired against the agent in an equation, or one of its auxiliary
ports), or a bare wire end with no agent behind it ('AtBoundary').
-}
freePorts :: Config f l -> [(Name, PortSite f l)]
freePorts cfg =
  [ (n, siteIn eqs n)
  | (n, c) <- Map.toAscList (nameCounts bodyTerms)
  , c == 1
  ]
 where
  eqs = cEquations cfg
  bodyTerms = [t | (s, u) <- eqs, t <- [s, u]]

{- | The site of @n@ in the first side of the first equation containing
it. The caller passes only names with exactly one body occurrence, so
the search always succeeds; the fallback is unreachable.
-}
siteIn :: [(Term f l, Term f l)] -> Name -> PortSite f l
siteIn [] _ = AtBoundary
siteIn ((l, r) : rest) n =
  case sideSite l r n of
    Just s -> s
    Nothing -> case sideSite r l n of
      Just s -> s
      Nothing -> siteIn rest n

{- | Glue two configurations together through an explicit name map.

Each pair @(i, j)@ of the map connects port @i@ of the first
configuration with port @j@ of the second: the two wire ends become one
internal wire. A port is /connectable/ when its name occurs exactly
once in the body (in a valid configuration: exactly the interface
names).

The map is checked before gluing: a mapped name that is not a
connectable port of its configuration yields 'UnknownPort', and a name
mapped to two partners on the same side yields 'DuplicateBinding'.

Gluing is capture-safe: both operands are first renamed to fresh names
by 'instantiate', the second starting beyond the first's fresh range,
and each glued wire gets a fresh name beyond all of them, so a glued
wire can never collide with an internal wire of either operand. The
glued configuration is always re-validated; if it fails (e.g. because an
operand was already invalid), the errors are reported with the operands'
original names via 'InvalidGluedResult'.

An empty map is the disjoint union of the two configurations; operand
names are local, so names shared between the operands are renamed away
and never conflict.

Positional composition (pair the i-th free port with the i-th) is
deliberately not offered: it is ambiguous whenever the two
subprograms expose their ports in different orders or with different
arities.
-}
compose :: [(Name, Name)] -> Config f l -> Config f l -> Either ComposeError (Config f l)
compose sigma cfgA cfgB =
  case checkMap sigma (connectable cfgA) (connectable cfgB) of
    Left err -> Left err
    Right () ->
      let (cfgA', mA) = instantiate cfgA
          maxA' = maximum (concatMap namesInTerm (allTerms cfgA') ++ [0])
          (cfgB', mB) = instantiateFrom (maxA' + 1) cfgB
          m = maximum (concatMap namesInTerm (allTerms cfgA' ++ allTerms cfgB') ++ [0])
          cfgA'' = foldr (\(k, (i, _)) cfg -> glueOne (freshOf mA i) (m + 1 + k) cfg) cfgA' (zip [0 ..] sigma)
          cfgB'' = foldr (\(k, (_, j)) cfg -> glueOne (freshOf mB j) (m + 1 + k) cfg) cfgB' (zip [0 ..] sigma)
          merged =
            Config
              { cInterface = cInterface cfgA'' ++ cInterface cfgB''
              , cEquations = cEquations cfgA'' ++ cEquations cfgB''
              }
       in case validate merged of
            Right _ -> Right merged
            Left errs -> Left (InvalidGluedResult (translateErrors mA mB errs))

{- | Glue a subprogram into an accumulator through an explicit name
map, preserving the accumulator's names.

Each pair @(i, j)@ of the map connects port @i@ of the first
configuration (the subprogram) with name @j@ of the second (the
accumulator): the two wire ends become one internal wire. A port is
/connectable/ exactly as in 'compose'.

Unlike 'compose', only the subprogram is renamed: it is instantiated
beyond the accumulator's largest name, so the accumulator's names —
including its open ports — are preserved. Successive calls therefore
compose against a stable frame of reference: a port name returned by
one call remains valid for the next. The subprogram's names are
local, so name capture is handled exactly as in 'compose', and the
glued configuration is re-validated the same way.

The merged interface is the accumulator's remaining ports followed by
the subprogram's remaining ports.
-}
composeInto :: [(Name, Name)] -> Config f l -> Config f l -> Either ComposeError (Config f l)
composeInto sigma sub acc =
  case checkMap sigma (connectable sub) (connectable acc) of
    Left err -> Left err
    Right () ->
      let mAcc = maximum (concatMap namesInTerm (allTerms acc) ++ [0])
          (sub', mSub) = instantiateFrom (mAcc + 1) sub
          m = maximum (concatMap namesInTerm (allTerms sub' ++ allTerms acc) ++ [0])
          sub'' = foldr (\(k, (i, _)) cfg -> glueOne (freshOf mSub i) (m + 1 + k) cfg) sub' (zip [0 ..] sigma)
          acc'' = foldr (\(k, (_, j)) cfg -> glueOne j (m + 1 + k) cfg) acc (zip [0 ..] sigma)
          merged =
            Config
              { cInterface = cInterface acc'' ++ cInterface sub''
              , cEquations = cEquations acc'' ++ cEquations sub''
              }
       in case validate merged of
            Right _ -> Right merged
            Left errs -> Left (InvalidGluedResult (translateErrors mSub Map.empty errs))

{- | Merge two free wires of a configuration into one internal wire.

Both operands must be distinct connectable ports (names occurring
exactly once in the body): a self-connection yields 'ConnectSelf', and a
non-connectable operand yields 'ConnectNotFree'. The merged
configuration is re-validated ('ConnectInvalid'). This is the low-level
operation behind "NetSpec.Build" 'connect'.
-}
connectWires :: Name -> Name -> Config f l -> Either ConnectError (Config f l)
connectWires p w cfg
  | p == w = Left (ConnectSelf p)
  | otherwise =
      case firstNotFree of
        Just n -> Left (ConnectNotFree n)
        Nothing ->
          let merged = glueOne w p cfg
           in case validate merged of
                Right _ -> Right merged
                Left errs -> Left (ConnectInvalid errs)
 where
  free = connectable cfg
  firstNotFree = listToMaybe [n | n <- [p, w], not (n `Set.member` free)]

{- | Check the name map: no name mapped twice on the same side, and
every mapped name connectable in its configuration. Reports the
first failure.
-}
checkMap :: [(Name, Name)] -> Set Name -> Set Name -> Either ComposeError ()
checkMap sigma freeA freeB =
  case firstDup (map fst sigma) of
    Just n -> Left (DuplicateBinding LeftConfig n)
    Nothing -> case firstDup (map snd sigma) of
      Just n -> Left (DuplicateBinding RightConfig n)
      Nothing -> case firstMissing freeA (map fst sigma) of
        Just n -> Left (UnknownPort LeftConfig n)
        Nothing -> case firstMissing freeB (map snd sigma) of
          Just n -> Left (UnknownPort RightConfig n)
          Nothing -> Right ()

-- | The first name occurring twice in the list, if any.
firstDup :: [Name] -> Maybe Name
firstDup = go Set.empty
 where
  go _ [] = Nothing
  go seen (n : rest)
    | n `Set.member` seen = Just n
    | otherwise = go (Set.insert n seen) rest

-- | The first name of the list not in the set, if any.
firstMissing :: Set Name -> [Name] -> Maybe Name
firstMissing _ [] = Nothing
firstMissing free (n : rest)
  | n `Set.member` free = firstMissing free rest
  | otherwise = Just n

{- | Look up a name in an instantiation map. The caller guarantees the
name is present (every name occurring in a configuration is renamed
by 'instantiate'); the fallback is unreachable.
-}
freshOf :: Map Name Name -> Name -> Name
freshOf m n = fromMaybe n (Map.lookup n m)

{- | The connectable ports of a configuration: the names occurring
exactly once in the body.
-}
connectable :: Config f l -> Set Name
connectable cfg =
  Set.fromList [n | (n, c) <- Map.toAscList (nameCounts bodyTerms), c == 1]
 where
  bodyTerms = [t | (s, u) <- cEquations cfg, t <- [s, u]]

{- | Substitute one name throughout a configuration and drop the
interface entries that are exactly the replacement name (a glued
port leaves the interface).
-}
glueOne :: Name -> Name -> Config f l -> Config f l
glueOne old new cfg =
  cfg'
    { cInterface = filter (not . isBare new) (cInterface cfg')
    }
 where
  cfg' = renameConfig (\n -> if n == old then new else n) cfg
  isBare m (TVar n) = n == m
  isBare _ _ = False

{- | Translate the fresh names of a glued configuration back to the
operands' original names (for error reporting), re-sorting by name.
-}
translateErrors :: Map Name Name -> Map Name Name -> [ValidationError] -> [ValidationError]
translateErrors mA mB = sortOn errName . map translate
 where
  invA = invert mA
  invB = invert mB
  invert m = Map.fromList [(v, k) | (k, v) <- Map.toList m]
  translate (TooManyOccurrences n c) = TooManyOccurrences (back n) c
  translate (DanglingName n) = DanglingName (back n)
  translate (InterfaceOnlyName n) = InterfaceOnlyName (back n)
  back n =
    fromMaybe
      (fromMaybe n (Map.lookup n invB))
      (Map.lookup n invA)

{- | The site of @n@ in the side @t@ of an equation, given the partner
side.
-}
sideSite :: Term f l -> Term f l -> Name -> Maybe (PortSite f l)
sideSite (TVar m) partner n
  | m == n =
      case partner of
        TAgent a _ -> Just (AtAgent (SomeAgent a) Principal)
        TVar _ -> Just AtBoundary
  | otherwise = Nothing
sideSite t _ n = nestedSite t n

{- | The site of a name nested inside a term: the innermost agent
enclosing it, with the 0-based index of the child slot.
-}
nestedSite :: Term f l -> Name -> Maybe (PortSite f l)
nestedSite (TAgent a ts) n =
  go 0 (toList ts)
 where
  go _ [] = Nothing
  go k (t : rest)
    | n `elem` namesInTerm t =
        case t of
          TAgent _ _ -> nestedSite t n
          TVar _ -> Just (AtAgent (SomeAgent a) (Aux k))
    | otherwise = go (k + 1) rest
nestedSite (TVar _) _ = Nothing

renameTerm :: (Name -> Name) -> Term f l -> Term f l
renameTerm f (TVar n) = TVar (f n)
renameTerm f (TAgent a ts) = TAgent a (fmap (renameTerm f) ts)

renameConfig :: (Name -> Name) -> Config f l -> Config f l
renameConfig f Config{..} =
  Config
    { cInterface = fmap (renameTerm f) cInterface
    , cEquations = [(renameTerm f s, renameTerm f u) | (s, u) <- cEquations]
    }
