module Tests.Isomorphism.Check (
  Mismatch (..),
  checkIsomorphism,
  checkFrom,
  isIsomorphic,
) where

import Control.Monad (foldM, unless, zipWithM)
import Data.Bifunctor (first)
import Data.Either (partitionEithers)
import qualified Data.Map.Strict as M
import Tests.Isomorphism.AbstractNet (AbstractNet (..), Agent (..), PortState (..))
import Prelude

data Mismatch i j
  = NoStartNode
  | MissingInFirst i
  | MissingInSecond j
  | LabelMismatch i j
  | PortMismatch i j Int
  | MappingConflict i j
  | Disconnected Int Int Int
  deriving (Eq, Show)

data Failure i j = Failure Int (Mismatch i j)

progress :: Failure i j -> Int
progress (Failure matched _) = matched

reason :: Failure i j -> Mismatch i j
reason (Failure _ mismatch) = mismatch

data Matching i j = Matching
  { fwd :: M.Map i j
  , bwd :: M.Map j i
  }

bind :: (Ord i, Ord j) => Matching i j -> i -> j -> Either (Mismatch i j) (Maybe (Matching i j))
bind m a b =
  case (M.lookup a (fwd m), M.lookup b (bwd m)) of
    (Nothing, Nothing) -> Right (Just (Matching (M.insert a b (fwd m)) (M.insert b a (bwd m))))
    (Just b', Just a') | b' == b && a' == a -> Right Nothing
    _ -> Left (MappingConflict a b)

padTo :: Int -> [PortState i] -> [PortState i]
padTo n ports = take n (ports ++ repeat Absent)

portPairs :: i -> j -> Agent i l -> Agent j l -> Either (Mismatch i j) [(i, j)]
portPairs a b na nb =
  concat <$> zipWithM one [0 :: Int ..] (zip (padTo n pa) (padTo n pb))
 where
  pa = agentPorts na
  pb = agentPorts nb
  n = max (length pa) (length pb)
  one k (sa, sb) = case (sa, sb) of
    (Absent, Absent) -> Right []
    (Free, Free) -> Right []
    (Linked x px, Linked y py)
      | px == py -> Right [(x, y)]
    _ -> Left (PortMismatch a b k)

runFrom ::
  (Ord i, Ord j, Eq l) =>
  [(i, j)] ->
  AbstractNet i l ->
  AbstractNet j l ->
  Either (Failure i j) ()
runFrom starts net1 net2 = do
  (m0, queue0) <- first (Failure 0) (foldM bindNew (Matching M.empty M.empty, []) starts)
  m <- go m0 queue0
  let n1 = M.size (netAgents net1)
      n2 = M.size (netAgents net2)
      matched = M.size (fwd m)
  unless (n1 == matched && n2 == matched) (Left (Failure matched (Disconnected n1 n2 matched)))
 where
  bindNew (m, queue) (a, b) = do
    r <- bind m a b
    pure $ case r of
      Nothing -> (m, queue)
      Just m' -> (m', (a, b) : queue)

  step m a b = do
    na <- maybe (Left (MissingInFirst a)) Right (M.lookup a (netAgents net1))
    nb <- maybe (Left (MissingInSecond b)) Right (M.lookup b (netAgents net2))
    unless (agentLabel na == agentLabel nb) (Left (LabelMismatch a b))
    pairs <- portPairs a b na nb
    foldM bindNew (m, []) pairs

  go m [] = Right m
  go m ((a, b) : rest) =
    case step m a b of
      Left mismatch -> Left (Failure (M.size (fwd m)) mismatch)
      Right (m', new) -> go m' (new ++ rest)

checkFrom ::
  (Ord i, Ord j, Eq l) =>
  [(i, j)] ->
  AbstractNet i l ->
  AbstractNet j l ->
  Either (Mismatch i j) ()
checkFrom starts net1 net2 = first reason (runFrom starts net1 net2)

freeSlots :: Agent i l -> [Int]
freeSlots agent = [k | (k, Free) <- zip [0 ..] (agentPorts agent)]

startPairs :: (Eq l) => AbstractNet i l -> AbstractNet j l -> [(i, j)]
startPairs net1 net2 =
  case [(a, na, k) | (a, na) <- M.toList (netAgents net1), k <- freeSlots na] of
    (a, na, k) : _ -> candidates a na (elem k . freeSlots)
    [] -> case M.lookupMin (netAgents net1) of
      Just (a, na) -> candidates a na (const True)
      Nothing -> []
 where
  candidates a na ok =
    [(a, b) | (b, nb) <- M.toList (netAgents net2), agentLabel nb == agentLabel na, ok nb]

checkIsomorphism ::
  (Ord i, Ord j, Eq l) =>
  AbstractNet i l ->
  AbstractNet j l ->
  Either (Mismatch i j) ()
checkIsomorphism net1 net2
  | M.null (netAgents net1) && M.null (netAgents net2) = Right ()
  | otherwise =
      case partitionEithers (map (\start -> runFrom [start] net1 net2) (startPairs net1 net2)) of
        ([], []) -> Left NoStartNode
        (_, _ : _) -> Right ()
        (f : fs, []) -> Left (reason (foldl furthest f fs))
 where
  furthest best candidate = if progress candidate > progress best then candidate else best

isIsomorphic :: (Ord i, Ord j, Eq l) => AbstractNet i l -> AbstractNet j l -> Bool
isIsomorphic net1 net2 = either (const False) (const True) (checkIsomorphism net1 net2)
