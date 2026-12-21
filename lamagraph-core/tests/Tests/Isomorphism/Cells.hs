module Tests.Isomorphism.Cells (
  fromCells,
) where

import Clash.Prelude (KnownNat, Vec)
import Core.Node (AddressNumber, IdOfPort (..), Node (..), Port (..))
import Data.Foldable (toList)
import Data.List (dropWhileEnd)
import qualified Data.Map.Strict as M
import Tests.Isomorphism.AbstractNet (AbstractNet (..), Agent (..), PortState (..))
import Prelude

fromCells :: (KnownNat n, KnownNat p) => Vec n (Maybe (Node p a)) -> AbstractNet AddressNumber a
fromCells cells =
  AbstractNet
    ( M.fromList
        [ (fromIntegral k, toAgent node)
        | (k, Just node) <- zip [0 :: Int ..] (toList cells)
        ]
    )

toAgent :: (KnownNat p) => Node p a -> Agent AddressNumber a
toAgent node =
  Agent
    { agentLabel = _nodeType node
    , agentPorts = dropWhileEnd (== Absent) (map slot (primary : toList (_secondaryPorts node)))
    }
 where
  primary = Just (_primaryPort node)
  slot Nothing = Absent
  slot (Just Nothing) = Free
  slot (Just (Just (Port address portId))) = Linked address (portIndex portId)

portIndex :: (KnownNat p) => IdOfPort p -> Int
portIndex Primary = 0
portIndex (Id k) = 1 + fromIntegral k
