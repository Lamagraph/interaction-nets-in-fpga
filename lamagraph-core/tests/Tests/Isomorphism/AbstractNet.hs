module Tests.Isomorphism.AbstractNet (
  PortState (..),
  Agent (..),
  AbstractNet (..),
  mapIds,
) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Prelude

data PortState i = Absent | Free | Linked i Int
  deriving (Eq, Show)

data Agent i l = Agent
  { agentLabel :: l
  , agentPorts :: [PortState i]
  }
  deriving (Eq, Show)

newtype AbstractNet i l = AbstractNet
  { netAgents :: Map i (Agent i l)
  }
  deriving (Eq, Show)

mapIds :: (Ord j) => (i -> j) -> AbstractNet i l -> AbstractNet j l
mapIds f (AbstractNet agents) =
  AbstractNet (M.fromList [(f k, fixAgent agent) | (k, agent) <- M.toList agents])
 where
  fixAgent (Agent label ports) = Agent label (map fixPort ports)
  fixPort Absent = Absent
  fixPort Free = Free
  fixPort (Linked j k) = Linked (f j) k
