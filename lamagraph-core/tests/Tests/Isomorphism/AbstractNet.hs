module Tests.Isomorphism.AbstractNet (
  PortState (..),
  Agent (..),
  AbstractNet (..),
) where

import Data.Map.Strict (Map)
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
