{- |
Module      : INet.Edsl.Agents
Description : Re-export of the agent-set generator from the spec package

The generator itself lives in "NetSpec.Agents.TH" (the hardware-agnostic spec
package); this module re-exports it so existing agent-set declarations keep
their import.
-}
module INet.Edsl.Agents (
  AgentDecl,
  declareAgents,
  declareAgentDocs,
) where

import NetSpec.Agents.TH (AgentDecl, declareAgentDocs, declareAgents)
