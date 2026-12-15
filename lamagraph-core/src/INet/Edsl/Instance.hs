{-# LANGUAGE FlexibleInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

{- |
Module      : INet.Edsl.Instance
Description : The 'RuleBackend' instance for the Clash rule builder

The hardware-agnostic rule EDSL ("NetSpec.Rule") instantiated for the Clash
backend: 'INet.Edsl.RuleBuilder' is the backend monad and 'PortPointer' the
port type.
The instance is a thin delegation to the existing primitives in "INet.Edsl"
— no new runtime constructs. The single adaptation is in 'fresh': the
primitive returns the fresh node's address, while the class returns the
principal port, so the instance wraps the address into @Main addr@.
-}
module INet.Edsl.Instance where

import Clash.Prelude (KnownNat, Vec, pure)
import Control.Monad.Identity (Identity)
import Control.Monad.Trans.State (StateT)
import INet.Edsl (PortPointer (Main), RuleState)
import qualified INet.Edsl as Edsl
import NetSpec.Agents (AgentLabel (AgentArityOf))
import NetSpec.Rule (RuleBackend (..))

instance
  (KnownNat edgesNumber, KnownNat nodesNumber, KnownNat portsNumber) =>
  RuleBackend (StateT (RuleState edgesNumber nodesNumber portsNumber agentType) Identity)
  where
  -- \| The Clash port: one end of a wire inside a rule body.
  type Port (StateT (RuleState edgesNumber nodesNumber portsNumber agentType) Identity) = PortPointer
  type AgentSet (StateT (RuleState edgesNumber nodesNumber portsNumber agentType) Identity) = agentType
  fresh ::
    forall agentSingleton.
    (AgentLabel agentSingleton agentType) =>
    agentSingleton ->
    StateT
      (RuleState edgesNumber nodesNumber portsNumber agentType)
      Identity
      (PortPointer, Vec (AgentArityOf agentSingleton) PortPointer)
  fresh sing = do
    (addr, ports) <- Edsl.fresh sing
    pure (Main addr, ports)
  wire = Edsl.wire
  mapPorts = Edsl.mapPorts
