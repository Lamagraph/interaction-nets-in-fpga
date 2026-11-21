module Core.Memory.Memory (
  MemReq (..),
  MemResp (..),
  ToMem (..),
  FromMem (..),
)
where

import Clash.Prelude

data MemReq addr cell = MemRead addr | MemWrite addr cell
  deriving stock (Generic, Eq, Show)
  deriving anyclass (NFDataX, ShowX)

data MemResp cell = ReadData cell | WriteAck
  deriving stock (Generic, Eq, Show)
  deriving anyclass (NFDataX, ShowX)

newtype ToMem addr cell = ToMem {req :: Maybe (MemReq addr cell)}
  deriving stock (Generic, Eq, Show)
  deriving anyclass (NFDataX, ShowX)

data FromMem cell = FromMem {ready :: Bool, resp :: Maybe (MemResp cell)}
  deriving stock (Generic, Eq, Show)
  deriving anyclass (NFDataX, ShowX)
