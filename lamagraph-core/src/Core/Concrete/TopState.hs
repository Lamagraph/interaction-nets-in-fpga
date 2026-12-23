{-# LANGUAGE NoImplicitPrelude #-}

{- |
Module      : Core.Concrete.TopState
Description : The compile-time initial state of `topEntity`

'topEntity' ("Core.Core") needs the initial net and @MemoryManager@ as
closed values. They are compiled from the spec config
"NetSpec.Examples.Lambda.selfApplyIdentity" by
"Core.Concrete.FromConfig.loadConfig" — but the load must happen at GHC
compile time, not at Clash elaboration time: the elaborator expands local
bindings without sharing, so elaborating the loader's computation would
re-expand its whole dependency closure at every use site and the term
blows up (elaboration does not finish in any practical time).

'topInitialNet' and 'topInitialMM' therefore run the loader during
compilation (Template Haskell) and splice the /results/ into "Core.Core"
as literals: the loader stays the single source of the initial net, the
elaborator sees only constants, and a config that fails to load is a
compile error.

The functions live in their own module because a splice must call a
stage-1 definition: a function defined in the module that splices it is
rejected by GHC's stage restriction.
-}
module Core.Concrete.TopState (
  topInitialNet,
  topInitialMM,
) where

import Clash.Prelude (Vec)
import Core.Concrete.FromConfig (loadConfig)
import Core.MemoryManager.MemoryManager (MemoryManager)
import Core.Node (CellsNumber, Node)
import qualified Language.Haskell.TH as TH (Exp, Q)
import Language.Haskell.TH.Syntax (Lift (lift))
import NetSpec.Examples.Lambda (selfApplyIdentity)
import NetSpec.Lambda (LambdaLabels)
import Prelude (Either (Left, Right), Maybe, fail, pure, show, (++))

{- | 'loadConfig' applied to "NetSpec.Examples.Lambda.selfApplyIdentity",
or a build failure naming the 'Core.Concrete.FromConfig.LoadError'.
-}
loadOrFail ::
  TH.Q
    ( Vec CellsNumber (Maybe (Node 2 LambdaLabels))
    , MemoryManager
    )
loadOrFail =
  case loadConfig @2 selfApplyIdentity of
    Left err -> fail ("topInitial: " ++ show err)
    Right ok -> pure ok

-- | The initial net of "Core.Core.topEntity" as a compile-time literal.
topInitialNet :: TH.Q TH.Exp
topInitialNet = do
  (net, _) <- loadOrFail
  lift net

{- | The initial 'MemoryManager' of "Core.Core.topEntity" as a compile-time
literal.
-}
topInitialMM :: TH.Q TH.Exp
topInitialMM = do
  (_, mm) <- loadOrFail
  lift mm
