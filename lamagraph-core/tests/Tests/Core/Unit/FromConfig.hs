{- | Unit tests: the spec-to-hardware loader ("Core.Concrete.FromConfig").

Goldens are hand-derived from the printed spec configs (the independent
oracle; the loader is not used to generate them), under the allocation
contract: equation order, term preorder. Each golden also passes the
shared wiring-symmetry assertion, and the error cases pin the
'LoadError' discipline.
-}
module Tests.Core.Unit.FromConfig (fromConfigTests) where

import Clash.Prelude
import Control.Lens ((^.))
import Core.Concrete.FromConfig (LoadError (..), loadConfig)
import Core.MemoryManager.MemoryManager (activePairs, busyBitMap)
import Core.Node
import NetSpec.Config (Config (..), Term (TVar))
import NetSpec.Examples.Lambda (abstract, apply, erase, erasedApplication, selfApply, selfApplyIdentity)
import NetSpec.Lambda (Agent, LambdaLabels (..))
import Test.Tasty
import Test.Tasty.HUnit
import Tests.Core.Unit.Common.Assert (assertEqualShow)
import Tests.Core.Unit.Common.Symmetry (assertSymmetricNet)
import qualified Prelude as P

fromConfigTests :: TestTree
fromConfigTests =
  testGroup
    "spec loader"
    [ golden "selfApplyIdentity" selfApplyIdentity selfApplyIdentityGolden
    , golden "erasedApplication" erasedApplication erasedApplicationGolden
    , golden "selfApply" selfApply selfApplyGolden
    , golden "a shared subterm loads as separate occurrences" sharedSubtermCfg sharedSubtermGolden
    , testCase "rejects more nodes than cells" $
        case loadConfig @2 tooManyNodesCfg of
          Left err -> assertEqualShow (TooManyNodes 18 :: LoadError 2) err
          Right _ -> assertFailure "expected TooManyNodes"
    , testCase "rejects an arity above the port ceiling" $
        case loadConfig @1 selfApplyIdentity of
          Left err -> assertEqualShow (ArityTooLarge 0 :: LoadError 1) err
          Right _ -> assertFailure "expected ArityTooLarge"
    , testCase "rejects a non-variable interface term" $
        case loadConfig @2 (Config [erase] []) of
          Left err -> assertEqualShow (NonVarInterface 0 :: LoadError 2) err
          Right _ -> assertFailure "expected NonVarInterface"
    , testCase "rejects a configuration that fails validation" $
        case loadConfig @2 invalidCfg of
          Left (InvalidConfig errs) -> assertBool "expected validation errors" (P.not (P.null errs))
          Left err -> assertFailure ("unexpected error: " P.++ P.show err)
          Right _ -> assertFailure "expected InvalidConfig"
    ]

{- | Load a config and pin the whole initial state against a hand-derived
golden: the node vector, the busy map, the active-pairs map, and the
wiring symmetry.
-}
golden ::
  String ->
  Config Agent LambdaLabels ->
  (Vec CellsNumber (Maybe (Node 2 LambdaLabels)), Vec CellsNumber Bool, Vec CellsNumber Bool) ->
  TestTree
golden label cfg (expectedNet, expectedBusy, expectedActive) =
  testCase label $
    case loadConfig @2 cfg of
      Left err -> assertFailure ("loadConfig: " P.++ P.show err)
      Right (net, mm) -> do
        assertEqualShow expectedNet net
        assertEqualShow expectedBusy (mm ^. busyBitMap)
        assertEqualShow expectedActive (mm ^. activePairs)
        assertSymmetricNet label (mm ^. busyBitMap) net

{- | 'replace' with the index pinned to @Int@: Clash's 'replace' is
polymorphic over the index type, and unannotated literals would be
defaulted (a -Wtype-defaults warning).
-}
setCell :: Int -> a -> Vec CellsNumber a -> Vec CellsNumber a
setCell = replace

{- | ⟨ 5 | Abstract(2,2)=7, Abstract(4,4)=6, Apply(5,6)=7 ⟩, equation order:
fn-identity's Abstract @0, arg-identity's Abstract @1, the Apply @2. Wire 5
is the free result port (the interface).
-}
selfApplyIdentityGolden ::
  (Vec CellsNumber (Maybe (Node 2 LambdaLabels)), Vec CellsNumber Bool, Vec CellsNumber Bool)
selfApplyIdentityGolden = (net, busy, active)
 where
  net =
    setCell 0 (Just fnAbs) $
      setCell 1 (Just argAbs) $
        setCell 2 (Just app) $
          repeat Nothing
  fnAbs =
    Node
      (Connected (Port 2 Primary))
      (Just (Connected (Port 0 (Id 1))) :> Just (Connected (Port 0 (Id 0))) :> Nil)
      AbstractLabel
  argAbs =
    Node
      (Connected (Port 2 (Id 1)))
      (Just (Connected (Port 1 (Id 1))) :> Just (Connected (Port 1 (Id 0))) :> Nil)
      AbstractLabel
  app =
    Node
      (Connected (Port 0 Primary))
      (Just NotConnected :> Just (Connected (Port 1 Primary)) :> Nil)
      ApplyLabel
  busy = setCell 0 True $ setCell 1 True $ setCell 2 True $ repeat False
  active = setCell 0 True $ repeat False

{- | ⟨ | Abstract(0,0)=Apply(Erase(),Erase()) ⟩, equation order: the Abstract
@0, the Apply @1, the two Erases @2, @3 (left to right).
-}
erasedApplicationGolden ::
  (Vec CellsNumber (Maybe (Node 2 LambdaLabels)), Vec CellsNumber Bool, Vec CellsNumber Bool)
erasedApplicationGolden = (net, busy, active)
 where
  net =
    setCell 0 (Just absNode) $
      setCell 1 (Just appNode) $
        setCell 2 (Just erase0) $
          setCell 3 (Just erase1) $
            repeat Nothing
  absNode =
    Node
      (Connected (Port 1 Primary))
      (Just (Connected (Port 0 (Id 1))) :> Just (Connected (Port 0 (Id 0))) :> Nil)
      AbstractLabel
  appNode =
    Node
      (Connected (Port 0 Primary))
      (Just (Connected (Port 2 Primary)) :> Just (Connected (Port 3 Primary)) :> Nil)
      ApplyLabel
  erase0 = Node (Connected (Port 1 (Id 0))) (Nothing :> Nothing :> Nil) EraseLabel
  erase1 = Node (Connected (Port 1 (Id 1))) (Nothing :> Nothing :> Nil) EraseLabel
  busy = setCell 0 True $ setCell 1 True $ setCell 2 True $ setCell 3 True $ repeat False
  active = setCell 0 True $ repeat False

{- | ⟨ 0 | Abstract(Duplicate(Apply(1,2),2),1)=0 ⟩, equation order: the
Abstract @0, the Duplicate @1, the Apply @2 (preorder). No
principal-principal wire, so no active pair.
-}
selfApplyGolden ::
  (Vec CellsNumber (Maybe (Node 2 LambdaLabels)), Vec CellsNumber Bool, Vec CellsNumber Bool)
selfApplyGolden = (net, busy, active)
 where
  net =
    setCell 0 (Just absNode) $
      setCell 1 (Just dupNode) $
        setCell 2 (Just appNode) $
          repeat Nothing
  absNode =
    Node
      NotConnected
      (Just (Connected (Port 1 Primary)) :> Just (Connected (Port 2 (Id 0))) :> Nil)
      AbstractLabel
  dupNode =
    Node
      (Connected (Port 0 (Id 0)))
      (Just (Connected (Port 2 Primary)) :> Just (Connected (Port 2 (Id 1))) :> Nil)
      DuplicateLabel
  appNode =
    Node
      (Connected (Port 1 (Id 0)))
      (Just (Connected (Port 0 (Id 1))) :> Just (Connected (Port 1 (Id 1))) :> Nil)
      ApplyLabel
  busy = setCell 0 True $ setCell 1 True $ setCell 2 True $ repeat False
  active = repeat False

{- | The same Apply subterm on the left of two equations: it loads as two
nodes of the same topology (occurrences 0 and 2), not as one shared node —
their partners and addresses differ. Closed: the subterm's wire names occur
twice (once per equation), so they cannot also be interface ports.
-}
sharedSubtermCfg :: Config Agent LambdaLabels
sharedSubtermCfg =
  let a = apply (TVar 0) (TVar 1)
      b = abstract (TVar 2) (TVar 2)
      c = abstract (TVar 3) (TVar 3)
   in Config [] [(a, b), (a, c)]

sharedSubtermGolden ::
  (Vec CellsNumber (Maybe (Node 2 LambdaLabels)), Vec CellsNumber Bool, Vec CellsNumber Bool)
sharedSubtermGolden = (net, busy, active)
 where
  net =
    setCell 0 (Just applyA) $
      setCell 1 (Just absB) $
        setCell 2 (Just applyA2) $
          setCell 3 (Just absC) $
            repeat Nothing
  applyA =
    Node
      (Connected (Port 1 Primary))
      (Just (Connected (Port 2 (Id 0))) :> Just (Connected (Port 2 (Id 1))) :> Nil)
      ApplyLabel
  absB =
    Node
      (Connected (Port 0 Primary))
      (Just (Connected (Port 1 (Id 1))) :> Just (Connected (Port 1 (Id 0))) :> Nil)
      AbstractLabel
  applyA2 =
    Node
      (Connected (Port 3 Primary))
      (Just (Connected (Port 0 (Id 0))) :> Just (Connected (Port 0 (Id 1))) :> Nil)
      ApplyLabel
  absC =
    Node
      (Connected (Port 2 Primary))
      (Just (Connected (Port 3 (Id 1))) :> Just (Connected (Port 3 (Id 0))) :> Nil)
      AbstractLabel
  busy = setCell 0 True $ setCell 1 True $ setCell 2 True $ setCell 3 True $ repeat False
  active = setCell 0 True $ setCell 2 True $ repeat False

-- | Nine equations, two agent occurrences each: 18 > 16 cells.
tooManyNodesCfg :: Config Agent LambdaLabels
tooManyNodesCfg =
  Config
    []
    [(apply (TVar (2 * i)) (TVar (2 * i + 1)), abstract (TVar (2 * i)) (TVar (2 * i + 1))) | i <- [0 .. 8]]

-- | Name 2 occurs once and is not in the interface: validation fails.
invalidCfg :: Config Agent LambdaLabels
invalidCfg = Config [] [(apply (TVar 0) (TVar 1), TVar 2)]
