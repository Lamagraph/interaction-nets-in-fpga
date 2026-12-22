import Prelude

import Test.Tasty
import qualified Tests.Core.Node
import Tests.Core.Unit.CPU
import Tests.Core.Unit.Loader
import Tests.Core.Unit.MemoryManager.MemoryManager
import Tests.Core.Unit.Reducer
import Tests.Isomorphism.Properties (isomorphismProperties)
import Tests.Isomorphism.Unit

main :: IO ()
main =
  defaultMain $
    testGroup
      "Unit tests"
      [ Tests.Core.Node.accumTests
      , reducerUnitTests
      , memoryManagerUnitTests
      , mealyCoreUnitTests
      , loaderUnitTests
      , isomorphismUnitTests
      , isomorphismProperties
      ]
