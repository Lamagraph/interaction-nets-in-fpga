import Prelude

import Test.Tasty
import Tests.Core.Unit.CPU
import Tests.Core.Unit.Cache
import Tests.Core.Unit.Loader
import Tests.Core.Unit.Bram
import Tests.Core.Unit.Ddr
import Tests.Core.Unit.MemoryManager.MemoryManager
import Tests.Core.Unit.Reducer
import Tests.GraphRewriting.SKI

main :: IO ()
main = do
  skiUnitTests' <- skiUnitTests
  defaultMain $
    testGroup
      " Unit tests"
      [ testGroup
          "Clash tests"
          [ reducerUnitTests
          , memoryManagerUnitTests
          , mealyCoreUnitTests
          , loaderUnitTests
          , bramUnitTests
          , cacheUnitTests
          , ddrUnitTests
          ]
      , testGroup
          "Graph Rewriting translator tests"
          [ skiUnitTests'
          ]
      ]
