import Test.Tasty
import Tests.NetSpec.Config (configTests)
import Prelude

main :: IO ()
main =
  defaultMain $
    testGroup "Unit tests" [configTests]
