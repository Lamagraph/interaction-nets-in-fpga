import Test.Tasty
import Tests.NetSpec.Config (configTests)
import Tests.NetSpec.Validate (validateTests)
import Prelude

main :: IO ()
main =
  defaultMain $
    testGroup "Unit tests" [configTests, validateTests]
