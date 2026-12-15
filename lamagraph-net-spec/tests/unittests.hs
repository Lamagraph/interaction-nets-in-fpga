import Test.Tasty
import Tests.NetSpec.Assembler (assemblerTests)
import Tests.NetSpec.Build (buildTests)
import Tests.NetSpec.Config (configTests)
import Tests.NetSpec.Examples.Lambda (lambdaExampleTests)
import Tests.NetSpec.Examples.Peano (peanoExampleTests)
import Tests.NetSpec.Rule (ruleTests)
import Tests.NetSpec.Validate (validateTests)
import Prelude

main :: IO ()
main =
  defaultMain $
    testGroup
      "Unit tests"
      [configTests, validateTests, assemblerTests, buildTests, peanoExampleTests, lambdaExampleTests, ruleTests]
