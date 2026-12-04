{- |
Module      : NetSpec.Validate
Description : Structural validation of net configurations

Checks the wire discipline of a configuration, per the design doc:
every name occurs at most twice — two occurrences are the two ends of
one wire, one occurrence is a free port, and a free port must be
declared in the interface. This is a /structural/ pass only: it says
nothing about whether the agents' ports connect meaningfully (that is
the job of the typechecker, which is a separate concern).

'validate' collects /all/ errors rather than stopping at the first,
and returns the total occurrence table (body + interface) on success.
-}
module NetSpec.Validate (
  ValidationError (..),
  validate,
  isClosed,
  freeNames,
) where

import Clash.Prelude (toList)
import Data.List (nub, sort, sortOn)
import Data.Map (Map)
import qualified Data.Map as Map
import NetSpec.Config (Config (..), Name, Term (..))
import Prelude

-- | A structural defect in a configuration.
data ValidationError
  = -- | A name occurs more than twice (a port wired to several ends).
    TooManyOccurrences
      { vName :: Name
      , vCount :: Int
      }
  | {- | A name occurs once in the body but is not declared in the
    interface (a dangling wire end).
    -}
    DanglingName
      { vName :: Name
      }
  | {- | A name is declared in the interface but does not occur in the
    body (an interface port with nothing behind it).
    -}
    InterfaceOnlyName
      { vName :: Name
      }
  deriving (Show, Eq)

errName :: ValidationError -> Name
errName (TooManyOccurrences n _) = n
errName (DanglingName n) = n
errName (InterfaceOnlyName n) = n

{- | Validate the wire discipline of a configuration. Returns the total
occurrence table (body + interface, per name) on success, or the
full list of defects (sorted by name) on failure.
-}
validate :: Config f l -> Either [ValidationError] (Map Name Int)
validate cfg
  | null errors = Right totals
  | otherwise = Left (sortOn errName errors)
 where
  bodyCounts =
    foldr
      addNames
      Map.empty
      [ namesInTerm t
      | (s, u) <- cEquations cfg
      , t <- [s, u]
      ]
  ifaceCounts = foldr (addNames . namesInTerm) Map.empty (cInterface cfg)
  totals = Map.unionWith (+) bodyCounts ifaceCounts
  errors =
    [TooManyOccurrences n c | (n, c) <- Map.toAscList totals, c > 2]
      ++ [ DanglingName n
         | (n, c) <- Map.toAscList bodyCounts
         , c == 1
         , Map.notMember n ifaceCounts
         ]
      ++ [ InterfaceOnlyName n
         | (n, _) <- Map.toAscList ifaceCounts
         , Map.notMember n bodyCounts
         ]

-- | A closed net has no interface: every wire end is paired in the body.
isClosed :: Config f l -> Bool
isClosed = null . cInterface

{- | The open ports of a configuration: the sorted unique names
occurring in the interface. In a valid net these are exactly the
names occurring once in the body.
-}
freeNames :: Config f l -> [Name]
freeNames = sort . nub . concatMap namesInTerm . cInterface

namesInTerm :: Term f l -> [Name]
namesInTerm (TVar n) = [n]
namesInTerm (TAgent _ ts) = concatMap namesInTerm (toList ts)

addNames :: [Name] -> Map Name Int -> Map Name Int
addNames ns m = foldr (\n acc -> Map.insertWith (+) n 1 acc) m ns
