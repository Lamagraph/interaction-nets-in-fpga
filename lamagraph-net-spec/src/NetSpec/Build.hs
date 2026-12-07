{- |
Module      : NetSpec.Build
Description : Do-notation builder for composing subprograms into nets

A net assembled from subprograms reads as the computation it is:

    two = build $ do
      a <- oneP
      b <- oneP
      addP a b

The builder threads the net under construction (an accumulator
configuration) in a state monad layered with a composable error.
'runSub'
glues a subprogram into the accumulator and returns the subprogram's
remaining ports; 'build' finishes the net: its interface is all
remaining free wires.

'runSub' is a thin layer over "NetSpec.Assembler" 'composeInto'
(@composeInto (zip ports wires) sub acc@): the accumulator's names
are preserved (the wires a program holds stay valid across steps),
the subprogram is renamed away from it, and the result is
re-validated.

Ports are given explicitly as a name list, paired with the wires to
glue. There is no hidden "the first k ports are the inputs"
convention: a subprogram's port layout is its own business (an
addition subprogram may well expose its result as port 0).

The example compositions are statically valid, so 'build' unwraps the
error with an explicit message: the failure branch is unreachable
(the established pattern of the example modules). Use 'buildEither'
when the composition is not known to be valid.
-}
module NetSpec.Build (
  NetT,
  BuildError (..),
  buildEither,
  build,
  runSub,
  single,
) where

import Control.Monad.Trans.Class (lift)
import qualified Control.Monad.Trans.Except as ET (ExceptT (..), runExceptT)
import Control.Monad.Trans.State.Strict (State, get, put, runState)
import NetSpec.Assembler (ComposeError, composeInto)
import NetSpec.Config (Config (..), Name, Term (TVar))
import Prelude

{- | The builder monad: the state is the net under construction, the
error is a 'BuildError'.
-}
type NetT f l a = ET.ExceptT BuildError (State (Config f l)) a

-- | A failure of the builder.
data BuildError
  = {- | A 'runSub' call whose port list and wire list have different
    lengths.
    -}
    BadPortCount
      { bpcPorts :: Int
      -- ^ The number of ports given.
      , bpcWires :: Int
      -- ^ The number of wires given.
      }
  | -- | The underlying 'composeInto' failed.
    ComposeFailed ComposeError
  deriving (Show, Eq)

{- | Run a subprogram: glue the given ports of the subprogram (an
explicit name list, paired with the given wires) into the accumulator,
and return the subprogram's remaining ports, in the subprogram's
interface order.

The subprogram's interface entries must be bare variables, as in every
subprogram of the examples. A port that is not connectable in the
subprogram, or a wire that is not connectable in the accumulator,
yields a 'ComposeFailed' error.
-}
runSub :: Config f l -> [Name] -> [Name] -> NetT f l [Name]
runSub sub ports wires
  | length ports /= length wires = failBuild (BadPortCount (length ports) (length wires))
  | otherwise =
      do
        acc <- lift get
        acc' <-
          case composeInto (zip ports wires) sub acc of
            Left e -> failBuild (ComposeFailed e)
            Right c -> pure c
        lift (put acc')
        let nOuts = length (cInterface sub) - length ports
            iface = cInterface acc'
        pure (map ifaceName (drop (length iface - nOuts) iface))

{- | Finish the build: run the program from the empty net and return
the finished net with the program's result. The interface of the
finished net is all remaining free wires.
-}
buildEither :: NetT f l a -> Either BuildError (Config f l, a)
buildEither act =
  case runState (ET.runExceptT act) (Config [] []) of
    (Right a, cfg) -> Right (cfg, a)
    (Left e, _) -> Left e

{- | 'buildEither' with the error unwrapped and the program's result
discarded: the example compositions are statically valid, so the
failure branch is unreachable.
-}
build :: NetT f l a -> Config f l
build act =
  case buildEither act of
    Left e -> error ("NetSpec.Build.build: " ++ show e)
    Right (cfg, _) -> cfg

{- | The single port of a 'runSub' result; the standard shape of a
subprogram action: @oneP = single (runSub oneSub [] [])@.
-}
single :: NetT f l [Name] -> NetT f l Name
single ports =
  do
    ns <- ports
    case ns of
      [n] -> pure n
      _ -> failBuild (BadPortCount 1 (length ns))

-- | Fail the build with an error.
failBuild :: BuildError -> NetT f l a
failBuild = ET.ExceptT . pure . Left

{- | The name of an interface entry; interface entries are bare
variables (see 'runSub'), so the fallback is unreachable.
-}
ifaceName :: Term f l -> Name
ifaceName (TVar n) = n
ifaceName _ = error "NetSpec.Build: non-variable interface entry"
