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

The wiring style ('newNode', 'connect', 'interface') expresses the
same composition as explicit wiring: 'newNode' instantiates a
subprogram with all of its ports open, 'connect' merges two free wires
into one internal wire, and 'interface' declares the finished net's
open ports in an explicit order. 'build' finishes the net: its
interface is the one set by 'interface' (or, if none is declared, all
remaining free wires).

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
  newNode,
  connect,
  interface,
) where

import Control.Monad.Trans.Class (lift)
import qualified Control.Monad.Trans.Except as ET (ExceptT (..), runExceptT)
import Control.Monad.Trans.State (StateT, get, put, runStateT)
import Data.Maybe (listToMaybe)
import NetSpec.Assembler (ComposeError, ConnectError, composeInto, connectWires)
import NetSpec.Config (Config (..), Name, Term (TVar))
import NetSpec.Validate (freeNames)
import Prelude

{- | A trivial monad that, unlike 'Identity', supports 'MonadFail'. It is the
base of the builder's state monad, so that transformers' generic
'MonadFail' instances for 'StateT' and 'ExceptT' apply and failable
patterns (e.g. @[r, s, f] <- newNode sub@) are available. A failed
pattern (a subprogram exposing a different number of ports than the
pattern expects) is a programming error: the example compositions are
statically valid, so the failure branch is unreachable.
-}
newtype FailId a = FailId a

instance Functor FailId where
  fmap f (FailId a) = FailId (f a)

instance Applicative FailId where
  pure = FailId
  FailId f <*> FailId x = FailId (f x)

instance Monad FailId where
  FailId x >>= k = k x

instance MonadFail FailId where
  fail _ =
    error "NetSpec.Build: a subprogram exposed a different number of ports than the pattern expects"

{- | The builder monad: the state is the net under construction, the
error is a 'BuildError'.
-}
type NetT f l a = ET.ExceptT BuildError (StateT (Config f l) FailId) a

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
  | -- | The underlying 'connectWires' failed.
    ConnectFailed ConnectError
  | -- | An 'interface' port declared more than once.
    InterfaceDuplicate Name
  | -- | An 'interface' port that is not a currently-free wire.
    InterfaceNotFree Name
  | -- | A currently-free wire omitted from the 'interface'.
    InterfaceMissing Name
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
  case runStateT (ET.runExceptT act) (Config [] []) of
    FailId (Right a, cfg) -> Right (cfg, a)
    FailId (Left e, _) -> Left e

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

{- | Instantiate a subprogram into the accumulator with all of its ports
open, returning them in the subprogram's interface order. This is the
wiring-style entry point: it is 'runSub' with no ports glued.
-}
newNode :: Config f l -> NetT f l [Name]
newNode sub =
  do
    acc <- lift get
    acc' <-
      case composeInto [] sub acc of
        Left e -> failBuild (ComposeFailed e)
        Right c -> pure c
    lift (put acc')
    let nOuts = length (cInterface sub)
        iface = cInterface acc'
    pure (map ifaceName (drop (length iface - nOuts) iface))

{- | Merge two currently-free wires into one internal wire. Both must be
free: a wire already consumed, or a name that is not a free port, yields
a 'ConnectFailed' error, and a wire cannot be merged with itself. The
merged wire leaves the interface (it is internal).
-}
connect :: Name -> Name -> NetT f l ()
connect p w =
  do
    acc <- lift get
    acc' <-
      case connectWires p w acc of
        Left e -> failBuild (ConnectFailed e)
        Right c -> pure c
    lift (put acc')

{- | Declare the finished net's interface: the explicit order of the open
ports. The list must be exactly the set of currently-free wires — each
declared port free ('InterfaceNotFree'), no port declared twice
('InterfaceDuplicate'), and every free wire declared ('InterfaceMissing').
-}
interface :: [Name] -> NetT f l ()
interface decl =
  do
    acc <- lift get
    case checkInterface decl (freeNames acc) of
      Left e -> failBuild e
      Right order -> lift (put (acc{cInterface = [TVar n | n <- order]}))
 where
  checkInterface d free =
    case firstDup d of
      Just dup -> Left (InterfaceDuplicate dup)
      Nothing ->
        case listToMaybe [n | n <- d, n `notElem` free] of
          Just nf -> Left (InterfaceNotFree nf)
          Nothing ->
            case listToMaybe [n | n <- free, n `notElem` d] of
              Just miss -> Left (InterfaceMissing miss)
              Nothing -> Right d
  firstDup (n : rest)
    | n `elem` rest = Just n
    | otherwise = firstDup rest
  firstDup [] = Nothing

-- | Fail the build with an error.
failBuild :: BuildError -> NetT f l a
failBuild = ET.ExceptT . pure . Left

{- | The name of an interface entry; interface entries are bare
variables (see 'runSub'), so the fallback is unreachable.
-}
ifaceName :: Term f l -> Name
ifaceName (TVar n) = n
ifaceName _ = error "NetSpec.Build: non-variable interface entry"
