{- |
Module      : NetSpec.Build
Description : Do-notation builder for composing subprograms into nets

A net assembled from subprograms reads as the computation it is:

    two = build $ do
      [a] <- newNode oneSub
      [b] <- newNode oneSub
      [res, second, first] <- newNode addSub
      connect first a
      connect second b
      interface [res]

The builder threads the net under construction (an accumulator
configuration) in a state monad layered with a composable error.
'newNode' instantiates a subprogram with all of its ports open,
'connect' merges two free wires into one internal wire, and
'interface' declares the finished net's open ports in an explicit
order. 'build' finishes the net: its interface is the one set by
'interface'. The interface must be declared — a composed net is meant
to be reusable as a subprogram, which requires an explicit interface —
so a program that never calls 'interface' fails with
'InterfaceNotDeclared'.

'newNode' is a thin layer over "NetSpec.Assembler" 'composeInto'
(@composeInto [] sub acc@): the accumulator's names are preserved (the
wires a program holds stay valid across steps), the subprogram is
renamed away from it, and the result is re-validated. 'connect' is a
thin layer over "NetSpec.Assembler" 'connectWires'.

The example compositions are statically valid, so 'build' unwraps the
error with an explicit message: the failure branch is unreachable
(the established pattern of the example modules). Use 'buildEither'
when the composition is not known to be valid.
-}
module NetSpec.Build (
  NetT,
  BuildState,
  FailId,
  BuildError (..),
  buildEither,
  build,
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

{- | A trivial monad that, unlike `Identity`, supports 'MonadFail'. It is
the base of the builder's state monad, so that transformers' generic
'MonadFail' instances for 'StateT' and `ExceptT` apply and failable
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

{- | The builder's state: the net under construction and whether its
interface has been declared (via 'interface').
-}
data BuildState f l = BuildState
  { bsConfig :: Config f l
  , bsInterfaceDeclared :: Bool
  }

{- | The builder monad: the state is the net under construction, the
error is a 'BuildError'.
-}
type NetT f l a = ET.ExceptT BuildError (StateT (BuildState f l) FailId) a

-- | A failure of the builder.
data BuildError
  = -- | The underlying 'composeInto' failed.
    ComposeFailed ComposeError
  | -- | The underlying 'connectWires' failed.
    ConnectFailed ConnectError
  | -- | An 'interface' port declared more than once.
    InterfaceDuplicate Name
  | -- | An 'interface' port that is not a currently-free wire.
    InterfaceNotFree Name
  | -- | A currently-free wire omitted from the 'interface'.
    InterfaceMissing Name
  | {- | 'build' was called on a program that never declared its
    'interface'.
    -}
    InterfaceNotDeclared
  deriving (Show, Eq)

{- | Finish the build: run the program from the empty net and return
the finished net with the program's result. The interface of the
finished net is the one declared by 'interface'; a program that never
calls 'interface' fails with 'InterfaceNotDeclared'.
-}
buildEither :: NetT f l a -> Either BuildError (Config f l, a)
buildEither act =
  case runStateT (ET.runExceptT act) (BuildState (Config [] []) False) of
    FailId (Left e, _) -> Left e
    FailId (Right a, st)
      | bsInterfaceDeclared st -> Right (bsConfig st, a)
      | otherwise -> Left InterfaceNotDeclared

{- | 'buildEither' with the error unwrapped and the program's result
discarded: the example compositions are statically valid, so the
failure branch is unreachable.
-}
build :: NetT f l a -> Config f l
build act =
  case buildEither act of
    Left e -> error ("NetSpec.Build.build: " ++ show e)
    Right (cfg, _) -> cfg

{- | Instantiate a subprogram into the accumulator with all of its ports
open, returning them in the subprogram's interface order.
-}
newNode :: Config f l -> NetT f l [Name]
newNode sub =
  do
    st <- lift get
    acc' <-
      case composeInto [] sub (bsConfig st) of
        Left e -> failBuild (ComposeFailed e)
        Right c -> pure c
    lift (put (st{bsConfig = acc'}))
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
    st <- lift get
    acc' <-
      case connectWires p w (bsConfig st) of
        Left e -> failBuild (ConnectFailed e)
        Right c -> pure c
    lift (put (st{bsConfig = acc'}))

{- | Declare the finished net's interface: the explicit order of the open
ports. The list must be exactly the set of currently-free wires — each
declared port free ('InterfaceNotFree'), no port declared twice
('InterfaceDuplicate'), and every free wire declared ('InterfaceMissing').
-}
interface :: [Name] -> NetT f l ()
interface decl =
  do
    st <- lift get
    case checkInterface decl (freeNames (bsConfig st)) of
      Left e -> failBuild e
      Right order -> lift (put (BuildState ((bsConfig st){cInterface = [TVar n | n <- order]}) True))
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
variables (as in every subprogram of the examples), so the fallback
is unreachable.
-}
ifaceName :: Term f l -> Name
ifaceName (TVar n) = n
ifaceName _ = error "NetSpec.Build: non-variable interface entry"
