{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}
-- | HTTP/3's rows of what @InterfaceTests@ in hyperdrive-quic-shell checks
-- for QUIC: that no value of the interface is without its other end.
--
-- What the core says, its driver (Hyperdrive.Server.HTTP3) handles, or it
-- would not compile (@-Werror=incomplete-patterns@). What a handler says are strict fields of one record
-- (@Side@), and the driver's own inputs have tests in the server. Left for
-- here: that the core does say each thing, and is told each by QUIC.
module InterfaceTests (interfaceTests) where

import Below
import qualified Data.ByteString as B
import Data.Kind (Type)
import Data.List ((\\))
import Data.Maybe (mapMaybe)
import Data.Proxy (Proxy(..))
import GHC.Generics
import Hyperdrive.HTTP3.Connection
import Hyperdrive.HTTP3.Frame
import qualified Hyperdrive.QUIC.Application as Q
import Hyperdrive.QUIC.Application (StreamId(..))
import Hyperdrive.Semantics.Field (emptyFields)
import RequestTests (after, body, get', headers, ok, post, small)
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

deriving instance Generic Output
deriving instance Generic AbortReason
deriving instance Generic Q.Action
deriving instance Generic Q.Event

interfaceTests :: TestTree
interfaceTests = testGroup "The interface, checked (part 7f)"
  [ testProperty "the core says everything that it can to its driver" $ once $ each [ o | w <- worlds, o <- wSaid w ]
  , testProperty "and every reason for an abort" $ once $ each [ r | w <- worlds, RequestAborted _ r <- heard w ]
  , testProperty "and everything that it can to QUIC" $ once $ each (concatMap actions worlds)
  , testProperty "QUIC tells it everything that it can" $ once $ each (concatMap (mapMaybe toEvent . wOutputs) worlds) ]

-- | Each constructor of the type is among these.
each :: forall a. (Generic a, Names (Rep a)) => [a] -> Property
each seen = counterexample "never said" (names (Proxy :: Proxy (Rep a)) \\ map (nameIn . from) seen === [])

-- | Connections in which between them all of it happens.
worlds :: [World]
worlds =
  [ drive (says [Shutdown] (drive (says (small 0) (after [Last (headers (get' ++ [("priority", "u=1")]))]))))
  , says [Consumed sid 5, Abort sid] (says [Respond sid ok] (after [Octets (headers post <> body 5)]))
  , send 0 Cut posted
  , send 0 Halt posted
  , send 0 (Octets (B.pack [0x04, 0])) posted                          -- SETTINGS, where none may be
  , send 0 (Octets (headers [("a", "b"), (":path", "/")])) posted      -- trailers that are none
  , send 0 (Last (body 3)) (after [Octets (headers (post ++ [("content-length", "9")]))])
  , later 9000 (says [WantContent sid] posted)
  , says [Respond sid ok, Respond sid ok] posted
  , says [Respond sid ok] (send 0 (Last (headers get')) (send 2 (Octets (B.cons 0 (settingsFrame [(0x06, 1)]))) (start 3)))
  , drive (says [EndBody sid emptyFields, HandlerDone sid] (says [Respond sid ok, WriteBody sid "x"] (after [Octets (headers post), Last (body 3)]))) ]
  where
    sid = StreamId 0
    posted = after [Octets (headers post)]

class Names (f :: Type -> Type) where
  nameIn :: f p -> String
  names :: Proxy f -> [String]

instance Names f => Names (D1 c f) where
  nameIn (M1 x) = nameIn x
  names _ = names (Proxy :: Proxy f)

instance (Names f, Names g) => Names (f :+: g) where
  nameIn (L1 x) = nameIn x
  nameIn (R1 x) = nameIn x
  names _ = names (Proxy :: Proxy f) ++ names (Proxy :: Proxy g)

instance Constructor c => Names (C1 c f) where
  nameIn = conName
  names _ = [conName (undefined :: C1 c f ())]
