{-# OPTIONS_GHC -Wno-orphans #-}
-- | The names of a type's constructors, from the type itself, so that a
-- list of them is never out of date.
module Constructors
  ( constructorOf
  , inputConstructors
  ) where

import Data.Kind (Type)
import Data.Proxy (Proxy(..))
import GHC.Generics
import Hyperdrive.QUIC.Connection.Types (Input(..))

deriving instance Generic Input

-- | The constructor of an input.
constructorOf :: Input -> String
constructorOf = nameIn . from

-- | Every constructor of 'Input'.
inputConstructors :: [String]
inputConstructors = names (Proxy :: Proxy (Rep Input))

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
