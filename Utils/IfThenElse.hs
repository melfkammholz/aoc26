{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PackageImports    #-}
{-# LANGUAGE TypeFamilies      #-}
{-# LANGUAGE ViewPatterns      #-}
module Utils.IfThenElse
  ( ifThenElse
  , ToBool (..)
  ) where

import           Data.Bool      (bool)
import           Data.Proxy     (Proxy (..))
import           Data.Type.Bool (type (&&))
import           "base" Prelude


class ToBool a where
  toBool :: a -> Bool

instance ToBool Bool where
  toBool = id

instance ToBool Char where
  toBool '\0' = False
  toBool _    = True

instance ToBool Int where
  toBool 0 = False
  toBool _ = True

instance ToBool [a] where
  toBool [] = False
  toBool _  = True

instance ToBool (Maybe a) where
  toBool Nothing = False
  toBool _       = True

instance ToBool (Either a b) where
  toBool (Left _) = False
  toBool _        = True


type family IsIO a :: Bool where
  IsIO (IO _) = 'True
  IsIO _      = 'False

class IfThenElse (io :: Bool) a b where
  ifThenElse' :: Proxy io -> a -> b -> b -> b

instance ToBool a => IfThenElse 'False a b where
  ifThenElse' _ (toBool -> True) e1 _  = e1
  ifThenElse' _ _                _  e2 = e2

instance ToBool a => IfThenElse 'True (IO a) (IO b) where
  ifThenElse' _ mb e1 e2 = mb >>= bool e2 e1 . toBool

ifThenElse :: forall a b. IfThenElse (IsIO a && IsIO b) a b => a -> b -> b -> b
ifThenElse = ifThenElse' (Proxy @(IsIO a && IsIO b))

