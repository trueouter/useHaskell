{-# LANGUAGE OverloadedStrings #-}

module Utils.IpAddress where

import Data.Text

data IpAddress = Ip Text | Host Text

instance Show IpAddress where
  show = showAddress
    where
      showAddress (Ip addr) = unpack addr
      showAddress (Host addr) =
        unpack $
          if addr == "127.0.0.1" then "localhost" else addr

data Transport = TCP | UDP deriving (Enum, Eq, Bounded)

instance Show Transport where
  show transport =
    unpack $ case transport of
      TCP -> "TCP"
      UDP -> "UDP"
