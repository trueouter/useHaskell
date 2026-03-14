{-# LANGUAGE OverloadedStrings #-}

module Utils.Helpers where

import Data.Text hiding (filter)
import Prelude hiding (null)

hello :: Text -> Text
hello name =
  let hi = "Hi overthere, "
      ex = "!"
   in hi <> name <> ex

indicate :: Text -> Text
indicate addr
  | addr == "127.0.0.1" = localhost
  | null addr = "Empty IP Address"
  | otherwise = addr
  where
    localhost = "localhost"

isEmpty :: Text -> Bool
isEmpty "" = True
isEmpty _ = False

showBool :: Bool -> Text
showBool True = "True"
showBool False = "False"

removeEmpty :: [Text] -> [Text]
removeEmpty = filter (not . null)
