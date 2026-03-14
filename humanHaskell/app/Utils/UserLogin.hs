{-# LANGUAGE OverloadedStrings #-}

module Utils.UserLogin where

import Data.Text

type UserId = Text

type Prefix = Text

obtainLogin :: UserId -> (Prefix -> Text)
obtainLogin userId =
  storage userId
  where
    storage = \user prefix -> prefix <> ": " <> user

withLogin :: Prefix -> Text
withLogin = obtainLogin "Bogdan"
