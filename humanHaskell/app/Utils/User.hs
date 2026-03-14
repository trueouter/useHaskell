{-# LANGUAGE OverloadedStrings #-}

module Utils.User where

import Data.Text
import Text.Printf

data User year = User
  { firstName :: Text,
    lastName :: Text,
    yearOfBirth :: year,
    email :: Text,
    account, id :: Int
  }

instance Show (User Text) where
  show user = unpack $ firstName user <> " " <> lastName user <> " " <> email user

getUserInput :: Text -> IO String
getUserInput prompt = do
  print prompt
  getLine

getTwoLines :: Text -> Text -> IO Text
getTwoLines promtpOne promptTwo = do
  printf "%s\n" promtpOne
  lineOne <- getLine

  printf "%s\n" promptTwo
  lineTwo <- getLine

  return $ pack $ lineOne ++ lineTwo
