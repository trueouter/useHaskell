{-# LANGUAGE OverloadedStrings #-}

module Utils.Pepper where

import Data.Text

type SHU = Int

class Pepper pepper where
  item :: pepper
  name :: pepper -> Text
  color :: pepper -> Text
  pungency :: pepper -> SHU

instance Pepper Poblano where
  item = Poblano ("Poblano Papper" :: Text)
  color (Poblano _) = "green"
  pungency (Poblano _) = 1500
  name (Poblano pepperName) = pepperName

instance Pepper TrinidadScorpion where
  item = TrinidadScorpion ("TrinidadScorpion Papper" :: Text)
  color (TrinidadScorpion _) = "red"
  pungency (TrinidadScorpion _) = 855000
  name (TrinidadScorpion pepperName) = pepperName

class (Pepper pepper) => Chilli pepper where
  kind :: pepper -> Text

data Poblano = Poblano Text

data TrinidadScorpion = TrinidadScorpion Text

pepperInfo :: (Pepper pepper) => pepper -> Text
pepperInfo pepper = name pepper <> ": " <> (pack $ show $ pungency pepper) <> " <" <> color pepper <> ">"
