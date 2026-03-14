module Utils.Year where

import Text.Read

newtype Year year = Year year

-- data Year year = Year year

class YearValue year where
  showYear :: year -> String
  toInt :: year -> Maybe Int

instance YearValue (Year String) where
  showYear (Year year) = year
  toInt (Year year) = readMaybe year

instance YearValue (Year Int) where
  showYear (Year year) = show year
  toInt (Year year) = return year

data SomeYear = forall year. (YearValue (Year year)) => SomeYear (Year year)

instance Functor Year where
  fmap magicTouch (Year year) = Year (magicTouch year)

class Incrementable value where
  increment :: value -> value

instance Incrementable Int where
  increment value = value + 1

instance Incrementable String where
  increment value = case readMaybe value of
    Just (num :: Int) -> show $ num + 1
    Nothing -> value

showSomeYear :: SomeYear -> String
showSomeYear (SomeYear x) = showYear x
