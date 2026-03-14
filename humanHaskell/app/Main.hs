{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Char
import Data.Text (Text, unpack)
import Text.Printf
import Utils.Distance
import Utils.Flow
import Utils.Helpers
import Utils.IpAddress
import Utils.Monads
import Utils.Pepper
import Utils.User
import Utils.UserLogin
import Utils.Year

main :: IO ()
main = do
  print $ (10 +) <$> Distance (100 :: Double)
  print $ (+) <$> Distance (10.3 :: Double) <*> Distance (12.2 :: Double)
  print $ fmap (+) (Distance (10.3 :: Double)) <*> Distance (12.2 :: Double)
  print $ map showSomeYear [SomeYear $ Year (2026 :: Int), SomeYear $ Year ("2026" :: String)]
  print $ showYear $ fmap increment (Year (1977 :: Int))
  print $ showYear $ increment <$> Year (1977 :: Int)
  print $ showYear $ Year ("1977" :: String)
  print $ numbersToDigits "1234567890"
  print $ numbersToDigitsRegular "1234567890"
  str <- getUserInput ("File name to read: " :: Text)
  putStrLn str
  fileContent <- readFileContent str
  putStrLn $ case fileContent of
    Left l -> l
    Right r -> r
  divisionResult <- tryDivide 10 0
  putStrLn $ case divisionResult of
    Left l -> l
    Right r -> show r
  twoLines <- getTwoLines ("First: " :: Text) ("Second: " :: Text)
  putStrLn $ unpack twoLines
  print $ pepperInfo (item :: Poblano)
  print $ pepperInfo (item :: TrinidadScorpion)
  printf "%s %s: %s\n" (show TCP) (show $ Ip "127.0.0.1") (show $ Host "127.0.0.1")
  printf "%s\n" $ withLogin "Salut"
  printf "%s\n" $ hello "Bogdan"
  printf "%s\n" $ indicate "127.0.0.1"
  printf "%s\n" $ indicate "192.168.3.94"
  printf "%s\n" $ indicate ""
  printf "%i\n" (10 :: Int)
  printf "%s\n" $ show . isEmpty $ ""
  printf "%s\n" $ show $ isEmpty ".."
  printf "%s\n" $ showBool $ isEmpty ""
  printf "%i\n" $ sq (10 :: Int)
  printf "%i\n" $ (\x -> x * x) (10 :: Int)
  print [1 :: Int, 3 .. 10]
  print ("Hi, there" :: Text)
  print $ fst pair
  print $ snd pair
  print [toUpper c | c <- "http" :: String]
  print [toUpper c | c <- "bogdan" :: String, c /= 'o', c /= 'a']
  print $ map (toUpperCond "b") ("bogdan" :: String)
  print [TCP ..]
  print
    [ salut <> snd title <> " " <> snd nm <> "!"
      | nm <- names,
        title <- titles,
        fst title == fst nm,
        let salut = "Hi " :: Text
    ]
  print $
    show
      User
        { firstName = "Bogdan",
          lastName = "Pilkevich",
          email = "trueouter@live.com",
          Utils.User.id = 1,
          account = 1,
          yearOfBirth = "1977" :: Text
        }
  where
    sq x = x * x
    toUpperCond (str :: String) (x :: Char) = if x `elem` str then toUpper x else x
    pair = ("Hi" :: Text, "There" :: Text)
    names = [(True, "Bogdan" :: Text), (False, "Irina")]
    titles = [(True, "Mr." :: Text), (False, "Ms.")]
