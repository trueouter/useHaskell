module Utils.Monads where

import Data.Char

numbersToDigits :: String -> [Int]
numbersToDigits numbers = numbers >>= toDigit
  where
    toDigit x = return $ digitToInt x

numbersToDigitsRegular :: String -> [Int]
numbersToDigitsRegular = map digitToInt
