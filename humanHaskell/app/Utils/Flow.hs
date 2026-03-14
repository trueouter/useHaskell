module Utils.Flow where

import Control.Exception

type Path = String

readFileContent :: Path -> IO (Either String String)
readFileContent path = do
  result <- try $ readFile path :: IO (Either SomeException String)

  return $ case result of
    Left exception -> Left $ "Error :" ++ show exception
    Right content -> Right content

tryDivide :: Int -> Int -> IO (Either String Int)
tryDivide x y = do
  result <- try $ evaluate $ x `div` y :: IO (Either SomeException Int)
  return $ case result of
    Left _ -> Left "N/A"
    Right z -> Right z
