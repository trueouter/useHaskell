module Utils.Distance where

newtype Distance value = Distance value
  deriving (Show)

instance Functor Distance where
  fmap f (Distance x) = Distance (f x)

instance Applicative Distance where
  -- (<*>) (Distance f) dx = fmap f dx
  pure = Distance
  Distance f <*> dx = fmap f dx

-- fmap f (Distance x) = Distance (f x)
-- Distance f <*> Distance x = Distance (f x) – but since we already have fmap, we can write
-- Distance f <*> dx = fmap f dx.
-- --
-- f <$> x means “apply f to the value inside x and wrap the result back in the same context”.
-- f <$> x <*> y means “apply the binary function f to the values inside x and y and wrap the result”.
