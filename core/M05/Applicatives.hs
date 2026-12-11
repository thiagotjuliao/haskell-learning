-- | Module 5, exercise 1: ZipList by hand, and tests of the module 4 applicatives.
module M05.Applicatives () where

newtype Zip a = Zip [a]
  deriving (Eq, Show)

emit :: a -> [a]
emit a = a : emit a

instance Functor Zip where
  fmap f (Zip as) = Zip $ f <$> as

instance Applicative Zip where
  pure = Zip . emit

  (<*>) (Zip fs) (Zip as) = Zip $ (\(f, a) -> f a) <$> zip fs as
