-- | Module 5, exercise 1: ZipList by hand, and tests of the module 4 applicatives.
module M05.Applicatives (Zip (..)) where

import Testing.Check (Arbitrary (..))

newtype Zip a = Zip [a]
  deriving (Eq, Show)

emit :: a -> [a]
emit a = a : emit a

instance Functor Zip where
  fmap f (Zip as) = Zip $ f <$> as

instance Applicative Zip where
  pure = Zip . emit

  (<*>) (Zip fs) (Zip as) = Zip $ (\(f, a) -> f a) <$> zip fs as

instance (Arbitrary a) => Arbitrary (Zip a) where
  arbitrary = Zip <$> arbitrary
