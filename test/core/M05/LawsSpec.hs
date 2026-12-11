-- | Module 5, exercise 2: the applicative laws, checked with the mini-QuickCheck.
module M05.LawsSpec (tests) where

import Testing.Runner

tests :: [TestGroup]
tests = []

-- Applicative Laws
-- Identity: pure id <*> v == v
identityLaw :: (Eq (f a), Applicative f) => f a -> Bool
identityLaw v = (pure id <*> v) == v

-- Composition: pure (.) <*> u <*> v <*> w == u <*> (v <*> w)
compositionLaw :: (Eq (f c), Applicative f) => f (b -> c) -> f (a -> b) -> f a -> Bool
compositionLaw u v w =
  (pure (.) <*> u <*> v <*> w) == (u <*> (v <*> w))

-- Homomorphism: pure f <*> pure x == pure (f x)
newtype Id a = Id a deriving (Eq, Show)

instance Functor Id where
  fmap f (Id a) = Id $ f a

instance Applicative Id where
  pure = Id

  (<*>) (Id f) (Id a) = Id $ f a

id' :: a -> Id a
id' = pure

homomorphismLaw :: (Eq b) => (a -> b) -> a -> Bool
homomorphismLaw f a =
  (id' f <*> id' a) == (id' $ f a)

-- Interchange: u <*> pure y == pure ($ y) <*> u
interchangeLaw :: (Eq (f b), Applicative f) => f (a -> b) -> a -> Bool
interchangeLaw u y =
  (u <*> pure y) == (pure ($ y) <*> u)
