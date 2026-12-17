-- | Module 5, exercise 3: Validation, an Applicative that accumulates errors.
module M05.Validation (
  Validation (..),
) where

import Testing.Check (Arbitrary (..), andThen, oneOf)

data Validation e a = Failure e | Success a
  deriving (Eq, Show)

instance Functor (Validation e) where
  fmap _ (Failure e) = Failure e
  fmap f (Success a) = Success $ f a

-- | There is no lawful 'Monad' to go with this instance. In @Failure e >>= k@
-- there is no value to give to @k@, so it never runs and the result can only be
-- @Failure e@. A monad's '<*>' must equal @ap@, which is built from '>>=', and
-- @ap (Failure e1) (Failure e2)@ stops at @Failure e1@: the second failure is
-- inside the @k@ that never ran. Here '<*>' gets both sides up front and gives
-- @Failure (e1 <> e2)@. Keeping only @e1@ would agree with @ap@, and that type
-- is 'Either'.
instance (Semigroup e) => Applicative (Validation e) where
  pure = Success

  (<*>) (Failure e1) (Failure e2) = Failure $ e1 <> e2
  (<*>) (Success f) v = f <$> v
  (<*>) (Failure e) _ = Failure e

instance (Arbitrary e, Arbitrary a) => Arbitrary (Validation e a) where
  arbitrary =
    arbitrary
      `andThen` \(e, a) -> oneOf (Failure e) [Success a]
