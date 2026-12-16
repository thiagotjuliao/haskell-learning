module Testing.Function (Function (..), apply, functions) where

import Data.List (intercalate)
import Testing.Check (Arbitrary (..), Gen, listUpTo, pair)

data Function a b = Function [(a, b)] b
  deriving (Eq)

instance (Show a, Show b) => Show (Function a b) where
  show (Function table c) =
    "{"
      ++ intercalate ", " ([show a ++ " -> " ++ show b | (a, b) <- table] <> ["_ -> " ++ show c])
      ++ "}"

instance (Arbitrary a, Arbitrary b) => Arbitrary (Function a b) where
  arbitrary = functions arbitrary arbitrary

apply :: (Eq a) => Function a b -> a -> b
apply (Function table c) a =
  case lookup a table of
    Just b -> b
    Nothing -> c

functions :: Gen a -> Gen b -> Gen (Function a b)
functions ga gb = Function <$> listUpTo 10 (pair ga gb) <*> gb
