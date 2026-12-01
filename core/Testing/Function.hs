module Testing.Function (Function (..), apply, functions) where

import Data.List (intercalate)
import Testing.Check (Gen, andThen, constant, listUpTo, pair)

data Function a b = Function [(a, b)] b
  deriving (Eq)

instance (Show a, Show b) => Show (Function a b) where
  show (Function table c) =
    "{"
      ++ intercalate ", " ([show a ++ " -> " ++ show b | (a, b) <- table] <> ["_ -> " ++ show c])
      ++ "}"

apply :: (Eq a) => Function a b -> a -> b
apply (Function table c) a =
  case lookup a table of
    Just b -> b
    Nothing -> c

functions :: Gen a -> Gen b -> Gen (Function a b)
functions ga gb =
  table `andThen` \t ->
    gb `andThen` \c ->
      constant (Function t c)
  where
    table = listUpTo 10 (pair ga gb)
