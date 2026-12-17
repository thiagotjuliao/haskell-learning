module Testing.Generators (
  results,
  pairs,
  maybes,
  lists,
  funcs,
  validations,
  wrapGen,
  wrapGenF,
  tuple3Gen,
  tuple4Gen,
  tuple5Gen,
  Small (..),
  fromInt,
  toReader,
) where

import M04.Functors (Pair, Reader (..), Result)
import M05.Validation (Validation)
import Testing.Check (Arbitrary (..), Gen, pair, range)
import Testing.Function (Function, apply, functions)

newtype Small = Small Int deriving (Eq, Show)

instance Arbitrary Small where
  arbitrary = Small <$> range (-5) 5

fromInt :: Int -> Small
fromInt n = Small $ wrap (-5) 5 n

toReader :: (Eq a) => Function a b -> Reader a b
toReader f = Reader $ apply f

wrap :: Int -> Int -> Int -> Int
wrap lo hi n = n `mod` (hi - lo + 1) + lo

wrapGen :: Int -> Int -> Gen Int -> Gen Int
wrapGen lo hi ga = wrap lo hi <$> ga

wrapGenF :: (Functor f) => Int -> Int -> Gen (f Int) -> Gen (f Int)
wrapGenF lo hi gfa = (\fa -> wrap lo hi <$> fa) <$> gfa

results :: Gen (Result Int Int)
results = arbitrary

pairs :: Gen (Pair Int Int)
pairs = arbitrary

maybes :: Gen (Maybe Int)
maybes = arbitrary

lists :: Gen [Int]
lists = arbitrary

validations :: Gen (Validation [Int] Int)
validations = arbitrary

funcs :: Gen (Function Int Int)
funcs = functions (range (-5) 5) (range (-5) 5)

tuple3 :: (a, b) -> c -> (a, b, c)
tuple3 (a, b) c = (a, b, c)

tuple4 :: (a, b) -> (c, d) -> (a, b, c, d)
tuple4 (a, b) (c, d) = (a, b, c, d)

tuple5 :: (a, b) -> (c, d) -> e -> (a, b, c, d, e)
tuple5 (a, b) (c, d) e = (a, b, c, d, e)

tuple3Gen :: Gen a -> Gen b -> Gen c -> Gen (a, b, c)
tuple3Gen ga gb gc = tuple3 <$> pair ga gb <*> gc

tuple4Gen :: Gen a -> Gen b -> Gen c -> Gen d -> Gen (a, b, c, d)
tuple4Gen ga gb gc gd = tuple4 <$> pair ga gb <*> pair gc gd

tuple5Gen :: Gen a -> Gen b -> Gen c -> Gen d -> Gen e -> Gen (a, b, c, d, e)
tuple5Gen ga gb gc gd ge = tuple5 <$> pair ga gb <*> pair gc gd <*> ge
