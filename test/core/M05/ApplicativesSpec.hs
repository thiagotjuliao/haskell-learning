-- | Tests for "M05.Applicatives": each hand-written applicative agrees with
-- its @base@ counterpart, after converting to it, as in "M04.FunctorsSpec".
-- Functions are generated as 'Function' tables so a failure can show them, and
-- values come from the tables' own range so the tables are actually hit.
module M05.ApplicativesSpec (tests) where

import Control.Applicative (ZipList (..))
import M04.Functors
import M05.Applicatives
import Testing.Check (Gen, andThen, arbitrary, forAll, listOf, oneOf, pair, range)
import Testing.Function (Function, apply, functions)
import Testing.Generators (funcs)
import Testing.Runner

tests :: [TestGroup]
tests = [result, pairGroup, reader, zipGroup]

-- Generators
small :: Gen Int
small = range (-5) 5

-- | Error or Value, like the 'Arbitrary' instance, but over a given generator.
resultOf :: Gen a -> Gen (Result Int a)
resultOf ga = pair arbitrary ga `andThen` \(e, a) -> oneOf (Error e) [Value a]

pairOf :: Gen a -> Gen (Pair [Int] a)
pairOf ga = Pair <$> listOf small <*> ga

unZip :: Zip a -> [a]
unZip (Zip as) = as

-- Groups
result :: TestGroup
result =
  group
    "Result: Applicative agrees with Either"
    [ forAll "<*>" (pair (resultOf funcs) (resultOf small)) $ \(rf, ra) ->
        toEither (fmap apply rf <*> ra) == (fmap apply (toEither rf) <*> toEither ra)
    , forAll "pure" small $ \x ->
        toEither (pure x :: Result Int Int) == pure x
    , -- The first error short-circuits; Validation (exercise 3) will differ here.
      assertEqual
        "the first Error wins"
        (Error "f")
        (Error "f" <*> (Error "a" :: Result String Int) :: Result String Int)
    ]

pairGroup :: TestGroup
pairGroup =
  group
    "Pair: Applicative agrees with (,)"
    [ forAll "<*>" (pair (pairOf funcs) (pairOf small)) $ \(pf, pa) ->
        toTuple (fmap apply pf <*> pa) == (fmap apply (toTuple pf) <*> toTuple pa)
    , forAll "pure" small $ \x ->
        toTuple (pure x :: Pair [Int] Int) == pure x
    , -- (<>) is not commutative, so this pins the order of the logs.
      assertEqual
        "the function's log comes first"
        (Pair "ab" (2 :: Int))
        (Pair "a" (+ 1) <*> Pair "b" 1)
    ]

-- | Functions have no 'Eq', so both sides are applied to a generated argument.
reader :: TestGroup
reader =
  group
    "Reader: Applicative agrees with (->) r"
    [ forAll "<*>" (pair (pair curried funcs) small) $ \((ff, g), r) ->
        let f = apply . apply ff
         in runReader (Reader f <*> Reader (apply g)) r == (f <*> apply g) r
    , forAll "pure" (pair small small) $ \(x, r) ->
        runReader (pure x) r == pure x r
    , assertEqual "both sides read the same r" 15 (runReader (Reader (+) <*> Reader double) 5)
    ]
  where
    curried :: Gen (Function Int (Function Int Int))
    curried = functions small funcs

    double :: Int -> Int
    double = (* 2)

-- | 'pure' is infinite for both, so it is only compared on a finite prefix.
zipGroup :: TestGroup
zipGroup =
  group
    "Zip: Applicative agrees with ZipList"
    [ forAll "<*>" (pair (listOf funcs) (listOf small)) $ \(fs, as) ->
        unZip (Zip (apply <$> fs) <*> Zip as)
          == getZipList (ZipList (apply <$> fs) <*> ZipList as)
    , forAll "pure, on a prefix" (pair (range 0 30) small) $ \(n, x) ->
        take n (unZip (pure x)) == take n (getZipList (pure x))
    , forAll "pure on one side keeps the other's length" (listOf small) $ \as ->
        unZip (pure (+ 1) <*> Zip as) == getZipList (pure (+ 1) <*> ZipList as)
    , assertEqual
        "the shorter list wins"
        (Zip [11, 40 :: Int])
        (Zip [(+ 1), (* 2)] <*> Zip [10, 20, 30])
    ]
