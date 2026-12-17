-- | Tests for "M05.Validation". The laws, in "M05.LawsSpec", also hold for an
-- applicative that keeps only the first error, or joins them backwards, so
-- accumulating in order is pinned here.
module M05.ValidationSpec (tests) where

import M05.Validation
import Testing.Check (Gen, andThen, forAll, listOf, oneOf, pair, range)
import Testing.Function (Function, apply)
import Testing.Generators (funcs, tuple3Gen)
import Testing.Runner

tests :: [TestGroup]
tests = [accumulates, agreesWithEither]

-- Generators
small :: Gen Int
small = range (-5) 5

errors :: Gen [Int]
errors = listOf small

-- | Both sides of a '<*>', never both failing: there 'Either' and 'Validation'
-- differ on purpose. Built that way instead of skipping the pairs that do not
-- apply, so every generated value is a real test.
atMostOneFailure :: Gen (Validation [Int] (Function Int Int), Validation [Int] Int)
atMostOneFailure =
  tuple3Gen funcs small errors `andThen` \(f, a, e) ->
    oneOf
      (Success f, Success a)
      [ (Failure e, Success a)
      , (Success f, Failure e)
      ]

toEither :: Validation e a -> Either e a
toEither (Failure e) = Left e
toEither (Success a) = Right a

-- Groups
accumulates :: TestGroup
accumulates =
  group
    "Validation: accumulates errors"
    [ forAll "two failures combine in order" (pair errors errors) $ \(e1, e2) ->
        (Failure e1 <*> Failure e2 :: Validation [Int] Int) == Failure (e1 <> e2)
    , assertEqual
        "a success in between does not stop it"
        (Failure ["a", "c"])
        ((,,) <$> failing "a" <*> Success (2 :: Int) <*> failing "c")
    , assertEqual
        "three successes"
        (Success (1, 2, 3) :: Validation [String] (Int, Int, Int))
        ((,,) <$> Success 1 <*> Success 2 <*> Success 3)
    ]
  where
    failing :: String -> Validation [String] Int
    failing e = Failure [e]

agreesWithEither :: TestGroup
agreesWithEither =
  group
    "Validation: agrees with Either when at most one side fails"
    [ forAll "<*>" atMostOneFailure $ \(vf, va) ->
        toEither (apply <$> vf <*> va) == (apply <$> toEither vf <*> toEither va)
    , forAll "pure" small $ \x ->
        toEither (pure x :: Validation [Int] Int) == pure x
    ]
