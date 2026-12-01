{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | Module 4, exercise 3: the functor laws, checked with the mini-QuickCheck.
module M04.LawsSpec (tests) where

import M04.Functors
import M04.Tree
import Testing.Check
import Testing.Function
import Testing.Runner

tests :: [TestGroup]
tests = [resultLaws, pairLaws, maybeLaws, listLaws, treeLaws, roseLaws, readerLaws, flippedLaws]

newtype Flipped a = Flipped (Rose a)
  deriving stock (Eq, Show)
  deriving newtype (Arbitrary)

instance Functor Flipped where
  fmap f (Flipped (Rose a children)) =
    Flipped (Rose (f a) (map (fmap f) (reverse children)))

-- Helpers
wrap :: Int -> Int -> Int -> Int
wrap lo hi n = n `mod` (hi - lo + 1) + lo

-- Generators
results :: Gen (Result Int Int)
results = arbitrary

pairs :: Gen (Pair Int Int)
pairs = arbitrary

maybes :: Gen (Maybe Int)
maybes = arbitrary

lists :: Gen [Int]
lists = arbitrary

-- Functor Laws
identity :: (Functor f, Eq (f a)) => f a -> Bool
identity fa = fmap id fa == fa

composition :: (Functor f, Eq (f c)) => (a -> b) -> (b -> c) -> f a -> Bool
composition g f fa = fmap f (fmap g fa) == fmap (f . g) fa

readerIdentity :: Function Int Int -> Int -> Bool
readerIdentity fun n =
  (runReader $ fmap id r) n == runReader r n
  where
    r = Reader (apply fun)

readerComposition :: Function Int Int -> Function Int Int -> Function Int Int -> Int -> Bool
readerComposition h g f n =
  runReader (fmap f' (fmap g' r)) n
    == runReader (fmap (f' . g') r) n
  where
    h' = apply h
    g' = apply g
    f' = apply f
    r = Reader h'

-- Test Results
forAllComp :: (Show (f Int), Functor f, Eq (f Int)) => String -> Gen (f Int) -> TestResult
forAllComp name ga =
  forAll
    name
    gfga
    (\(f, g, a) -> composition (apply f) (apply g) a)
  where
    fs :: Gen (Function Int Int)
    fs = functions (range (-5) 5) (range (-5) 5)

    ga' = mapGen (fmap (wrap (-5) 5)) ga
    gfga = mapGen (\((f, g), a) -> (f, g, a)) (pair (pair fs fs) ga')

-- Test Groups
functorLawsOf :: (Show (f Int), Functor f, Eq (f Int)) => String -> Gen (f Int) -> TestGroup
functorLawsOf name ga =
  group
    name
    [ forAll "identity" ga identity
    , forAllComp "composition" ga
    ]

resultLaws :: TestGroup
resultLaws = functorLawsOf "Result: Functor Laws" results

pairLaws :: TestGroup
pairLaws = functorLawsOf "Pair: Functor Laws" pairs

maybeLaws :: TestGroup
maybeLaws = functorLawsOf "Maybe: Functor Laws" maybes

listLaws :: TestGroup
listLaws = functorLawsOf "List: Functor Laws" lists

treeLaws :: TestGroup
treeLaws = functorLawsOf "Tree: Functor Laws" (arbitrary :: Gen (Tree Int))

roseLaws :: TestGroup
roseLaws = functorLawsOf "Rose: Functor Laws" (arbitrary :: Gen (Rose Int))

readerLaws :: TestGroup
readerLaws =
  group
    "Reader: Functor Laws"
    [ forAll "identity" (pair fs ga) (uncurry readerIdentity)
    , forAll
        "composition"
        (pair fs' ga)
        (uncurry $ uncurry $ uncurry readerComposition)
    ]
  where
    ga = mapGen (wrap (-5) 5) arbitrary
    fs = functions (range (-5) 5) (range (-5) 5)
    fs' = (pair (pair fs fs) fs)

-- | The checker's counterexamples (2026-12-01), both found on Seed 0, the
-- first value tried:
--
-- * identity: a root with five different children, so reversing them changes
--   the tree.
-- * composition: with f = {1 -> -4, _ -> 0} and a g that never returns 1,
--   f . g is the constant 0, yet the law still fails on a root with two
--   children, @Rose 5 [..4 children..]@ and @Rose (-3) [..2 children..]@.
--   Once mapped, every value is 0, but the two children differ in shape, so
--   reversing them once (right side) and twice (left side) disagree.
flippedLaws :: TestGroup
flippedLaws =
  group
    "Flipped Rose: lawless"
    [ assertEqual
        "breaks identity"
        True
        (hasFailed $ forAll "-" ga identity)
    , assertEqual
        "breaks composition"
        True
        (hasFailed $ forAllComp "-" ga)
    ]
  where
    ga = (arbitrary :: Gen (Flipped Int))
