-- | Module 5, exercise 2: the applicative laws, checked with the mini-QuickCheck.
module M05.LawsSpec (tests) where

import M04.Functors (Pair, Reader (..), runReader)
import M05.Applicatives (Zip (..))
import Testing.Check
import Testing.Function
import Testing.Generators
import Testing.Runner

type Comp f a = f a -> f a -> Bool

tests :: [TestGroup]
tests =
  [ resultLaws
  , pairLaws
  , maybeLaws
  , listLaws
  , zipLaws
  , readerLaws
  , truncatedLaws
  , validationLaws
  ]

fs :: Gen (Function Small Small)
fs = arbitrary

ffs :: Gen (Function Small (Function Small Small))
ffs = arbitrary

smalls :: Gen Small
smalls = arbitrary

-- Applicative Laws
-- Identity: pure id <*> v == v
identityLaw :: (Applicative f) => Comp f a -> f a -> Bool
identityLaw eq v = (pure id <*> v) `eq` v

-- Composition: pure (.) <*> u <*> v <*> w == u <*> (v <*> w)
compositionLaw :: (Applicative f) => Comp f c -> f (b -> c) -> f (a -> b) -> f a -> Bool
compositionLaw eq u v w =
  (pure (.) <*> u <*> v <*> w) `eq` (u <*> (v <*> w))

-- Homomorphism: pure f <*> pure x == pure (f x)
homomorphismLaw :: (Applicative f) => Comp f b -> (a -> b) -> a -> Bool
homomorphismLaw eq f a = (pure f <*> pure a) `eq` pure (f a)

-- Interchange: u <*> pure y == pure ($ y) <*> u
interchangeLaw :: (Applicative f) => Comp f b -> f (a -> b) -> a -> Bool
interchangeLaw eq u y =
  (u <*> pure y) `eq` (pure ($ y) <*> u)

-- Functor agreement: fmap f x == pure f <*> x
fmapLaw :: (Applicative f) => Comp f b -> (a -> b) -> f a -> Bool
fmapLaw eq f x = (f <$> x) `eq` (pure f <*> x)

-- Test Results
forAllComp ::
  forall f.
  ( Show (f Small)
  , Show (f (Function Small Small))
  , Arbitrary (f (Function Small Small))
  , Applicative f
  ) =>
  String -> Comp f Small -> Gen (f Small) -> TestResult
forAllComp name eq gfa =
  forAll
    name
    (tuple3Gen ffs' ffs' gfa)
    $ \(ff, fg, fa) -> compositionLaw eq (apply <$> ff) (apply <$> fg) fa
  where
    ffs' = arbitrary :: Gen (f (Function Small Small))

forAllHomo :: (Applicative f) => String -> Comp f Small -> TestResult
forAllHomo name eq =
  forAll name (pair fs smalls) $
    \(f, a) -> homomorphismLaw eq (apply f) a

forAllInterchange ::
  forall f.
  ( Show (f (Function Small Small))
  , Arbitrary (f (Function Small Small))
  , Applicative f
  ) =>
  String -> Comp f Small -> TestResult
forAllInterchange name eq =
  forAll name (pair ffs' smalls) $
    \(ff, a) -> interchangeLaw eq (apply <$> ff) a
  where
    ffs' = arbitrary :: Gen (f (Function Small Small))

forAllFmap ::
  (Show (f Small), Applicative f) => String -> Comp f Small -> Gen (f Small) -> TestResult
forAllFmap name eq gfa =
  forAll name (pair fs gfa) $
    \(f, fa) -> fmapLaw eq (apply f) fa

-- Test Groups
applicativeLawsOf ::
  ( Show (f Small)
  , Show (f (Function Small Small))
  , Arbitrary (f (Function Small Small))
  , Applicative f
  ) =>
  String -> Comp f Small -> Gen (f Small) -> TestGroup
applicativeLawsOf name eq gfa =
  group
    name
    [ forAll "identity" gfa $ identityLaw eq
    , forAllComp "composition" eq gfa
    , forAllHomo "homomorphism" eq
    , forAllInterchange "interchange" eq
    , forAllFmap "fmap" eq gfa
    ]

resultLaws :: TestGroup
resultLaws = applicativeLawsOf "Result: Applicative Laws" (==) ((fmap fromInt) <$> results)

pairLaws :: TestGroup
pairLaws = applicativeLawsOf "Pair: Applicative Laws" (==) (arbitrary :: Gen (Pair [Small] Small))

maybeLaws :: TestGroup
maybeLaws = applicativeLawsOf "Maybe: Applicative Laws" (==) ((fmap fromInt) <$> maybes)

listLaws :: TestGroup
listLaws = applicativeLawsOf "List: Applicative Laws" (==) ((fmap fromInt) <$> lists)

zipEq :: (Eq a) => Zip a -> Zip a -> Bool
zipEq = \(Zip l) (Zip r) -> take 10 l == take 10 r

zipLaws :: TestGroup
zipLaws = applicativeLawsOf "Zip: Applicative Laws" zipEq (arbitrary :: Gen (Zip Small))

readerEq :: (Eq a) => r -> Reader r a -> Reader r a -> Bool
readerEq = \env r1 r2 -> runReader r1 env == runReader r2 env

readerLaws :: TestGroup
readerLaws =
  group
    "Reader: Applicative Laws"
    [ forAll "identity" (pair smalls fs) $ \(r, f) -> identityLaw (readerEq r) $ toReader f
    , forAll "homomorphism" (tuple3Gen smalls fs smalls) $ \(r, f, a) -> homomorphismLaw (readerEq r) (apply f) a
    , forAll "composition" (tuple4Gen smalls ffs ffs fs) $ \(r, ff, fg, h) -> compositionLaw (readerEq r) (apply <$> toReader ff) (apply <$> toReader fg) (toReader h)
    , forAll "interchange" (tuple3Gen smalls ffs smalls) $ \(r, ff, a) -> interchangeLaw (readerEq r) (apply <$> toReader ff) a
    , forAll "fmap" (tuple3Gen smalls fs fs) $ \(r, f, g) -> fmapLaw (readerEq r) (apply f) (toReader g)
    ]

validationLaws :: TestGroup
validationLaws = applicativeLawsOf "Validation: Applicative Laws" (==) ((fmap fromInt) <$> validations)

-- | 'Zip' with the tempting finite 'pure': it type checks, but zipping stops at
-- the shorter list, so every 'pure' cuts the result down to one element.
newtype Truncated a = Truncated [a]
  deriving (Eq, Show)

instance Functor Truncated where
  fmap f (Truncated as) = Truncated (f <$> as)

instance Applicative Truncated where
  pure a = Truncated [a]

  (<*>) (Truncated gs) (Truncated as) = Truncated (zipWith ($) gs as)

instance (Arbitrary a) => Arbitrary (Truncated a) where
  arbitrary = Truncated <$> arbitrary

-- | The checker's counterexamples (2026-12-16):
--
-- * identity: Seed 2, a list of 20 elements; @pure id <*> v@ keeps only the first.
-- * composition: Seed 2, with 20, 3 and 15 elements in u, v and w. The left side
--   starts from @pure (.)@ and keeps 1 element, the right side keeps 3.
-- * fmap: Seed 0, a list of 11 elements; 'fmap' keeps them all and
--   @pure f <*> x@ keeps 1.
truncatedLaws :: TestGroup
truncatedLaws =
  group
    "Truncated: lawless"
    [ assertEqual "breaks identity" True (hasFailed $ forAll "-" gfa $ identityLaw (==))
    , assertEqual "breaks composition" True (hasFailed $ forAllComp "-" (==) gfa)
    , assertEqual "breaks fmap" True (hasFailed $ forAllFmap "-" (==) gfa)
    , -- Both sides go through a 'pure', so both are cut to the same length.
      forAllHomo "keeps homomorphism" eq
    , forAllInterchange "keeps interchange" eq
    ]
  where
    gfa = arbitrary :: Gen (Truncated Small)

    eq :: Comp Truncated Small
    eq = (==)
