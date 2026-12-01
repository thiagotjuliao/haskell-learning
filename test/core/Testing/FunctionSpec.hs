-- | Tests for "Testing.Function": 'apply' reads the table and falls back to
-- the default, 'show' lists both, and 'functions' builds tables from the
-- generators it is given.
module Testing.FunctionSpec (tests) where

import Testing.Check (Gen, constant, range, run)
import Testing.Function
import Testing.Random (mkSeed)
import Testing.Runner

tests :: [TestGroup]
tests = [applyTests, showTests, functionsTests]

-- | One value per seed, from 500 different seeds.
draws :: Gen a -> [a]
draws g = [fst (run g (mkSeed w)) | w <- [1 .. 500]]

table :: Function Int Int
table = Function [(1, 10), (2, 20)] 0

applyTests :: TestGroup
applyTests =
  group
    "Function: apply"
    [ assertEqual "a key in the table" 20 (apply table 2)
    , assertEqual "a key not in the table gives the default" 0 (apply table 3)
    , assertEqual
        "an empty table always gives the default"
        7
        (apply (Function [] 7 :: Function Int Int) 1)
    , -- lookup stops at the first match, so later entries for a key are dead.
      assertEqual
        "a repeated key uses its first entry"
        10
        (apply (Function [(1, 10), (1, 99)] 0 :: Function Int Int) 1)
    ]

showTests :: TestGroup
showTests =
  group
    "Function: show"
    [ assertEqual "the table, then the default" "{1 -> 10, 2 -> 20, _ -> 0}" (show table)
    , assertEqual
        "an empty table shows only the default"
        "{_ -> 7}"
        (show (Function [] 7 :: Function Int Int))
    ]

functionsTests :: TestGroup
functionsTests =
  group
    "Function: functions"
    [ assertEqual "tables have at most 10 entries" [] (filter (> 10) sizes)
    , assertEqual "empty and full tables both appear" (True, True) (0 `elem` sizes, 10 `elem` sizes)
    , assertEqual "keys come from the key generator" [] (filter (\k -> k < 0 || k > 3) keys)
    , assertEqual "outputs come from the value generator" [] (filter (/= 'x') outputs)
    ]
  where
    generated :: [Function Int Char]
    generated = draws (functions (range 0 3) (constant 'x'))
    sizes = [length t | Function t _ <- generated]
    keys = [k | Function t _ <- generated, (k, _) <- t]
    outputs = concat [c : map snd t | Function t c <- generated]
