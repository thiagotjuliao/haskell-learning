-- | Tests for "M04.FileSystem". Each query is a 'foldMap' over the tree, so the
-- properties check it against the same question answered on 'toList' with
-- plain list functions, which share none of the query's monoids.
module M04.FileSystemSpec (tests) where

import Data.Foldable (toList)
import Data.List (isPrefixOf, isSuffixOf)
import M04.FileSystem
import M04.Tree (Rose (..))
import Testing.Check (Gen, arbitrary, forAll)
import Testing.Runner

tests :: [TestGroup]
tests = [examples, properties, pathExamples, pathProperties]

fileSystems :: Gen FileSystem
fileSystems = arbitrary

-- | Directories only: every query falls back to its monoid's identity.
noFiles :: FileSystem
noFiles = dir "/" [dir "src/" [], dir "docs/" []]

examples :: TestGroup
examples =
  group
    "FileSystem: examples"
    [ assertEqual "totalSize" 3320 (totalSize example)
    , assertEqual "numberOfFiles" 4 (numberOfFiles example)
    , assertEqual "largestFile" (Just (File "Lib.hs" 2400)) (largestFile example)
    , assertEqual "hasEmptyFile" True (hasEmptyFile example)
    , assertEqual
        "fileSystemMetrics"
        (3320, 4, Just (File "Lib.hs" 2400), True)
        (fileSystemMetrics example)
    , assertEqual "totalSize without files" 0 (totalSize noFiles)
    , assertEqual "numberOfFiles without files" 0 (numberOfFiles noFiles)
    , assertEqual "largestFile without files" Nothing (largestFile noFiles)
    , assertEqual "hasEmptyFile without files" False (hasEmptyFile noFiles)
    , assertEqual
        "hasEmptyFile without an empty file"
        False
        (hasEmptyFile (dir "/" [file "a.txt" 1, dir "src/" [file "b.txt" 2]]))
    ]

-- | The (size, name) of every file, in traversal order.
files :: FileSystem -> [(Int, String)]
files fs = [(s, n) | File n s <- toList fs]

largestOnList :: FileSystem -> Maybe Entry
largestOnList fs = case files fs of
  [] -> Nothing
  -- maximum is safe: the empty list was matched above.
  fs' -> let (s, n) = maximum fs' in Just (File n s)

properties :: TestGroup
properties =
  group
    "FileSystem: queries agree with toList"
    [ forAll "totalSize" fileSystems (\fs -> totalSize fs == sum (map fst (files fs)))
    , forAll "numberOfFiles" fileSystems (\fs -> numberOfFiles fs == length (files fs))
    , forAll "largestFile" fileSystems (\fs -> largestFile fs == largestOnList fs)
    , forAll "hasEmptyFile" fileSystems (\fs -> hasEmptyFile fs == any ((== 0) . fst) (files fs))
    , forAll
        "fileSystemMetrics is the four queries in one pass"
        fileSystems
        ( \fs ->
            fileSystemMetrics fs
              == (totalSize fs, numberOfFiles fs, largestFile fs, hasEmptyFile fs)
        )
    ]

validFileSystems :: Gen ValidFileSystem
validFileSystems = arbitrary

pathExamples :: TestGroup
pathExamples =
  group
    "FileSystem: filePaths examples"
    [ assertEqual
        "every file of the example, in traversal order"
        ["/notes.md", "/src/Main.hs", "/src/Lib.hs", "/empty.txt"]
        (filePaths example)
    , assertEqual
        "nested directories"
        ["/a/b/c.txt"]
        (filePaths (dir "/" [dir "a/" [dir "b/" [file "c.txt" 1]]]))
    , assertEqual "no files" [] (filePaths noFiles)
    , -- Rose Entry allows it; filePaths only descends into directories.
      assertEqual
        "a file's children are not listed"
        ["a.txt"]
        (filePaths (Rose (File "a.txt" 10) [file "b.txt" 20]))
    ]

-- | Only on valid trees: a file with children makes filePaths and the
-- foldMap queries disagree, as the last example shows.
pathProperties :: TestGroup
pathProperties =
  group
    "FileSystem: filePaths on valid trees"
    [ forAll
        "one path per file"
        validFileSystems
        (\(ValidFileSystem fs) -> length (filePaths fs) == numberOfFiles fs)
    , forAll
        "each path ends with its file's name, in traversal order"
        validFileSystems
        ( \(ValidFileSystem fs) ->
            and (zipWith isSuffixOf (map snd (files fs)) (filePaths fs))
        )
    , forAll
        "each path starts with the root's name"
        validFileSystems
        (\(ValidFileSystem fs) -> all (rootName fs `isPrefixOf`) (filePaths fs))
    ]
  where
    rootName (Rose (Dir n) _) = n
    rootName (Rose (File n _) _) = n
