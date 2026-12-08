-- | Module 4, exercise 4: an in-memory file system as a rose tree, queried with foldMap.
module M04.FileSystem (
  FileSystem,
  FileSystemMetrics,
  ValidFileSystem (..),
  Entry (..),
  example,
  emptyDir,
  dir,
  file,
  entrySize,
  totalSize,
  numberOfFiles,
  largestFile,
  hasEmptyFile,
  fileSystemMetrics,
  filePaths,
) where

import M03.Monoids (Any (..), Max (..), Sum (..))
import M04.Tree (Rose (..))
import Testing.Check (Arbitrary (..), Gen, andThen, constant, listUpTo, mapGen, oneOf, range)

-- Definitions
type FileSystem = Rose Entry

type FileSystemMetrics = (Int, Int, Maybe Entry, Bool)

newtype ValidFileSystem = ValidFileSystem FileSystem
  deriving (Show)

data Entry
  = Dir String
  | File String Int
  deriving (Eq, Show)

instance Arbitrary Entry where
  arbitrary =
    mapGen (== 0) (range 0 36)
      `andThen` \isEmpty ->
        if isEmpty
          then constant $ file' 0
          else
            range 1 50000
              `andThen` \n -> oneOf (dir' n) [file' n]
    where
      dir' = \n -> Dir $ "dir" ++ show n
      file' = \n -> File ("file" ++ show n ++ ".txt") n

validFileSystem :: Int -> Gen FileSystem
validFileSystem 0 = range 0 50 `andThen` \n -> oneOf (emptyDir) [file ("file" ++ show n ++ ".txt") n]
validFileSystem n =
  arbitrary `andThen` \entry ->
    case entry of
      d@(Dir _) ->
        listUpTo 5 (validFileSystem (n - 1))
          `andThen` \c -> constant $ Rose d c
      f@(File _ _) -> constant $ Rose f []

instance Arbitrary ValidFileSystem where
  arbitrary = mapGen ValidFileSystem (validFileSystem 5)

-- Constructors
emptyDir :: FileSystem
emptyDir = dir "empty_dir" []

dir :: String -> [Rose Entry] -> FileSystem
dir n c = Rose (Dir n) c

file :: String -> Int -> FileSystem
file n s = Rose (File n s) []

example :: FileSystem
example =
  dir
    "/"
    [ file "notes.md" 120
    , dir
        "src/"
        [ file "Main.hs" 800
        , file "Lib.hs" 2400
        ]
    , file "empty.txt" 0
    ]

entrySize :: Entry -> Int
entrySize (Dir _) = 0
entrySize (File _ s) = s

fileCount :: Entry -> Int
fileCount (Dir _) = 0
fileCount (File _ _) = 1

toMaybeMax :: Entry -> Maybe (Max (Int, String))
toMaybeMax (Dir _) = Nothing
toMaybeMax (File n s) = Just (Max (s, n))

fromMaybeMax :: Maybe (Max (Int, String)) -> Maybe Entry
fromMaybeMax Nothing = Nothing
fromMaybeMax (Just (Max (s, n))) = Just (File n s)

isEmptyFile :: Entry -> Bool
isEmptyFile (Dir _) = False
isEmptyFile (File _ s) = s == 0

summarize :: Entry -> (Sum Int, Sum Int, Maybe (Max (Int, String)), Any)
summarize e =
  ( Sum (entrySize e)
  , Sum (fileCount e)
  , toMaybeMax e
  , Any (isEmptyFile e)
  )

totalSize :: FileSystem -> Int
totalSize = getSum . foldMap (Sum . entrySize)

numberOfFiles :: FileSystem -> Int
numberOfFiles = getSum . foldMap (Sum . fileCount)

largestFile :: FileSystem -> Maybe Entry
largestFile = fromMaybeMax . foldMap toMaybeMax

hasEmptyFile :: FileSystem -> Bool
hasEmptyFile = getAny . foldMap (Any . isEmptyFile)

fileSystemMetrics :: FileSystem -> FileSystemMetrics
fileSystemMetrics =
  (\(Sum x, Sum y, me, Any b) -> (x, y, fromMaybeMax me, b)) . foldMap summarize

filePaths :: FileSystem -> [String]
filePaths = go ""
  where
    go :: String -> FileSystem -> [String]
    go p fs =
      case fs of
        Rose (Dir n) c -> foldMap (go $ p ++ n) c
        Rose (File n _) _ -> [p ++ n]
