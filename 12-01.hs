import qualified Data.Set as Set

import Data.Maybe (mapMaybe)
import Text.Read (readMaybe)

import System.Environment (getArgs)
import System.Exit (die)

count :: Eq a => a -> [a] -> Int
count x xs = length (filter (== x) xs)
count1 xs x = count x xs

readInts :: FilePath -> IO [Int]
readInts path = do
    contents <- readFile path
    return (mapMaybe readMaybe (lines contents))


uniquify :: Ord a => [a] -> [a]
uniquify = Set.toList . Set.fromList

distribution ls =
    let counts = map (count1 ls) (uniquify ls)
    in map (count1 counts) (uniquify counts)

hascount mincnt ls id = (count id ls) >= mincnt

main :: IO ()
main = do
    args <- getArgs
    case args of
        [filepath] -> do
            contents <- readInts filepath
            let dist = distribution contents
            let ids = (filter (hascount 6 contents) (uniquify contents))
            let product = foldr (*) 1 ids
            print product
        _ -> die "Program should take in exactly one file path"
