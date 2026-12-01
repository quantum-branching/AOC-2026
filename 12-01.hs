main :: IO ()

count :: Eq a => a -> [a] -> Int
count x xs = length (filter (== x) xs)

readInts :: FilePath -> IO [Int]
readInts path = do
    contents <- readFile path
    return (map read (lines contents))

main = do
  let x = [1, 2, 5, 2, 3]
  let y = count 2 x
  print y
