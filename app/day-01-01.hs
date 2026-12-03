import Data.List (sortBy)

data HistBin = HistBin { bin :: Int, count :: Int }

-- Finds three most frequent elements in the list by building
-- a histogram and sorting by count.
threeMostFrequent :: [Int] -> [Int]
threeMostFrequent xs = map bin (take 3 (sortBy compareHistBinAsc (buildHistogram xs)))

-- For the second task we need to find three least frequent elements
threeLeastFrequent :: [Int] -> [Int]
threeLeastFrequent xs = map bin (take 3 (sortBy compareHistBinDesc (buildHistogram xs)))

buildHistogram :: [Int] -> [HistBin]
buildHistogram xs = helper xs []
  where
    helper [] res = res
    helper list@(y:ys) res
      | y `elemHist` res = helper ys res
      | otherwise        = helper ys ((HistBin y (countOccurrences y list)) : res)

elemHist :: Int -> [HistBin] -> Bool
elemHist _ [] = False
elemHist a (x:xs)
  | bin x == a  = True
  | otherwise   = elemHist a xs

countOccurrences :: Int -> [Int] -> Int
countOccurrences _ [] = 0
countOccurrences n (x:xs)
  | x == n    = 1 + countOccurrences n xs
  | otherwise = countOccurrences n xs

compareHistBinAsc :: HistBin -> HistBin -> Ordering
compareHistBinAsc a b = compare (count b) (count a)

compareHistBinDesc :: HistBin -> HistBin -> Ordering
compareHistBinDesc a b = compare (count a) (count b)

main :: IO ()
main = do
  contents <- getContents
  let input = map read (lines contents) :: [Int]
  -- The answer is a product of the 3 most frequent elemets
  print (product (threeMostFrequent input))
  print (product (threeLeastFrequent input))
