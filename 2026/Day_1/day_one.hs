import Data.List (sortBy)
import Data.Ord
import Debug.Trace

main = do
  contents <- readFile "input.txt"
  -- first star
  print . product . getMostCommon 3 . map read . lines $ contents
  -- second star
  print . product . getLeastCommon 3 . map read . lines $ contents

getLeastCommon :: Int -> [Int] -> [Int]
getLeastCommon n = take n . map fst . sortBy (comparing snd) . countOccurences []

getMostCommon :: Int -> [Int] -> [Int]
getMostCommon n = take n . map fst . sortBy (comparing $ Down . snd) . countOccurences []

countOccurences :: [(Int, Int)] -> [Int] -> [(Int, Int)]
countOccurences current [] = current
countOccurences current (x:rest) = countOccurences (insert x current) rest
  where 
    insert x ((eId, eOcc):rest)
      | eId == x = (eId, eOcc + 1):rest
      | otherwise = (eId, eOcc):insert x rest
    insert id [] = [(x, 1)]

