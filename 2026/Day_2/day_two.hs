import Data.List.Split (chunksOf)
import Debug.Trace (traceShowId)

numFields = 6

main = do
  contents <- readFile "input.txt"
  -- first star
  print 
    . sum
    . map (getDist numFields) . pairsFromZero
    . map toNum . filter (/= '\n') $ contents
  -- second star
  print . consumeOrdered 0 . countOccurences [] . map toNum . filter (/= '\n') $ contents

toNum :: Char -> Int
toNum x
  | x == 'r' = 0
  | x == 'o' = 1
  | x == 'y' = 2
  | x == 'g' = 3
  | x == 'b' = 4
  | x == 'v' = 5

pairsFromZero :: [Int] -> [(Int, Int)]
pairsFromZero (x:rest) = (0, x):map (\[x,y] -> (x,y)) (windowed 2 (x:rest))

windowed :: Int -> [a] -> [[a]]
windowed len [x] = []
windowed len (x:rest) = take len (x:rest) : windowed len rest

getDist :: Int -> (Int, Int) -> Int
getDist len (pos, target)
  | pos == target = len
  | otherwise = mod (target - pos) len

countOccurences :: [(Int, Int)] -> [Int] -> [(Int, Int)]
countOccurences current [] = current
countOccurences current (x:rest) = countOccurences (insert x current) rest
  where 
    insert x ((eId, eOcc):rest)
      | eId == x = (eId, eOcc + 1):rest
      | otherwise = (eId, eOcc):insert x rest
    insert id [] = [(x, 1)]

consumeOrdered :: Int -> [(Int, Int)] -> Int
consumeOrdered _ [] = 0
consumeOrdered pos rs =
  let
    (pos1, count1, rs1) = stepOne pos rs
    (pos2, count2, rs2) = stepTwo pos1 rs1
  in count1 + count2 + consumeOrdered pos2 rs2

stepOne :: Int -> [(Int, Int)] -> (Int, Int, [(Int, Int)])
stepOne pos rs = (pos, numFields * getSnd pos rs, dropAll pos rs)

stepTwo :: Int -> [(Int, Int)] -> (Int, Int, [(Int, Int)])
stepTwo pos [] = (pos, 0, [])
stepTwo pos rs = (next, getDist numFields (pos, next), dropOne next rs)
  where next = nextOptimal pos rs

nextOptimal :: Int -> [(Int, Int)] -> Int
nextOptimal _ [(i,_)] = i
nextOptimal pos ((i,_):rs) =
  let
    rec = nextOptimal pos rs
    recDist = getDist numFields (pos, rec)
    currDist = getDist numFields (pos, i)
  in if recDist > currDist
  then rec
  else i

dropOne :: Int -> [(Int, Int)] -> [(Int, Int)]
dropOne x ((i,n):rs)
  | x == i && n <= 1 = rs
  | x == i = (i,n-1):rs
  | otherwise = dropOne x rs

dropAll :: Int -> [(Int, Int)] -> [(Int, Int)]
dropAll x = filter $ (/= x) . fst

getSnd :: Int -> [(Int, Int)] -> Int
getSnd x [] = 0
getSnd x ((i,n):rs)
  | x == i = n
  | otherwise = getSnd x rs
