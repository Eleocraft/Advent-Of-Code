import Data.Array.Unboxed (UArray, array, (!))
import Debug.Trace (trace, traceShowId)

main = do
  contents <- readFile "input.txt"
  let clines = lines contents
  let b = (innerLength clines, length clines)
  print . traverseMap b (0, 0) . parseMap $ clines

type Map = UArray (Int, Int) Bool

parseMap :: [String] -> Map
parseMap lines = array ((0, 0), (innerLength lines - 1, length lines - 1)) [
    ((x, y), v == '#') | ((x, y), v) <- parseLines 0 lines
  ]

innerLength (line:_) = length line

parseLines :: Int -> [String] -> [((Int, Int), Char)]
parseLines _ [] = []
parseLines y (line:rs) = zip (map (, y) [0..]) line ++ parseLines (y+1) rs

traverseMap :: (Int, Int) -> (Int, Int) -> Map -> Int
traverseMap (w, h) (x, y) map 
  | y >= h = 0
  | otherwise = traverseLine (w, h) (x, y) map + traverseMap (w, h) (x, y + 1) map

traverseLine :: (Int, Int) -> (Int, Int) -> Map -> Int
traverseLine (w, h) (x, y) map
  | x >= w = 0
  | otherwise = point + traverseLine (w, h) (x + 1, y) map
  where point = testPoint (w, h) (x, y) 1 map

testPoint :: (Int, Int) -> (Int, Int) -> Int -> Map -> Int
testPoint (w, h) p l map
  | not $ inBounds p l = 0
  | otherwise = testSquare map p l 0 + testPoint (w, h) p (l + 1) map
  where inBounds (x, y) l = x + l < w && y + l < h

-- first exersise
-- testSquare :: Map -> (Int, Int) -> Int -> Bool
-- testSquare map (x, y) l =
--   map ! (x + l, y) && map ! (x, y + l) && map ! (x + l, y + l)

testSquare :: Map -> (Int, Int) -> Int -> Int -> Int
testSquare map (x, y) l s
  | s >= l = 0
  | otherwise = (if check then 1 else 0) + testSquare map (x, y) l (s + 1)
  where check = map ! (x + s, y) && map ! (x + l, y + s) && map ! (x, y + l - s) && map ! (x + l - s, y + l)
