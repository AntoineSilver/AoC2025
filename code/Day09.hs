{-# LANGUAGE DuplicateRecordFields #-}

module Day09 where

import           Helpers                    (Parser, parseFile)
import           Text.Megaparsec            (sepBy1, sepEndBy1)
import           Text.Megaparsec.Char       (char, newline)
import           Text.Megaparsec.Char.Lexer (decimal)

data Point = Point {x :: !Integer, y :: !Integer}
  deriving (Show, Eq)

data Line = HLine {y :: !Integer, xMin :: !Integer, xMax :: !Integer} | VLine {x :: !Integer, yMin :: !Integer, yMax :: !Integer}
  deriving (Show, Eq)

data Rectangle = Rectangle {xMin :: !Integer, xMax :: !Integer, yMin :: !Integer, yMax :: !Integer }
  deriving (Show, Eq)

--

posParser :: Parser Point
posParser = Point <$> decimal <* char ',' <*> decimal

inputParser :: Parser [Point]
inputParser = posParser `sepEndBy1` newline

readInput :: IO [Point]
readInput = parseFile inputParser "./input/Day09.txt"

--

rectangle :: Point -> Point -> Rectangle
rectangle p1 p2 = Rectangle {
    xMin = min x1 x2,
    xMax = max x1 x2,
    yMin = min y1 y2,
    yMax = max y1 y2}
  where
    Point {x = x1, y = y1} =  p1
    Point {x = x2, y = y2} =  p2

area :: Rectangle -> Integer
area Rectangle {xMin = x1, xMax = x2, yMin = y1, yMax =  y2}
  = (abs(x2 - x1) + 1) * (abs(y2 - y1) + 1)

line :: Point -> Point -> Line
line p1 p2
  | x1 == x2  = VLine {x = x1, yMin = min y1 y2, yMax = max y1 y2}
  | y1 == y2  = HLine {y = y1, xMin = min x1 x2, xMax = max x1 x2}
  | otherwise = error "Can only form horizontal and vertical lines."
  where
    Point {x = x1, y = y1} =  p1
    Point {x = x2, y = y2} =  p2


intersects :: Line -> Rectangle -> Bool
intersects (HLine y x1 x2) (Rectangle x1' x2' y1' y2')
  = (y1' < y) && (y < y2')
    && (x1 < x2') && (x2 > x1')
intersects (VLine x y1 y2) (Rectangle x1' x2' y1' y2')
  = (x1' < x) && (x < x2')
    && (y1 < y2') && (y2 > y1')

--

makeLines :: [Point] -> [Line]
makeLines []     = []
makeLines (p:ps) = zipWith line (p:ps) (ps ++ [p])

makePairs :: [a] -> [(a, a)]
makePairs []     = []
makePairs (x:xs) = [(x, y) | y <- xs] ++ makePairs xs

makeRectangles :: [Point] -> [Rectangle]
makeRectangles = map (uncurry rectangle) . makePairs

--

getMaxArea :: [Point] -> Integer
getMaxArea = maximum . map area . makeRectangles

getMaxValidArea :: [Point] -> Integer
getMaxValidArea ps = maximum $ map area $ filter isValid $ makeRectangles ps
  where
    -- Too slow? O(n^3)?
    lines = makeLines ps
    isValid rect = not $ any (`intersects` rect) lines

solution1 :: IO Integer
solution1 = getMaxArea <$> readInput

-- Hack: We don't check for concave rectangles…
solution2 :: IO Integer
solution2 = getMaxValidArea <$> readInput

