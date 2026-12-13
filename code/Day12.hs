{-# LANGUAGE OverloadedStrings #-}

module Day12 where


import           Data.Void                  (Void)

import           Day09                      (rectangle)
import           Helpers
import           Text.Megaparsec
import           Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L

-- Data types (to be improved)

type Shape = [[Bool]]


data Gift = Gift
  { giftId    :: Int
  , giftShape :: Shape
  } deriving (Show, Eq)

data Rectangle = Rectangle
  { rectWidth  :: Integer
  , rectHeight :: Integer
  } deriving (Show, Eq)

data Packing = Packing
  { packingRectangle :: Rectangle
  , packingCounts    :: [Integer]
  } deriving (Show, Eq)

data Input = Input
  { gifts    :: [Gift]
  , packings :: [Packing]
  } deriving (Show, Eq)


giftParser :: Parser Gift
giftParser = Gift <$> (L.decimal <* char ':' <* eol)
                 <*> (some shapeRowParser <* optional eol)

shapeRowParser :: Parser [Bool]
shapeRowParser = some ((False <$ char '.') <|> (True <$ char '#')) <* eol


packingParser :: Parser Packing
packingParser =
  Packing
    <$> (Rectangle <$> (L.decimal <* char 'x') <*> (L.decimal <* char ':'))
    <*> (hspace1 *> L.decimal `sepBy1` hspace1 <* optional eol)


inputParser :: Parser Input
inputParser =
  Input <$> some (try giftParser)
        <*> some packingParser
        <* eof

readInput = parseFile inputParser "./input/Day12.txt"


---

shapeArea :: Shape -> Integer
shapeArea = sum . map (fromIntegral . length . filter id)

giftArea :: Gift -> Integer
giftArea = shapeArea . giftShape

rectangleArea :: Rectangle -> Integer
rectangleArea (Rectangle x y) = x * y

giftMinArea :: [Gift] -> [Integer] -> Integer
giftMinArea gs cs = sum $ zipWith (\g c -> fromIntegral c * giftArea g) gs cs
  -- IMPROVE: better types for safer handeling

hasMinArea :: [Gift] -> Packing -> Bool
hasMinArea gs (Packing rect cs) = giftMinArea gs cs <= rectangleArea rect

solution1 = solve <$> readInput
  where
    solve (Input gs ps) = length $ filter (hasMinArea gs) ps
