{-# LANGUAGE OverloadedStrings #-}

module Day06 where

import           Data.Char            (digitToInt)
import           Data.List            (foldl1', sortOn, transpose)
import           Data.Maybe           (isJust, isNothing)
import           Data.Text            (Text)
import qualified Data.Text            as Txt
import qualified Data.Text.IO         as Txt.IO
import           Data.Void            (Void)
import           Helpers
import           Text.Megaparsec
import           Text.Megaparsec.Char

-- ANCHOR: opType
data Operation = Mul | Add deriving (Show, Eq)

runOp :: (Num a) => Operation -> a -> a -> a
runOp Add = (+)
runOp Mul = (*)
-- ANCHOR_END: opType

-- ANCHOR: NumCell
type NumCell = Maybe Int
type NumRow = [NumCell]
type NumBoard = [[NumCell]]
-- ANCHOR_END: NumCell

-- ANCHOR: opLineParser
operationParser :: Parser Operation
operationParser = (Mul <$ char '*') <|> (Add <$ char '+')

spaceCountParser :: Parser Int
spaceCountParser = Txt.length <$> takeWhileP (Just "space") (== ' ')

opLineParser :: Parser [(Operation, Int)]
opLineParser = some $ do
  op <- operationParser
  spaces <- spaceCountParser
  isLast <- atEnd
  return (op, spaces + if isLast then 1 else 0)
-- ANCHOR_END: opLineParser

-- ANCHOR: bodyParser
numParser :: Parser NumCell
numParser = (digit <|> blank) <?> "digit or space"
 where
  digit = Just . digitToInt <$> digitChar
  blank = Nothing <$ char ' '

numRowParser :: Int -> Parser NumRow
numRowParser length = count length numParser

bodyLineParser :: [Int] -> Parser [NumRow]
bodyLineParser [] = pure []
bodyLineParser (n : ns) = (:) <$> numRowParser n <*> traverse f ns
 where
  f m = char ' ' *> numRowParser m

bodyParser :: [(Operation, Int)] -> Parser [(Operation, NumBoard)]
bodyParser footer = do
  lines <- bodyLineParser lengths `sepEndBy` newline
  return $ zip ops $ Data.List.transpose lines
 where
  ops = map fst footer
  lengths = map snd footer
-- ANCHOR_END: bodyParser

-- ANCHOR: withFooter
splitLastLine :: Text -> (Text, Text)
splitLastLine input = (body, footer)
 where
  lines = Txt.lines input
  footer = last lines
  body = Txt.unlines (init lines)

runAt :: Int -> Text -> Parser a -> Parser a
runAt offset text p = do
  setOffset offset
  setInput text
  p

withFooter :: Parser a -> (a -> Parser b) -> Parser b
withFooter footerParser makeBodyParser = do
  -- Get initial offset and full (remaining) input:
  start <- getOffset
  input <- getInput
  -- Split input & get important positions:
  let (bodyTxt, footerTxt) = splitLastLine input
      footerStart = start + Txt.length bodyTxt
      end = start + Txt.length input
  -- Perform footer parser:
  footer <- runAt footerStart footerTxt footerParser
  -- Perform body parser:
  body <- runAt start bodyTxt (makeBodyParser footer <* eof)
  -- Set the state to "fully done"
  -- (kinda useless since we do not intend to run another parser after)
  runAt end "" (pure body)
-- ANCHOR_END: withFooter

-- ANCHOR: input
inputParser :: Parser [(Operation, NumBoard)]
inputParser = withFooter opLineParser bodyParser

readInput :: IO [(Operation, NumBoard)]
readInput = parseFile inputParser "./input/Day06.txt"
-- ANCHOR_END: input

-- ANCHOR: solution
rowToNum :: NumRow -> Integer
rowToNum =
  sum
    . zipWith (\a b -> 10 ^ a * fromCell b) [0 ..]
    . reverse
    . filter isJust
 where
  fromCell (Just a) = fromIntegral a --  "Nothing" is filtered out

solveBoard :: Operation -> NumBoard -> Integer
solveBoard op numBoard = Data.List.foldl1' (runOp op) $ map rowToNum numBoard

solution1 :: IO Integer
solution1 = sum . map (uncurry solveBoard) <$> readInput

solveBoard2 :: Operation -> NumBoard -> Integer
solveBoard2 op numBoard = solveBoard op $ Data.List.transpose numBoard

solution2 :: IO Integer
solution2 = sum . map (uncurry solveBoard2) <$> readInput
-- ANCHOR_END: solution
