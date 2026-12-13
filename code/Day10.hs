{-# LANGUAGE OverloadedStrings #-}

module Day10 where

import           Data.List                       (transpose)
import qualified Data.Map                        as Map
import qualified Data.Massiv.Array               as M
import           Data.Maybe                      (fromJust)
import           Data.Scientific
import qualified Data.Text                       as Txt
import           Helpers                         (Parser, parseFile)
import           Numeric.Optimization.MIP        ((.<=.), (.==.), (.>=.))
import qualified Numeric.Optimization.MIP        as M
import           Numeric.Optimization.MIP.Solver (cbc, highs, solve)
import           Text.Megaparsec                 (sepBy1, sepEndBy1, some,
                                                  (<|>))
import           Text.Megaparsec.Char            (char, newline, space)
import           Text.Megaparsec.Char.Lexer      (decimal)

----

data Problem = Problem [Bool] [[Int]] [Int] deriving (Show, Eq)


parseTarget :: Parser [Bool]
parseTarget = char '[' *> some parseLamp <* char ']'
  where
    parseLamp :: Parser Bool
    parseLamp = (False <$ char '.') <|> (True <$ char '#')

parseButton :: Parser [Int]
parseButton = char '(' *> (decimal `sepBy1` char ',') <* char ')'

parseJoltage :: Parser [Int]
parseJoltage = char '{' *> (decimal `sepBy1` char ',') <* char '}'

parseProblem :: Parser Problem
parseProblem = Problem <$> parseTarget <* space <*> (parseButton `sepEndBy1` space) <*> parseJoltage

parseInput :: Parser [Problem]
parseInput = parseProblem `sepEndBy1` newline

readInput :: IO [Problem]
readInput = parseFile parseInput "./input/Day10.txt"

----

fromSparse ::  Int -> [Int] -> [Int]
fromSparse nb_bits xs = [fromEnum $ x `elem` xs | x <- [0..nb_bits-1]]


----

toILP1 :: (Ord c, Num c) => Problem -> M.Problem c
toILP1 (Problem target wiring_sparse _) = toILP' wiring $ map fromEnum target
  where
    wiring = map (fromSparse (length target)) wiring_sparse

    toILP' :: (Integral a, Integral b, Ord c, Num c) => [[a]] -> [b] -> M.Problem c
    toILP' wiring target = M.def {
      -- Objective: minimize sum of all presses
      M.objectiveFunction = M.def { M.objDir = M.OptMin, M.objExpr = sum xs},
      -- Constraints: reach required on/off
      M.constraints = zipWith3 mkContraint (transpose ws) ts ks,
      -- Domain: positive integer presses
      M.varDomains = Map.fromList $
        [(name, (M.IntegerVariable, (0, 1))) | name <- names]
        ++
        [(name, (M.IntegerVariable, (0, M.PosInf))) | name <- names_ks]
      }
      where
        -- Variables and constants:
        ts = map fromIntegral target
        ws = map (map fromIntegral) wiring
        names = [M.Var ("x" <> Txt.show i) | i <- [1..(length ws)]]
        xs = map M.varExpr names
        names_ks = [M.Var ("k" <> Txt.show i) | i <- [1..(length ts)]]
        ks = map M.varExpr names_ks
        -- Helper:
        mkContraint row t k = sum [x | (c,x) <- zip row xs, c /= 0] .==. (t + 2 * k)

solve1 :: Problem -> IO (M.Solution Scientific)
solve1 prob = do
  solve highs M.def (toILP1 prob)


solution1 :: IO Integer
solution1 = do
  probs <- readInput
  sols <- traverse solve1 probs
  return $ sum $ map (round . fromJust . M.solObjectiveValue) sols

----

toILP2 :: (Ord c, Num c) => Problem -> M.Problem c
toILP2 (Problem _ wiring_sparse target) = toILP' wiring target
  where
    wiring = map (fromSparse (length target)) wiring_sparse

    toILP' :: (Integral a, Integral b, Ord c, Num c) => [[a]] -> [b] -> M.Problem c
    toILP' wiring target = M.def {
      -- Objective: minimize sum of all presses
      M.objectiveFunction = M.def { M.objDir = M.OptMin, M.objExpr = sum xs},
      -- Constraints: reach required joltage
      M.constraints = zipWith mkContraint (transpose ws) ts,
      -- Domain: positive integer presses
      M.varDomains = Map.fromList [(name, (M.IntegerVariable, (0, M.PosInf))) | name <- names]}
      where
        -- Variables and constants:
        ts = map fromIntegral target
        ws = map (map fromIntegral) wiring
        names = [M.Var ("x" <> Txt.show i) | i <- [1..(length ws)]]
        xs = map M.varExpr names
        -- Helper:
        mkContraint row t = sum [c * x | (c,x) <- zip row xs, c /= 0] .==. t

solve2 :: Problem -> IO (M.Solution Scientific)
solve2 prob = do
  solve highs M.def (toILP2 prob)


solution2 :: IO Integer
solution2 = do
  probs <- readInput
  sols <- traverse solve2 probs
  return $ sum $ map (round . fromJust . M.solObjectiveValue) sols
