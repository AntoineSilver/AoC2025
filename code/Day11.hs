{-# OPTIONS_GHC -Wno-x-partial #-}

module Day11 where

import           Control.Monad        (forM_)
import           Control.Monad.ST     (ST, runST)
import           Data.Array           (bounds, (!))
import           Data.Array.ST        (MArray (newArray), STArray, modifyArray,
                                       readArray, writeArray)
import           Data.Graph           (Graph, Vertex, graphFromEdges, topSort,
                                       vertices)
import           Data.List            (elemIndex, find, sortOn)
import           Data.Map             (valid)
import           Data.Massiv.Array    (modify)
import           Data.Maybe           (fromJust)
import           Helpers              (Parser, parseFile)
import           Text.Megaparsec      (sepBy1, sepEndBy1, some)
import           Text.Megaparsec.Char (char, letterChar, newline, space)

----

parseNode :: Parser (String, [String])
parseNode = (,) <$> some letterChar <* (char ':' <* space) <*> some letterChar `sepBy1` char ' '

parseInput :: Parser [(String, [String])]
parseInput = parseNode `sepEndBy1` newline

readInput :: IO [(String, [String])]
readInput = parseFile parseInput "./input/Day11.txt"

----

buildGraph :: [(String, [String])] -> (Graph, Vertex -> String, String -> Maybe Vertex)
buildGraph adj = (graph, fromVertex, toVertex)
  where
    (graph, fromVertex', toVertex) = graphFromEdges $ map (\(a,b) -> (a,a,b)) (("out",[]):adj)
    fromVertex = (\(_,x,_) -> x) . fromVertex'

countPaths :: Graph -> Vertex -> Vertex -> Integer
countPaths graph s t = runST $ do
  let (lo, hi) = bounds graph
  -- Take all vertices between s (included) and t (excluded)
  let vs = takeWhile (/= t) $ dropWhile (/= s) $ topSort graph
  -- Make STArray to map form vertex to the number of path to it.
  count <- newArray (lo, hi) 0 :: ST s (STArray s Vertex Integer)
  -- One path starts at s
  writeArray count s 1
  -- Propagate paths
  forM_ vs $ \v -> do
    cur <- readArray count v
    forM_ (graph ! v) $ \c -> do
      modifyArray count c (+cur)
  -- Return the number of paths that end at t
  readArray count t

countPathsVia :: Graph -> [Vertex] -> Integer
countPathsVia _ [] = error "Path needs at least two vertices"
countPathsVia _ [x] = error "Path needs at least two vertices"
countPathsVia graph vertices = product $ zipWith (countPaths graph) sorted (tail sorted)
  where
    order = topSort graph
    sorted = sortOn (\v -> fromJust $ elemIndex v order) vertices




solve1 :: [(String, [String])] -> Integer
solve1 adj = countPaths graph (fromJust $ toVertex "you") (fromJust $ toVertex "out")
  where (graph, fromVertex, toVertex) = buildGraph adj


solution1 :: IO Integer
solution1 = solve1 <$> readInput


solve2 :: [(String, [String])] -> Integer
solve2 adj = countPathsVia graph vs
  where
    (graph, fromVertex, toVertex) = buildGraph adj
    vs = map (fromJust . toVertex) ["svr", "fft", "dac", "out"]


solution2 :: IO Integer
solution2 = solve2 <$> readInput

test = [("you", ["aaa","bbb"]), ("aaa",["out"]), ("bbb",["out"])]
