module Day08 where


import           Control.Monad.ST           (ST, runST)
import           Data.List                  (sort, sortBy, sortOn)
import qualified Data.Map                   as Map
import qualified Data.Ord
import           Helpers                    (Parser, parseFile)
import           STUnionFind                (STUnionFind, both, getSizes, newUF,
                                             onBothVia, union)
import           Text.Megaparsec            (sepBy1, sepEndBy1)
import           Text.Megaparsec.Char       (char, newline)
import           Text.Megaparsec.Char.Lexer (decimal)

data Pos = Pos !Int !Int !Int deriving (Show, Eq)
data Junction = Junction {getId :: Int, getPos :: Pos} deriving (Show)


posParser :: Parser Pos
posParser = Pos <$> decimal <* char ',' <*> decimal <* char ',' <*> decimal

inputParser :: Parser [Junction]
inputParser = zipWith Junction [0..] <$> posParser `sepEndBy1` newline

readInput :: IO [Junction]
readInput = parseFile inputParser "./input/Day08.txt"

distanceSq :: Pos -> Pos -> Int
distanceSq j1 j2 = dist2
  where
    dist2 = (x1 - x2)^2 + (y1 - y2)^2 + (z1 - z2)^2
    Pos x1 y1 z1 = j1
    Pos x2 y2 z2 = j2

makePairs :: [a] -> [(a, a)]
makePairs []     = []
makePairs (x:xs) = [(x, y) | y <- xs] ++ makePairs xs

makeSortedJunctionPairs :: [Junction] -> [(Junction, Junction)]
makeSortedJunctionPairs junctions = sortOn (distanceSq `onBothVia` getPos) $ makePairs junctions

unionJunctions :: STUnionFind s -> (Junction, Junction) -> ST s Bool
unionJunctions uf = union uf `onBothVia` getId

joinKClosest :: STUnionFind s -> Int -> [Junction] -> ST s ()
joinKClosest uf k junctions = joinClosest' uf k $ makeSortedJunctionPairs  junctions
  where
    joinClosest' :: STUnionFind s -> Int -> [(Junction, Junction)] -> ST s ()
    joinClosest' _ 0 _       = pure () -- Did all joins
    joinClosest' _ _ []      = pure () -- No more junctions
    joinClosest' uf k (p:ps) = unionJunctions uf p *> joinClosest' uf (k-1) ps

getLastJoin :: [Junction] -> ST s (Junction, Junction)
getLastJoin junctions = do
  uf <- newUF $ length junctions
  getLastJoin' uf $ makeSortedJunctionPairs junctions
  where
    getLastJoin' :: STUnionFind s -> [(Junction, Junction)] -> ST s (Junction, Junction)
    getLastJoin' _ []      = error "Need at least two junctions to get the last join."
    getLastJoin' _ [p]     = return p
    getLastJoin' uf (p:ps) = do
      didUnion <- unionJunctions uf p
      nbClasses <- Map.size <$> getSizes uf
      if nbClasses == 1
        then return p
        else getLastJoin' uf ps


solution1 :: IO Int
solution1 = do -- IO
  input <- readInput
  return $ runST $ do -- ST
    uf <- newUF (length input)
    joinKClosest uf 1000 input
    sizes <- getSizes uf
    return $ product $ take 3 $ sortOn Data.Ord.Down (map snd $ Map.toList sizes)

solution2 :: IO Int
solution2 = do -- IO
  input <- readInput
  return $ runST $ do -- ST
    lastJoin <- getLastJoin input
    return $ uncurry (*) $ both (xCoord . getPos) lastJoin
  where
    xCoord (Pos x _ _) = x





