module STUnionFind where

import           Control.Monad.ST (ST)
import           Data.Array.ST    (MArray (getBounds), STUArray, getAssocs,
                                   newArray, readArray, writeArray)
import           Data.Function    (on)
import           Data.Map         (Map)
import qualified Data.Map         as Map


--- Helpers:


both :: (a -> b) -> (a, a) -> (b, b)
both f (x, y) = (,) (f x) (f y)

bothA :: (Applicative f) => (a -> f b) -> (a, a) -> f (b, b)
bothA f (x, y) = liftA2 (,) (f x) (f y)

onBothVia :: (b -> b -> c) -> (a -> b) -> (a, a) -> c
prod `onBothVia` f = uncurry prod . both f


-- Negative values represent roots and encode set sizes.
-- Non-negative values represent parent indices.
type STUnionFind s = STUArray s Int Int

newUF :: Int -> ST s (STUnionFind s)
newUF n
  | n <= 0    = error "Empty union-find not supported."
  | otherwise = newArray (0, n - 1) (-1)

isRoot :: STUnionFind s -> Int -> ST s Bool
isRoot uf idx = (<0) <$> readArray uf idx

getRoot :: STUnionFind s -> Int -> ST s Int
getRoot uf idx = do
  parent <- readArray uf idx
  if parent < 0
    then return idx
    else do
      root <- getRoot uf parent
      writeArray uf idx root
      return root

union :: STUnionFind s -> Int -> Int -> ST s Bool
union uf idx1 idx2 = do
  (root1, root2) <- bothA (getRoot uf) (idx1, idx2)

  if root1 == root2
    then return False
    else do
      (size1,size2) <- bothA (readArray uf) (root1, root2)

      let (parent, child) =
            if size1 <= size2
              then (root1, root2)
              else (root2, root1)

      writeArray uf child parent
      writeArray uf parent (size1 + size2)

      return True

equivalent :: STUnionFind s -> Int -> Int -> ST s Bool
equivalent uf = liftA2 (==) `on` getRoot uf

getSize :: STUnionFind s -> Int -> ST s Int
getSize uf idx = negate <$> (getRoot uf idx >>= readArray uf)

getSizes :: STUnionFind s -> ST s (Map Int Int)
getSizes uf = Map.fromList . map negateSize . filter hasNegSize <$> getAssocs uf
  where
    negateSize (idx, size) = (idx, -size)
    hasNegSize (idx, size) = size < 0
