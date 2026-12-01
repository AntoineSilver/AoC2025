{-# LANGUAGE DerivingVia       #-}
{-# LANGUAGE InstanceSigs      #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms   #-}
module Day07 where

import           Control.Monad        (forM_, join, when)
import           Control.Monad.ST     (ST, runST)
import           Data.Massiv.Array    (Array, Comp (..), Ix1, Ix2 (..), MArray,
                                       P, Prim, Sz (..))
import qualified Data.Massiv.Array    as A
import           Data.STRef           (STRef, modifySTRef, modifySTRef',
                                       newSTRef, readSTRef)
import           Data.Text            (Text)
import qualified Data.Text.IO         as Txt.IO
import           GHC.Num              (integerFromInt)
import           Helpers              (Parser, parseFile)
import           Text.Megaparsec
import           Text.Megaparsec.Char

-- ANCHOR: types
type Manifold = Array P Ix2 ManifoldCell
type MManifold s = MArray s P Ix2 ManifoldCell

newtype ManifoldCell = BeamN Int
  deriving (Eq, Prim) via Int

instance Show ManifoldCell where
  show :: ManifoldCell -> String
  show Empty     = "."
  show Splitter  = "^"
  show (BeamN n) = show n

pattern Empty :: ManifoldCell
pattern Empty = BeamN 0

pattern Splitter :: ManifoldCell
pattern Splitter = BeamN (-1)

pattern Beam :: ManifoldCell
pattern Beam = BeamN 1

beamValue :: Num a => ManifoldCell -> a
beamValue Splitter  = 0
beamValue (BeamN n) = fromIntegral n
-- ANCHOR_END: types

-- ANCHOR: parsing
cellParser :: Parser ManifoldCell
cellParser = (Empty <$ char '.')
            <|> (Splitter <$ char '^')
            <|> (Beam <$ char '|')
            <|> (Beam <$ char 'S')

manifoldParser :: Parser Manifold
manifoldParser = A.fromLists' Par <$> some cellParser `sepEndBy1` newline

readInput :: IO Manifold
readInput = parseFile manifoldParser "./input/Day07.txt"
-- ANCHOR_END: parsing

-- ANCHOR: propagate
propagate :: Manifold -> (Manifold, Integer)
propagate arr = runST $ do
  marr <- A.thawS arr -- Similar to newSTRef arr but for massiv arrays
  splitCountRef <- newSTRef 0

  -- We loop over the indices and combine their monadic action,
  -- i.e. the manipulations of `marr`, dropping the contained value.
  A.forM_ indices $ updateCell marr splitCountRef

  -- Extract the values form the refs & return them
  finalManifold <- A.freezeS marr -- Similar to readSTRef arr but for massiv arrays
  finalSplitCount <- readSTRef splitCountRef
  return (finalManifold, finalSplitCount)

  where
    -- We order the indices left to right and row by row
    -- the row-by-row order is important here since it allows the beam
    -- to propagate top to bottom. Massiv naturally orders indices this way
    -- so we only need to create a range object based on this ordering.
    indices = A.range Seq (1 :. 0) $ A.unSz $ A.size arr

    -- |Update a cell in a mutable manifold
    updateCell :: MManifold s -> STRef s Integer -> Ix2 -> ST s ()
    updateCell marr countRef (row :. col) = do
      cur <- A.readM marr (row :. col) -- readM: read a cell in a mutable array
      above <- A.readM marr ((row-1) :. col)
      let (BeamN aboveN) = above -- Get the beam value
      when (above /= Splitter && aboveN > 0) $ case cur of
          Splitter -> do
            modifySTRef' countRef (+1) -- Increment the counter
            increaseAt marr (row :. (col - 1)) aboveN
            increaseAt marr (row :. (col + 1)) aboveN
          _ -> increaseAt marr (row :. col) aboveN

    -- |Increase the intensity of the beam in a cell (pure function)
    increaseBeam :: ManifoldCell -> Int -> ManifoldCell
    increaseBeam Splitter _  = Splitter -- Splitters unaffected
    increaseBeam (BeamN m) n = BeamN (n + m)

    -- |Increase the intensity at a specific index (as a mutation)
    increaseAt :: MManifold s -> Ix2 -> Int -> ST s ()
    increaseAt marr idx n = A.modify_ marr (\x -> pure $ increaseBeam x n) idx
-- ANCHOR_END: propagate

-- ANCHOR: solution1
solution1 :: IO Integer
solution1 = snd . propagate <$> readInput
-- ANCHOR_END: solution1

-- ANCHOR: solution2
solution2 :: IO Integer
solution2 = lastRowSum  . fst . propagate <$> readInput
  where
    lastRow :: Manifold -> Array P Ix1 ManifoldCell
    lastRow arr = arr A.!> (rows - 1)
      where Sz (rows :. _) = A.size arr

    lastRowSum :: Manifold -> Integer
    lastRowSum = A.sum . A.map beamValue . lastRow
-- ANCHOR_END: solution2
