module Knapsack.GA (runGA) where

import Control.Monad.State.Strict (State, evalState, state)
import Data.List (minimumBy)
import Data.Ord (Down (..), comparing)
import Data.Ratio ((%))
import qualified Data.Vector as V
import Data.Vector.Unboxed ((//))
import qualified Data.Vector.Unboxed as U
import System.Random (StdGen, random, randomR)

import Knapsack.Types

type Chromosome = U.Vector Bool

type Population = V.Vector Chromosome

populationSize :: Int
populationSize = 100

stallLimit :: Int
stallLimit = 200

crossoverProbability :: Double
crossoverProbability = 0.8

mutationProbability :: Double
mutationProbability = 0.2

runGA :: Problem -> StdGen -> Result
runGA problem = evalState $ generate problem >>= runGA' problem 0 0 empty []
  where
    empty = U.replicate (length $ problemItems problem) False

generate :: Problem -> State StdGen Population
generate problem =
    V.replicateM populationSize $
        U.replicateM (length $ problemItems problem) $
            state random

runGA'
    :: Problem
    -> Generation
    -> Generation
    -> Chromosome
    -> [GenerationStats]
    -> Population
    -> State StdGen Result
runGA' problem generation bestFoundIn best history population
    | generation - bestFoundIn' >= stallLimit =
        return $
            Result
                { resSelected = U.toList $ U.findIndices id best'
                , resValue = value problem best'
                , resWeight = weight problem best'
                , resFoundIn = bestFoundIn'
                , resGenerations = generation
                , resHistory = reverse history'
                }
    | otherwise = do
        parents <- selection problem repaired
        offspring <- crossover parents
        mutated <- mutation offspring
        runGA' problem (generation + 1) bestFoundIn' best' history' mutated
  where
    repaired = V.map (repair problem) population
    values = V.map (value problem) repaired
    fittest = V.maximumOn (value problem) repaired
    hasImproved = value problem fittest > value problem best
    best' = if hasImproved then fittest else best
    bestFoundIn' = if hasImproved then generation else bestFoundIn
    mean = fromIntegral (V.sum values) / fromIntegral (V.length values)
    history' = stats : history
      where
        stats =
            GenerationStats
                { gsGeneration = generation
                , gsBest = V.maximum values
                , gsMean = mean
                , gsBestEver = value problem best'
                }

toItems :: Problem -> Chromosome -> [Item]
toItems problem chromosome =
    [item | (True, item) <- zip (U.toList chromosome) $ problemItems problem]

value :: Problem -> Chromosome -> Int
value problem = sum . map itemValue . toItems problem

weight :: Problem -> Chromosome -> Int
weight problem = sum . map itemWeight . toItems problem

repair :: Problem -> Chromosome -> Chromosome
repair problem chromosome
    | weight problem chromosome <= problemMaxWeight problem = chromosome
    | otherwise = repair problem $ chromosome // [(worst, False)]
  where
    worst = fst $ minimumBy (comparing byRatio) packed
    packed = filter isPacked $ zip [0 ..] $ problemItems problem
    isPacked (i, _) = chromosome U.! i
    byRatio (_, Item _ w v) = (v % w, Down w)

fitness :: Problem -> Chromosome -> Int
fitness problem chromosome = value problem chromosome + 1

selection :: Problem -> Population -> State StdGen Population
selection problem population = V.replicateM (V.length population) spin
  where
    wheel = V.scanl1 (+) $ V.map (fitness problem) population
    spin = do
        r <- state $ randomR (0, V.last wheel - 1)
        return $ population V.! V.length (V.takeWhile (<= r) wheel)

crossover :: Population -> State StdGen Population
crossover parents = V.fromList <$> crossPairs (V.toList parents)
  where
    crossPairs :: [Chromosome] -> State StdGen [Chromosome]
    crossPairs (mum : dad : rest) = do
        (child1, child2) <- crossPair mum dad
        children <- crossPairs rest
        return $ child1 : child2 : children
    crossPairs rest = return rest
    crossPair mum dad
        | U.length mum < 2 = return (mum, dad)
        | otherwise = do
            roll <- state random
            if roll < crossoverProbability
                then do
                    point <- state $ randomR (1, U.length mum - 1)
                    let (mumHead, mumTail) = U.splitAt point mum
                        (dadHead, dadTail) = U.splitAt point dad
                    return (mumHead <> dadTail, dadHead <> mumTail)
                else return (mum, dad)

mutation :: Population -> State StdGen Population
mutation = V.mapM mutate
  where
    mutate :: Chromosome -> State StdGen Chromosome
    mutate chromosome = do
        roll <- state random
        if roll < mutationProbability
            then do
                i <- state $ randomR (0, U.length chromosome - 1)
                return $ chromosome // [(i, not $ chromosome U.! i)]
            else return chromosome
