module Knapsack.GA (runGA) where

import Control.Monad.State.Strict (State, evalState, state)
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import System.Random (StdGen, random)

import Knapsack.Types

type Chromosome = U.Vector Bool

type Population = V.Vector Chromosome

populationSize :: Int
populationSize = 100

runGA :: Problem -> StdGen -> Result
runGA problem = evalState $ generate problem >>= runGA' problem

generate :: Problem -> State StdGen Population
generate problem =
    V.replicateM populationSize $
        U.replicateM (length $ problemItems problem) $
            state random

runGA' :: Problem -> Population -> State StdGen Result
runGA' problem population = do
    let repaired = V.map (repair problem) population
    parents <- selection problem repaired
    offspring <- crossover parents
    mutated <- mutation offspring
    runGA' problem mutated

repair :: Problem -> Chromosome -> Chromosome
repair _ chromosome = chromosome -- TODO: implement

selection :: Problem -> Population -> State StdGen Population
selection _ population = return population -- TODO: implement

crossover :: Population -> State StdGen Population
crossover = return . id -- TODO: implement

mutation :: Population -> State StdGen Population
mutation = return . id -- TODO: implement
