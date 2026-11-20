module Main (main) where

import Control.Exception (IOException, try)
import Control.Monad (forM_, when)
import Data.Aeson (eitherDecodeFileStrict)
import Data.Maybe (fromMaybe)
import Options.Applicative
import System.Exit (die)
import System.Random (mkStdGen, randomRIO)
import Text.Printf (printf)

import Knapsack.GA
import Knapsack.Types

data Options = Options
    { optInput :: !FilePath
    , optSeed :: !(Maybe Int)
    , optVerbose :: !Bool
    }

parserInfo :: ParserInfo Options
parserInfo =
    info (options <**> helper) $ fullDesc <> progDesc "Knapsack problem solver"

options :: Parser Options
options =
    Options
        <$> strArgument
            ( metavar "INPUT"
                <> help "JSON file with the problem description"
            )
        <*> optional
            ( option auto $
                long "seed"
                    <> short 's'
                    <> metavar "N"
                    <> help "Seed of the random number generator (random by default)"
            )
        <*> switch
            ( long "verbose"
                <> short 'v'
                <> help "Print statistics of every generation"
            )

loadProblem :: FilePath -> IO Problem
loadProblem path = do
    result <- try $ eitherDecodeFileStrict path
    case result of
        Left err -> die $ "cannot read input: " ++ show (err :: IOException)
        Right (Left err) -> die $ "invalid input: " ++ err
        Right (Right problem) -> return problem

printHistory :: [GenerationStats] -> IO ()
printHistory history = do
    printf "%10s %10s %12s %10s\n" "Generation" "Best" "Mean" "Best ever"
    forM_ history $ \(GenerationStats gen best mean bestEver) ->
        printf "%10d %10d %12.2f %10d\n" gen best mean bestEver
    putStrLn ""

printResult :: Int -> Problem -> Result -> IO ()
printResult seed problem result = do
    printf "Seed: %d\n" seed
    printf "Generations: %d (%s)\n" (resGenerations result) stopReason
    printf "Best found in generation: %d\n\n" $ resFoundIn result
    printf "%4s  %-20s %8s %8s\n" "#" "Name" "Weight" "Value"
    forM_ (resSelected result) $ \i -> do
        let item = problemItems problem !! i
            name = fromMaybe ("item " ++ show (i + 1)) $ itemName item
        printf "%4d  %-20s %8d %8d\n" (i + 1) name (itemWeight item) $
            itemValue item
    printf "\nTotal value: %d\n" $ resValue result
    printf "Total weight: %d / %d\n" (resWeight result) $
        problemMaxWeight problem
  where
    stopReason = case resStopReason result of
        GenerationLimit -> "generation limit reached"
        Stagnation -> "no improvement"

main :: IO ()
main = do
    opts <- execParser parserInfo
    problem <- loadProblem $ optInput opts
    seed <- maybe (randomRIO (0, 999999)) return $ optSeed opts
    let result = runGA problem $ mkStdGen seed
    when (optVerbose opts) $ printHistory $ resHistory result
    printResult seed problem result
