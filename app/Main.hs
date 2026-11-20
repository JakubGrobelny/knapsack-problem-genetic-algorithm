module Main (main) where

import Control.Exception (IOException, try)
import Data.Aeson (eitherDecodeFileStrict)
import Options.Applicative
import System.Exit (die)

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

main :: IO ()
main = do
    opts <- execParser parserInfo
    problem <- loadProblem $ optInput opts
    putStrLn $ "seed: " ++ maybe "random" show (optSeed opts)
    putStrLn $ "verbose: " ++ show (optVerbose opts)
    print problem
