{-# LANGUAGE OverloadedStrings #-}

module Knapsack.Types
    ( Item (..)
    , Problem (..)
    , Generation
    , GenerationStats (..)
    , Result (..)
    ) where

import Control.Monad (when)
import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))

data Item = Item
    { itemName :: !(Maybe String)
    , itemWeight :: !Int
    , itemValue :: !Int
    }
    deriving (Show)

data Problem = Problem
    { problemMaxWeight :: !Int
    , problemItems :: ![Item]
    }
    deriving (Show)

type Generation = Int

data GenerationStats = GenerationStats
    { gsGeneration :: !Generation
    , gsBest :: !Int
    , gsMean :: !Double
    , gsBestEver :: !Int
    }

data Result = Result
    { resSelected :: ![Int]
    , resValue :: !Int
    , resWeight :: !Int
    , resFoundIn :: !Generation
    , resGenerations :: !Generation
    , resHistory :: ![GenerationStats]
    }

instance FromJSON Item where
    parseJSON = withObject "Item" $ \o -> do
        name <- o .:? "name"
        weight <- o .: "weight"
        value <- o .: "value"
        when (weight <= 0) $ fail "item weight must be positive"
        when (value < 0) $ fail "item value must not be negative"
        return $ Item {itemName = name, itemWeight = weight, itemValue = value}

instance FromJSON Problem where
    parseJSON = withObject "Problem" $ \o -> do
        maxWeight <- o .: "maxWeight"
        items <- o .: "items"
        when (maxWeight < 0) $ fail "maxWeight must not be negative"
        when (null items) $ fail "items must not be empty"
        return $ Problem maxWeight items
