-- | How accurately each tracker tracks each scene of "Test.Scorecard".
module Main (main) where

import Test.Tasty (defaultMain)

import qualified Test.Scorecard

main :: IO ()
main = defaultMain Test.Scorecard.simulations
