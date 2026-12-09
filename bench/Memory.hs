-- | That tracking holds on to no more memory the longer it goes on (see
-- "Test.Memory"), one check at a time.
module Main (main) where

import Test.Tasty (defaultMain, testGroup)

import qualified Test.Memory
import qualified Test.Old.Memory

main :: IO ()
main =
    defaultMain
        (testGroup "memory" [Test.Memory.simulations, testGroup "the old tracker" [Test.Old.Memory.simulations]])
