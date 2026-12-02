module Main (main) where

import NeededIfaceTest (tests)
import Test.Tasty (defaultMain)

main :: IO ()
main = defaultMain tests
