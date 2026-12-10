module Main (main) where

import Ask (runApp)
import ShineApi.App (app)

main :: IO ()
main = runApp app
