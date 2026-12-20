module Control.App.Http.Test

import Control.App
import Control.App.Context
import Control.App.Log
import Control.App.Http.Api
import Control.App.Http.Route
import Data.Http.Request
import Data.Http.Response
import System

||| Run a request through the router and middleware without a socket.
export
perform : Request ->
          (Has [Context Request, State Route String, Log] Init => Api (NoRoute :: Init)) ->
          IO Response
perform req api = Control.App.run (withLogger putStrLn (router req api))

||| Compare expected and actual values and print the test result.
export
check : (Eq a, Show a) => String -> a -> a -> IO Bool
check name expected actual = do
    let passed = expected == actual
    if passed
        then putStrLn ("PASS " ++ name)
        else putStrLn ("FAIL " ++ name ++ ": expected " ++ show expected ++ ", got " ++ show actual)
    pure passed

||| Run all checks and exit with failure if any check fails.
export
runTests : List (IO Bool) -> IO ()
runTests tests = do
    results <- sequence tests
    unless (all id results) exitFailure
