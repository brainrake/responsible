module Control.App.Http.Test

import Control.App
import Control.App.Context
import Control.App.Http.Api
import Control.App.Http.Route
import Data.Http.Request
import Data.Http.Response
import System

-- Exercise the real router and middleware without binding a socket.
export
perform : Request ->
          (Has [Context Request, State Route String] Init => Api (NoRoute :: Init)) ->
          IO Response
perform req api = Control.App.run (router req api)

export
check : (Eq a, Show a) => String -> a -> a -> IO Bool
check name expected actual = do
    let passed = expected == actual
    if passed
        then putStrLn ("PASS " ++ name)
        else putStrLn ("FAIL " ++ name ++ ": expected " ++ show expected ++ ", got " ++ show actual)
    pure passed

export
runTests : List (IO Bool) -> IO ()
runTests tests = do
    results <- sequence tests
    unless (all id results) exitFailure
