module Data.Http.Cors


import Data.Http.Header


||| Build an Access-Control-Allow-Origin response header.
public export
allowOrigin : String -> Header 
allowOrigin origin =
    ( "Access-Control-Allow-Origin", origin )
