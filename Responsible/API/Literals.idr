||| Opt in to string literals for path segments in API declarations.
module Responsible.API.Literals

import Responsible.API.Input

||| Use a string literal as a path segment.
public export
fromString : String -> Input Skip
fromString = segment
