module Colorizer where

colorize code letter = "\ESC[" ++ code ++ "m" ++ [letter] ++ "\ESC[0m" --ANSI escape code

colorizeGray = colorize "100"

colorizeYellow = colorize "43"

colorizeGreen = colorize "42"