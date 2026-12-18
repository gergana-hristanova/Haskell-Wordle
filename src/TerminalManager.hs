module TerminalManager where

-- Използван модел: Google, Gemini Auto
-- Запитване: "haskell how to clean terminal"
-- Няма правени промени след копиране
clear = putStr "\ESC[2J\ESC[H"

-- Използван модел: Google, Gemini Auto
-- Запитване: "haskell how to delete the previous line of the terminal"
-- Няма правени промени след копиране
clearLastLine = do
    putStr "\ESC[1A"  -- Move cursor up 1 line
    putStr "\ESC[2K"  -- Clear the entire line
    putStr "\r"       -- Move cursor to the start of the line

colorize code letter = "\ESC[" ++ code ++ "m" ++ [letter] ++ "\ESC[0m"

colorizeGray = colorize "100"

colorizeYellow = colorize "43"

colorizeGreen = colorize "42"