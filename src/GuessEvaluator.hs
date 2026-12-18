module GuessEvaluator where

import TerminalManager(colorizeGreen, colorizeYellow, colorizeGray)

data LetterStates = Absent | Present | Correct deriving (Eq, Enum, Show)

evaluateGuess guess target =
    evaluateGuessHelper guess target incorrectTargetLetters
    where incorrectTargetLetters = [t | (g, t) <- zip guess target, g /= t]

evaluateGuessHelper [] [] _ = ""
evaluateGuessHelper (g:gs) (t:ts) incorrectTargetLetters
    | g == t = colorizeGreen g ++ evaluateGuessHelper gs ts incorrectTargetLetters
    | g `elem` incorrectTargetLetters = colorizeYellow g ++ evaluateGuessHelper gs ts (delete g incorrectTargetLetters)
    | otherwise = colorizeGray g ++ evaluateGuessHelper gs ts incorrectTargetLetters

delete _ [] = []
delete letter (c:cs)
    | letter == c = cs
    | otherwise   = c : delete letter cs