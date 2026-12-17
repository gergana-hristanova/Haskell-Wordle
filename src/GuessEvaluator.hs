module GuessEvaluator where

import Colorizer(colorizeGreen, colorizeYellow, colorizeGray)

data LetterStates = Absent | Present | Correct deriving (Eq, Enum, Show)

evaluateGuess guess target =
    let incorrectTargetLetters =
            [targetLetter | (guessLetter, targetLetter) <- zip guess target, guessLetter /= targetLetter]
    in evaluateGuessHelper guess target incorrectTargetLetters

evaluateGuessHelper [] [] _ = ""
evaluateGuessHelper (g:gs) (t:ts) remaining
    | g == t = colorizeGreen g ++ evaluateGuessHelper gs ts remaining
    | g `elem` remaining = colorizeYellow g ++ evaluateGuessHelper gs ts (delete g remaining)
    | otherwise = colorizeGray g ++ evaluateGuessHelper gs ts remaining

delete _ [] = []
delete letter (c:cs)
    | letter == c = cs
    | otherwise   = c : delete letter cs