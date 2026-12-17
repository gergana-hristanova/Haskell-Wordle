module GuessEvaluator where

import Colorizer(colorizeGreen, colorizeYellow, colorizeGray)
import Control.Monad.RWS (MonadState(state))

data LetterStates = Absent | Present | Correct deriving (Eq, Enum, Show)

letterAt word pos = word !! pos

isPresent word letter = letter `elem` word

isCorrect word letter pos = letterAt word pos == letter

getLetterState  word letter pos
    | isCorrect word letter pos = Correct
    | isPresent word letter     = Present
    | otherwise                 = Absent

colorizeByState letter state
    | state == Correct = colorizeGreen [letter]
    | state == Present = colorizeYellow [letter]
    | state == Absent = colorizeGray [letter]

evaluateGuess guess target = getGuessStatesHelper 0
    where getGuessStatesHelper pos =
            if pos < length target
            then [colorizeByState (letterAt guess pos) (letterStateAt pos)]
            ++ getGuessStatesHelper (pos + 1)
            else []
          letterStateAt p = getLetterState target (letterAt guess p) p