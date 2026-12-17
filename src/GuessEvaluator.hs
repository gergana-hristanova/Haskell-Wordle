module GuessEvaluator where

data LetterStates = Absent | Present | Correct deriving (Enum, Show)

letterAt word pos = word !! pos

isPresent word letter = letter `elem` word

isCorrect word letter pos = letterAt word pos == letter

getLetterState  word letter pos
    | isCorrect word letter pos = Correct
    | isPresent word letter     = Present
    | otherwise                 = Absent

evaluateGuess guess target = evaluateGuessHelper 0
    where evaluateGuessHelper pos =
            if pos < length target
            then [letterStateAt pos] ++ evaluateGuessHelper (pos + 1)
            else []
          letterStateAt p = getLetterState target (letterAt guess p) p
