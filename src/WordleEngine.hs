module WordleEngine where

import GuessEvaluator (evaluateGuess)
import WordlistFetcher(getRandomWord)
import Data.Char (toLower)

toLowerString = map toLower

playWordle wordLen = do
  target <- getRandomWord wordLen
  putStrLn "Begin guessing:"
  guessLoop wordLen target

guessLoop wordLen target = do
  guess <- toLowerString <$> getLine
  if length guess /= wordLen
    then do
      putStrLn ("Guess must be " ++ show wordLen ++ " letters long!")
      guessLoop wordLen target
    else if guess == target
      then putStrLn "Congratulations! You guessed the word."
      else do
        putStrLn (concat (evaluateGuess guess target))
        guessLoop wordLen target