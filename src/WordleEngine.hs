module WordleEngine where

import GuessEvaluator (evaluateGuess)
import WordlistFetcher(getRandomWord, getWords)
import Data.Char (toLower)
import TerminalManager(clearLastLine, clear)

toLowerString = map toLower

isValidWordGuess guess = do
    words <- getWords (length guess)
    return (guess `elem` words)

playWordle wordLen = do
  target <- getRandomWord wordLen
  clear
  putStrLn ("The computer has thought up a " ++ show wordLen ++ "-letter word!\nBegin guessing:")
  putStrLn ("(Type \"wordle quit\" to exit the game.)")
  guessLoop wordLen target

guessLoop wordLen target = do
  guess <- toLowerString <$> getLine
  if guess == "wordle quit"
    then putStr("Quitting Wordle...")
    else do
      validGuess <- isValidWordGuess guess
      if not validGuess
        then do
          putStrLn ("Word " ++ guess ++ " is not found in the wordlist!")
          guessLoop wordLen target
        else if length guess /= wordLen
          then do
            putStrLn ("Word must be " ++ show wordLen ++ " letters long!")
            guessLoop wordLen target
          else if guess == target
            then putStrLn "Congratulations! You guessed the word."
            else do
              clearLastLine
              putStrLn (evaluateGuess guess target)
              guessLoop wordLen target