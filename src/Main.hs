module Main where

import Data.Char (toLower)
import TerminalManager(clear)
import WordleEngine(playWordle)

toLowerString = map toLower

printMainMenu = do
    putStrLn ("================ WELCOME TO WORDLE ================")
    putStrLn ("Type: \"wordle play\" to begin a standard game.")
    putStrLn ("      \"wordle easy\" to begin a game on easy mode.")
    putStrLn ("      \"wordle menu\" to return to main menu.")
    putStrLn ("      \"wordle quit\" to exit the game.")

main = do
    clear
    printMainMenu

    command <- toLowerString <$> getLine
    if command == "wordle menu"
        then main
        else if command == "wordle quit"
            then putStr("Quitting Wordle...")
            else if command == "wordle play"
                then do
                    clear
                    putStrLn ("Enter word length between 1 and 20:")
                    wordLen <- readLn
                    playWordle wordLen
                else do
                    main