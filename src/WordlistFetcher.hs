module WordlistFetcher where

import Data.List (isPrefixOf, tails)
import System.CPUTime (getCPUTime) -- for pseudo-random number creation

getWordlistKey len
    | len <= 0 || len > 20 = error "Word length must be between 1 and 20"
    | len >= 1 && len <= 9 = "0" ++ show len ++ "Letter"
    | otherwise            = show len ++ "Letter"

loadFile path = do
    content <- readFile path
    pure content

-- Използван модел: Google, Gemini Auto
-- Запитване: не е приложимо, кодът е резултат от множество заявки
-- Няма правени промени след копиране
getWords len = do
  let key = "\"" ++ getWordlistKey len ++ "\""
  fileText <- loadFile "Wordlist.json"
  pure (wordsFromText key fileText)

afterKey key text = dropMatch (dropWhile (not . isPrefixOf key) (tails text))
  where
    dropMatch []        = ""
    dropMatch (found:_) = drop (length key) found

wordsFromText key text =
  let after   = afterKey key text
      inside  = takeWhile (/= ']') (drop 1 (dropWhile (/= '[') after))
      cleaned = map (\c -> if c == '"' || c == ',' then ' ' else c) inside
  in words cleaned
-- Край на кода, написан от Gemini Auto

getRandomWord len = do
  now <- getCPUTime
  words <- getWords len
  let seed = now
  pure (words !! fromIntegral (seed `mod` toInteger (length words)))