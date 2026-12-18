module Pangram (isPangram) where

import Data.Char

alphabet = ['a'..'z']
testPangram :: String -> [Char] -> Int
testPangram [] chars = length chars
testPangram (x:xs) chars =
  let check = case x `notElem` chars && x `elem` alphabet of
                True -> chars ++ [x]
                False -> chars
  in testPangram xs check

isPangram :: String -> Bool
isPangram text = testPangram (map toLower text) [] == length alphabet
