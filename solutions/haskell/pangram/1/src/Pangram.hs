module Pangram (isPangram) where

import           Data.Bits (Bits (shiftL, (.|.)))
import           Data.Char (isAlpha, ord, toLower)
import           Data.List (foldl')

isPangram :: String -> Bool
isPangram text = res == 2^26 - 1
    where
        process :: Int -> Char -> Int
        process acc e
            | isAlpha e = acc .|. shiftL (1 :: Int) (ord (toLower e) - ord 'a')
            | otherwise = acc
        res = foldl' process 0 text
