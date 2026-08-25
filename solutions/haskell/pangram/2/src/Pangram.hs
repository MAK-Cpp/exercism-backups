module Pangram (isPangram) where

import           Data.Char (isAlpha, toLower)

isPangram :: String -> Bool
isPangram text = all (\l -> l `elem` (map toLower . filter isAlpha $ text)) ['a'..'z']

