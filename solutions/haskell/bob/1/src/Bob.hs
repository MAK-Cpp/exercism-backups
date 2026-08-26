{-# LANGUAGE OverloadedStrings #-}

module Bob (responseFor) where

import           Data.Char (isAlpha, isSpace, isUpper)
import           Data.Text (Text)
import qualified Data.Text as T

isQuestion :: Text -> Bool
isQuestion = (== '?') . T.last . T.dropWhileEnd isSpace

isYelling :: Text -> Bool
isYelling s =
    T.length letters /= 0 && T.all isUpper letters
    where letters = T.filter isAlpha s

isSilence :: Text -> Bool
isSilence s = T.null s
            || T.length s == 0
            || T.all isSpace s

responseFor :: Text -> Text
responseFor xs
    | silence = "Fine. Be that way!"
    | question && yelling = "Calm down, I know what I'm doing!"
    | question = "Sure."
    | yelling = "Whoa, chill out!"
    | otherwise = "Whatever."
    where
        silence = isSilence xs
        question = isQuestion xs
        yelling = isYelling xs
