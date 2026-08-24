module Darts (score) where

import Prelude

decartDistance 
    :: Float -> Float 
    -> Float -> Float 
    -> Float
decartDistance x1 y1 x2 y2 = 
    sqrt $ dx * dx + dy * dy
    where
        dx = x1 - x2
        dy = y1 - y2

distanceToCenter :: Float -> Float -> Float
distanceToCenter = decartDistance 0 0

score :: Float -> Float -> Int
score x y 
    | dst <= 1 = 10
    | dst <= 5 = 5
    | dst <= 10 = 1
    | otherwise = 0
    where
        dst = distanceToCenter x y