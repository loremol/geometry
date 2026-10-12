module Main (main) where

import Geometry.Triangle (Triangle (..), area)
import Geometry.Vec2 (Vec2 (..))

main :: IO ()
main = do
    let triangle = Triangle (Vec2 0 0) (Vec2 1 0) (Vec2 0 1)
    print (area triangle)
