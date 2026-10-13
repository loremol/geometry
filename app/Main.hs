module Main (main) where

import Geometry.Square (Square (..), areaS)
import Geometry.Triangle (Triangle (..), area, lati)
import Geometry.Vec2 (Vec2 (..))

main :: IO ()
main = do
    let triangle = Triangle (Vec2 0 0) (Vec2 1 0) (Vec2 0 1)
    print $ lati triangle
    print (area triangle)
    let square = Square (Vec2 0 0) (Vec2 1 0) (Vec2 0 1) (Vec2 1 1)
    print (areaS square)