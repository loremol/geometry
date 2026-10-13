-- | Squares in the plane: side length and area.
module Geometry.Square (
    Square (..),
    areaS,
    latoS,
) where

import Geometry.Vec2 (Vec2, distanceVec2Vec2, squareFloat)

data Square = Square {
    squareW :: Vec2,
    squareX :: Vec2,
    squareY :: Vec2,
    squareZ :: Vec2
} deriving (Show, Eq)

areaS :: Square -> Float
latoS :: Square -> Float

latoS square = distanceVec2Vec2 (squareW square) (squareX square)
areaS square = squareFloat $ latoS square
