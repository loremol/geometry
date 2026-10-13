-- | 2D vectors, also used as points in the plane.
module Geometry.Vec2 (
    Vec2 (..),
    distanceVec2Vec2,
    vec2MinusVec2,
    vec2Length,
    squareFloat
) where

data Vec2 = Vec2 {
    vec2X :: Float,
    vec2Y :: Float
} deriving (Show, Eq)

distanceVec2Vec2 :: Vec2 -> Vec2 -> Float
distanceVec2Vec2 v w = vec2Length (vec2MinusVec2 v w)

vec2MinusVec2 :: Vec2 -> Vec2 -> Vec2
vec2MinusVec2 v w = Vec2 (vec2X v - vec2X w) (vec2Y v - vec2Y w)

vec2Length :: Vec2 -> Float
vec2Length v = sqrt (squareFloat (vec2X v) + squareFloat (vec2Y v))

-- not in the export list, so only this module can use it
squareFloat :: Float -> Float
squareFloat x = x * x
