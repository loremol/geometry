-- | Triangles in the plane: side lengths, semiperimeter and area.
module Geometry.Triangle (
    Triangle (..),
    TriangleSides (..),
    area,
    lati,
    semiperimetro,
) where

import Geometry.Vec2 (Vec2, distanceVec2Vec2)

data Triangle = Triangle {
    triangleA :: Vec2, -- coordinates
    triangleB :: Vec2, --
    triangleC :: Vec2  --
} deriving (Show, Eq)

data TriangleSides = TriangleSides {
    ab :: Float,
    bc :: Float,
    ac :: Float
} deriving (Show, Eq)

area :: Triangle -> Float
area triangle = sqrt (p*(p-a)*(p-b)*(p-c))
    where
        a = ab (lati triangle)
        b = bc $ lati triangle
        c = ac $ lati triangle
        p = semiperimetro triangle

lati :: Triangle -> TriangleSides
lati t = TriangleSides {
        ab = distanceVec2Vec2 (triangleA t) (triangleB t),
        bc = distanceVec2Vec2 (triangleB t) (triangleC t),
        ac = distanceVec2Vec2 (triangleA t) (triangleC t)
        }

semiperimetro :: Triangle -> Float
semiperimetro t = (ab (lati t) + bc (lati t) + ac (lati t)) / 2
