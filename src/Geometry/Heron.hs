-- | Triangles in the plane: side lengths, semiperimeter and area (Heron's formula).
-- Legacy code, not used anymore: Geometry.Area.shoelace3 is faster and more accurate.
module Geometry.Heron
  ( Triangle (..),
    TriangleSides (..),
    area,
    lati,
  )
where

import Geometry.Vec2 (Vec2, distanceVec2Vec2)

data Triangle = Triangle
  { triangleA :: !Vec2, -- coordinates
    triangleB :: !Vec2, --
    triangleC :: !Vec2 --
  }
  deriving (Show, Eq)

data TriangleSides = TriangleSides
  { ab :: !Float,
    bc :: !Float,
    ac :: !Float
  }
  deriving (Show, Eq)

area :: Triangle -> Float
area triangle = sqrt (p * (p - a) * (p - b) * (p - c))
  where
    sides = lati triangle
    a = ab sides
    b = bc sides
    c = ac sides
    p = (a + b + c) / 2

lati :: Triangle -> TriangleSides
lati t =
  TriangleSides
    { ab = distanceVec2Vec2 (triangleA t) (triangleB t),
      bc = distanceVec2Vec2 (triangleB t) (triangleC t),
      ac = distanceVec2Vec2 (triangleA t) (triangleC t)
    }
