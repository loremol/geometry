module Geometry.Area (shoelace, shoelace3, shoelace4) where

import Geometry.Vec2

-- from points to area
shoelace :: [Vec2] -> Float
shoelace [] = 0
shoelace [_] = 0
shoelace [_, _] = 0
shoelace [a, b, c] = shoelace3 a b c
shoelace [a, b, c, d] = shoelace4 a b c d
-- trapezoid formula https://en.wikipedia.org/wiki/Shoelace_formula#Trapezoid_formula_2
shoelace points = abs (0.5 * sum (trapezoid points))

-- shoelace for a triangle, written out without lists, so it's much faster
shoelace3 :: Vec2 -> Vec2 -> Vec2 -> Float
shoelace3 (Vec2 ax ay) (Vec2 bx by) (Vec2 cx cy) =
  abs ((bx - ax) * (cy - ay) - (cx - ax) * (by - ay)) / 2

-- shoelace for a quadrilateral ABCD, written out without lists like shoelace3.
shoelace4 :: Vec2 -> Vec2 -> Vec2 -> Vec2 -> Float
shoelace4 (Vec2 ax ay) (Vec2 bx by) (Vec2 cx cy) (Vec2 dx dy) =
  abs ((cx - ax) * (dy - by) - (dx - bx) * (cy - ay)) / 2

shiftByOne :: [a] -> [a]
shiftByOne [] = []
shiftByOne (first : rest) = rest ++ [first]

-- returns the list of tuples of points needed for the SUM part of shoelace formula
pair :: [Vec2] -> [(Vec2, Vec2)]
pair points = zip points (shiftByOne points)

-- maps the list of tuples to a list of numbers using the trapezoid formula
trapezoid :: [Vec2] -> [Float]
trapezoid points = map term (pair points)

term :: (Vec2, Vec2) -> Float
term pointTuple = (vec2X (fst pointTuple) - vec2X (snd pointTuple)) * (vec2Y (fst pointTuple) + vec2Y (snd pointTuple))
