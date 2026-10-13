module Geometry.Area (shoelace) where

import Geometry.Vec2

-- from points to area
shoelace :: [Vec2] -> Float
shoelace [] = 0
shoelace [_] = 0
shoelace [_, _] = 0
-- trapezoid formula https://en.wikipedia.org/wiki/Shoelace_formula#Trapezoid_formula_2
shoelace points = abs (0.5 * sum (trapezoid points))

shiftByOne :: [a] -> [a]
shiftByOne list = tail list ++ [head list]

-- returns the list of tuples of points needed for the SUM part of shoelace formula
pair :: [Vec2] -> [(Vec2, Vec2)]
pair points = zip points (shiftByOne points)

-- maps the list of tuples to a list of numbers using the trapezoid formula
trapezoid :: [Vec2] -> [Float]
trapezoid points = map term (pair points)

term :: (Vec2, Vec2) -> Float
term pointTuple = (vec2X (fst pointTuple) - vec2X (snd pointTuple)) * (vec2Y (fst pointTuple) + vec2Y (snd pointTuple))
