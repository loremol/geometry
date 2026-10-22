-- | Reads a polygon from the command line and prints its area.
--
-- The only argument is a list of points, written the way 'read' expects it:
--
-- > cabal run calc -- "[Vec2 {vec2X = 0, vec2Y = 0}, Vec2 {vec2X = 3, vec2Y = 0}, Vec2 {vec2X = 0, vec2Y = 4}]"
module Main (main) where

import Geometry.Area (shoelace)
import Geometry.Vec2 (Vec2)
import System.Environment (getArgs)
import System.Exit (die)
import Text.Read (readMaybe)

main :: IO ()
main = do
    args <- getArgs
    case args of
        [input] -> case readMaybe input :: Maybe [Vec2] of
            Just points -> print (shoelace points)
            Nothing -> die ("not a list of Vec2: " ++ input)
        _ -> die "usage: calc \"[Vec2 {vec2X = 0, vec2Y = 0}, ...]\""
