module Geometry.AreaSpec (spec) where

import Geometry.Area
import Geometry.Vec2 (Vec2 (..))
import Test.Hspec

spec :: Spec
spec = do
    describe "shoelace" $ do
        it "no points" $
            shoelace [] `shouldBeApprox` 0
        it "one point" $
            shoelace [Vec2 1 1] `shouldBeApprox` 0
        it "two points" $
            shoelace [Vec2 0 0, Vec2 1 1] `shouldBeApprox` 0
        it "right triangle 1x1" $
            shoelace [Vec2 0 0, Vec2 1 0, Vec2 0 1] `shouldBeApprox` 0.5
        it "right triangle 3-4-5" $
            shoelace [Vec2 0 0, Vec2 3 0, Vec2 0 4] `shouldBeApprox` 6
        it "unit square" $
            shoelace [Vec2 0 0, Vec2 1 0, Vec2 1 1, Vec2 0 1] `shouldBeApprox` 1
        it "unit square, clockwise" $
            shoelace [Vec2 0 0, Vec2 0 1, Vec2 1 1, Vec2 1 0] `shouldBeApprox` 1
        it "square side 2" $
            shoelace [Vec2 0 0, Vec2 2 0, Vec2 2 2, Vec2 0 2] `shouldBeApprox` 4
        it "moved square side 2" $
            shoelace [Vec2 3 5, Vec2 5 5, Vec2 5 7, Vec2 3 7] `shouldBeApprox` 4
        it "rectangle 3x2" $
            shoelace [Vec2 0 0, Vec2 3 0, Vec2 3 2, Vec2 0 2] `shouldBeApprox` 6
        it "parallelogram base 4 h 2" $
            shoelace [Vec2 0 0, Vec2 4 0, Vec2 5 2, Vec2 1 2] `shouldBeApprox` 8
        it "trapezoid bases 4 and 2, h 2" $
            shoelace [Vec2 0 0, Vec2 4 0, Vec2 3 2, Vec2 1 2] `shouldBeApprox` 6
        it "L-shape (2x2 square minus 1x1 corner)" $
            shoelace [Vec2 0 0, Vec2 2 0, Vec2 2 1, Vec2 1 1, Vec2 1 2, Vec2 0 2] `shouldBeApprox` 3

-- like shouldBe, but allows the small rounding errors of Float
shouldBeApprox :: Float -> Float -> Expectation
shouldBeApprox actual expected
    | abs (actual - expected) < 0.0001 = pure ()
    | otherwise = expectationFailure ("expected " ++ show expected ++ ", got " ++ show actual)

infix 1 `shouldBeApprox` -- same precedence as shouldBe
