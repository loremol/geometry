module Geometry.TriangleSpec (spec) where

import Geometry.Triangle
import Geometry.Vec2 (Vec2 (..))
import Test.Hspec

spec :: Spec
spec = do
    describe "lati" $ do
        it "measures the sides of a 3-4-5 triangle" $
            lati (Triangle (Vec2 0 0) (Vec2 3 0) (Vec2 0 4))
                `shouldBe` TriangleSides {ab = 3, bc = 5, ac = 4}

    describe "semiperimetro" $ do
        it "is half the perimeter of a 3-4-5 triangle" $
            semiperimetro (Triangle (Vec2 0 0) (Vec2 3 0) (Vec2 0 4)) `shouldBe` 6

    describe "area" $ do
        it "right triangle 1x1" $
            area (Triangle (Vec2 0 0) (Vec2 1 0) (Vec2 0 1)) `shouldBeApprox` 0.5
        it "right triangle 3-4-5" $
            area (Triangle (Vec2 0 0) (Vec2 3 0) (Vec2 0 4)) `shouldBeApprox` 6
        it "moved 3-4-5" $
            area (Triangle (Vec2 1 1) (Vec2 5 1) (Vec2 1 4)) `shouldBeApprox` 6
        it "isosceles base 4 h 3" $
            area (Triangle (Vec2 0 0) (Vec2 4 0) (Vec2 2 3)) `shouldBeApprox` 6
        it "equilateral side 2" $
            area (Triangle (Vec2 0 0) (Vec2 2 0) (Vec2 1 (sqrt 3))) `shouldBeApprox` sqrt 3
        it "right triangle 2x2" $
            area (Triangle (Vec2 0 0) (Vec2 2 0) (Vec2 0 2)) `shouldBeApprox` 2

-- like shouldBe, but allows the small rounding errors of Float
shouldBeApprox :: Float -> Float -> Expectation
shouldBeApprox actual expected
    | abs (actual - expected) < 0.0001 = pure ()
    | otherwise = expectationFailure ("expected " ++ show expected ++ ", got " ++ show actual)

infix 1 `shouldBeApprox` -- same precedence as shouldBe
