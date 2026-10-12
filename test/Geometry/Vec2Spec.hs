module Geometry.Vec2Spec (spec) where

import Geometry.Vec2
import Test.Hspec

spec :: Spec
spec = do
    describe "vec2MinusVec2" $ do
        it "subtracts the two vectors coordinate by coordinate" $
            vec2MinusVec2 (Vec2 5 7) (Vec2 2 3) `shouldBe` Vec2 3 4

    describe "vec2Length" $ do
        it "is 5 for the vector (3, 4)" $
            vec2Length (Vec2 3 4) `shouldBe` 5

    describe "distanceVec2Vec2" $ do
        it "is 5 between (1, 1) and (4, 5)" $
            distanceVec2Vec2 (Vec2 1 1) (Vec2 4 5) `shouldBe` 5
        it "is 0 between a point and itself" $
            distanceVec2Vec2 (Vec2 2 3) (Vec2 2 3) `shouldBe` 0
