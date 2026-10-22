module Main (main) where

import qualified Geometry.AreaSpec
import qualified Geometry.HeronSpec
import qualified Geometry.Vec2Spec
import Test.Hspec

-- Runs the tests of every module. A new *Spec.hs file must be added here
-- and to other-modules in calc.cabal.
main :: IO ()
main = hspec $ do
    describe "Geometry.Vec2" Geometry.Vec2Spec.spec
    describe "Geometry.Heron" Geometry.HeronSpec.spec
    describe "Geometry.Area" Geometry.AreaSpec.spec
