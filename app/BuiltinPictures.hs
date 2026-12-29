module BuiltinPictures
  ( pic
  ) where

import PreludeL
import Control.CUI (Craphic, clip, diff, translate, xor)
import Data.Primitive (PictureID(..), PictureInf(..))

import qualified Scenario1.PicturesOfEnemies             as Enemies
import qualified Scenario1.PicturesOfEnemiesUnidentified as EnemiesUnidentified
import qualified Scenario1.PicturesOfPrimitives          as Primitives

-- | Built-in engine RTP ASCII art lookup (PictureID 0..2999).
--   Used as the fallback renderer for all scenarios when a scenario does not
--   override a PictureID under @pictures/<id>.txt@.
pic :: PictureInf -> Craphic
pic Null = mempty
pic (Single (PictureID pid))
    |    0 <= pid && pid < 1000 = Primitives.picOfPrimitive pid
    | 1001 <= pid && pid < 2000 = Enemies.picOfEnemies pid
    | 2001 <= pid && pid < 3000 = EnemiesUnidentified.picOfEnemiesUnidentified pid
    | otherwise                 = mempty
pic (Trans dx dy pi') = translate (dx, dy) $ pic pi'
pic (Xor  p1 p2)      = xor  (pic p1) (pic p2)
pic (Clip p1 p2)      = clip (pic p1) (pic p2)
pic (Diff p1 p2)      = diff (pic p1) (pic p2)
pic (List [])         = mempty
pic (List (pi':pis))  = pic pi' <> pic (List pis)
