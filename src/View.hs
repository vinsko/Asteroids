-- | This module defines how to turn
--   the game state into a picture
module View where

import Graphics.Gloss
import Model
import Controller

view :: GameState -> IO Picture
view = return . viewPure

viewPure :: GameState -> Picture
viewPure gstate@(GameState score_ time_ player_ wave_ bullets_ status_) = pictures [drawScore score_ (livesP player_), drawTime time_, drawInfoScreen status_, drawBullets bullets_, drawPlayer player_, directionvector, xy, angle]
  where drawGameState = [drawScore score_ (livesP player_), drawTime time_, drawPlayer player_, drawEnemies wave_, drawBullets bullets_]
        directionvector = translate (-635) 240 $ scale 0.1 0.1 $ color green (Text (show (xV (directionP player_)) ++ " : " ++ show (yV (directionP player_))))
        xy = translate (-635) 210 $ scale 0.1 0.1 $ color green (Text ((show (xP (point (positionP player_)))) ++ " : " ++ show (show (yP (point (positionP player_))))))
        angle = translate (-635) 180 $ scale 0.1 0.1 $ color green (Text (show ( (calculateAngle (directionP player_) (Vector 0 1)) )))

drawScore :: Int -> Lives -> Picture
drawScore score (Lives n) = pictures [scores, livecount]
  where scores = translate (-635) 330 $ scale 0.2 0.2 $ color green $ Text ("Score:" ++ show score)
        livecount = translate (-635) 300 $ scale 0.15 0.15 $ color red $ Text ("Lives:" ++ show n)

drawTime :: Float -> Picture 
drawTime time = translate (-635) 270 $ scale 0.15 0.15 $ color red $ Text (show $ floor time)

drawPlayer :: Player -> Picture 
drawPlayer player@(Player {positionP = Position (Point x y)}) = translate x y $ rotate (calculateAngle (directionP player) (Vector 0 1)) $ color green $ Polygon [(-10,0), (10,0), (0,30)]

calculateAngle :: Direction -> Direction -> Float 
calculateAngle (Vector x1 y1) (Vector x2 y2) | atan2result <= 180 && atan2result >= 0 = 180 * atan2result / pi
                                             | otherwise = 360 + (180 * atan2result / pi)
  where atan2result = atan2 det dot
        dot = (x1 * x2) + (y1 * y2)
        det = (x1 * y2) - (y1 * x2)

drawBullets :: [Bullet] -> Picture 
drawBullets bullets = pictures (map (\bullet -> translate (xP $ point $ positionB bullet) (yP $ point $ positionB bullet) $ color white $ circle 2) bullets)

drawEnemies :: Wave -> Picture 
drawEnemies = undefined 

drawInfoScreen :: Status -> Picture 
drawInfoScreen Play = blank
drawInfoScreen Pause = translate (-200) 0 $ color blue $ Text "Paused"
drawInfoScreen GameOver = color blue $ Text "Game Over"


{--
drawVel :: Velocity -> Picture
drawVel (Speed s) = color green (Text (show s))
--}