-- | This module defines how to turn
--   the game state into a picture
module View where

import Graphics.Gloss
import Model

view :: GameState -> IO Picture
view = return . viewPure

viewPure :: GameState -> Picture
viewPure gstate@(GameState score time player wave bullets) = drawScore score (livesP player)
  where drawGameState = [drawScore score (livesP player), drawTime time, drawPlayer player, drawEnemies wave, drawBullets bullets]

drawScore :: Int -> Lives -> Picture
drawScore score (Lives n) = pictures [score, livecount]
  where score = translate (-635) 330 (scale 0.2 0.2 (color green (Text (show score))))
        livecount = translate (-635) 300 (scale 0.15 0.15 (color red (Text ("Lives: " ++ show n))))

drawVel :: Velocity -> Picture
drawVel (Speed s) = color green (Text (show s))

drawTime :: Float -> Picture 
drawTime = undefined 

drawPlayer :: Player -> Picture 
drawPlayer = undefined 

drawEnemies :: Wave -> Picture 
drawEnemies = undefined 

drawBullets :: [Bullet] -> Picture 
drawBullets = undefined