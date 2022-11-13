-- | This module defines how to turn
--   the game state into a picture
module View where

import Graphics.Gloss
import Model
import Controller

view :: GameState -> IO Picture
view gstate = do case status gstate of
                   HighScores -> drawHighScores (readFile "../Asteroids/Scores.txt") 
                   _ -> return (viewPure gstate)

viewPure :: GameState -> Picture
viewPure gstate@(GameState score_ time_ player_ wave_ bullets_ status_) | (count (livesP player_)) == 0 = drawInfoScreen score_ status_
                                                                        | otherwise = pictures drawGameState
  where drawGameState = [drawScore score_ (livesP player_), drawTime time_, drawPlayer player_, drawBullets bullets_, drawInfoScreen score_ status_, drawAsteroids (asteroids wave_), drawEnemies (enemies wave_)]
        --directionvector = translate (-635) 240 $ scale 0.1 0.1 $ color green (Text (show (xV (directionP player_)) ++ " : " ++ show (yV (directionP player_))))
        --xy = translate (-635) 210 $ scale 0.1 0.1 $ color green (Text ((show (xP (point (positionP player_)))) ++ " : " ++ show (show (yP (point (positionP player_))))))
        --angle = translate (-635) 180 $ scale 0.1 0.1 $ color green (Text (show ( (calculateAngle (directionP player_) (Vector 0 1)) )))

drawScore :: Int -> Lives -> Picture
drawScore score (Lives n) = pictures [scores, livecount]
  where scores = translate (-635) 330 $ scale 0.2 0.2 $ color green $ Text ("Score:" ++ show score)
        livecount = translate (-635) 300 $ scale 0.15 0.15 $ color red $ Text ("Lives:" ++ show n)

drawTime :: Float -> Picture 
drawTime time = translate (-635) 270 $ scale 0.15 0.15 $ color red $ Text (show $ floor time)

drawPlayer :: Player -> Picture 
drawPlayer player@(Player {positionP = Position (Point x y)}) = translate x y $ rotate (calculateAngle (directionP player) (Vector 0 1)) $ color green $ Polygon [(-10,-15), (10,-15), (0,15)]

calculateAngle :: Direction -> Direction -> Float 
calculateAngle (Vector x1 y1) (Vector x2 y2) | atan2result <= 180 && atan2result >= 0 = 180 * atan2result / pi
                                             | otherwise = 360 + (180 * atan2result / pi)
  where atan2result = atan2 det dot
        dot = (x1 * x2) + (y1 * y2)
        det = (x1 * y2) - (y1 * x2)

drawBullets :: [Bullet] -> Picture 
drawBullets bullets = pictures (map (\bullet -> translate (xP $ point $ positionB bullet) (yP $ point $ positionB bullet) $ color white $ circle 2) bullets)

drawAsteroids :: [Asteroid] -> Picture
drawAsteroids asteroids = pictures (map drawAsteroids' asteroids)

drawAsteroids' :: Asteroid -> Picture 
drawAsteroids' (Asteroid (Position (Point x y)) _ size _) = translate x y $ color red $ circle (fromIntegral (size * 15))

drawEnemies :: [EnemyShip] -> Picture
drawEnemies enemies = pictures (map drawEnemies' enemies)

drawEnemies' :: EnemyShip -> Picture
drawEnemies' (EnemyShip (Position (Point x y)) _ _ _) = translate x y $ color magenta $ Polygon [(-10, 0), (0, 10), (10, 0), (5, -10), (-5, -10)]

drawInfoScreen :: Int -> Status -> Picture 
drawInfoScreen score Play = blank
drawInfoScreen score Pause = translate (-200) 0 $ color blue $ Text "Paused"
drawInfoScreen score GameOver = pictures [gameoverText, scoreText, restartText, highScoresText]
  where gameoverText = translate (-350) 0 $ color blue $ Text "Game Over"
        scoreText = translate (-250) (-80) $ scale 0.3 0.3 $ color blue $ Text ("Your total score is: " ++ show score)
        restartText = translate (-300) (-160) $ scale 0.3 0.3 $ color blue $ Text "Press R to start a new game"
        highScoresText = translate (-390) (-240) $ scale 0.3 0.3 $ color blue $ Text "Press H to view the current highscores"
drawInfoScreen _ HighScores = blank

drawHighScores :: IO String -> IO Picture
drawHighScores string = do file <- string
                           scores <- return (map (\x -> read x :: Int) (words file))
                           result <- return (pictures ((drawHighScores' scores (80) 1) ++ [translate (-270) 180 $ color blue $ Text ("Top 10:")]))
                           return result

drawHighScores' :: [Int] -> Float -> Int -> [Picture]
drawHighScores' [] _ place = []
drawHighScores' file@(x:xs) yTranslation place | place <= 10 = drawscore : drawHighScores' xs (yTranslation - 40) (place + 1)
                                               | otherwise = []
  where drawscore = translate (-200) (yTranslation) $ scale 0.3 0.3 $ color blue $ Text ("Number " ++ show place ++ ": " ++ show x)



{--
drawVel :: Velocity -> Picture
drawVel (Speed s) = color green (Text (show s))
--}