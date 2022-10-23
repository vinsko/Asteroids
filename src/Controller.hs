-- | This module defines how the state changes
--   in response to time and user input
module Controller where

import Model
import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Game
import System.Random



-- | Handle one iteration of the game
step :: Float -> GameState -> IO GameState
step secs gstate = undefined

--to do: check if enemyship collides with player
playerCollision :: GameState -> Bool
playerCollision GameState {player = p@(Player pos _ _), wave = w@(Wave _ astlist _), bullets = b} = bulletHit || asteroidHit
  where enemybullets = filter (\(Bullet _ _ isPlayerBullet) -> not isPlayerBullet) b
        bulletHit = any (<= 3) (map (calcLength (point pos)) enemybullets) -- calculates the length between the bullet and the player and then checks whether the radius of the player is bigger than the length between the 2 points
        asteroidHit = any (\(x,xs) -> x + 3 > xs) [ (size,calcLength (point pos) astpoint) | (size,astpoint) <- asteroidInfoPair] --calculates length between 2 positions, then check whether the distance is smaller than both radiuses
        asteroidInfoPair = map (\(Asteroid pos _ size) -> (size,point pos)) astlist --maps the asteroid list into a pair of size and position


calcLength :: Model.Point -> Model.Point -> Float
calcLength (Point x1 y1) (Point x2 y2) = sqrt (xDiff + yDiff)
  where
    xDiff = square (x1 - x2)
    yDiff = square (y1 - y2)
    square z = z * z

asteroidCollision :: GameState -> GameState
asteroidCollision = undefined

-- increases the wave level by one
-- has the elapsedTime as generator in order to create some sort of randomness.

-- toevoegen: level / 3 = number of enemies in createEnemies
updateWave :: Wave -> GameState -> Wave 
updateWave (Wave level asteroids enemies) gstate = Wave (level + 1) (createAsteroids (3 + level) (round (elapsedTime gstate))) []

-- creates a list of asteroids with a random position and direction with the array length being the given integer in the argument.
createAsteroids :: Int -> Int -> [Asteroid]
createAsteroids 0 _ = []
createAsteroids count gen = asteroid : createAsteroids (count - 1) (gen + 200)
  where asteroid = Asteroid (Position (Point xPos yPos)) (Vector xDir yDir) size
        xPos = fst $ uniformR (0 :: Int, 1280 :: Int) (mkStdGen gen)
        yPos = fst $ uniformR (0 :: Int, 720 :: Int) (mkStdGen (gen + 100))
        xDir = fst $ uniformR (0 :: Float, 3 :: Float) (mkStdGen gen)
        yDir = fst $ uniformR (0 :: Float, 3 :: Float) (mkStdGen (gen + 100))
        size = fst $ uniformR (0 :: Int, 6 :: Int) (mkStdGen gen)
        
createEnemies :: Int -> [EnemyShip]
createEnemies = undefined







-- | Handle user input
input :: Event -> GameState -> IO GameState
input e gstate = return (inputKey e gstate)

inputKey :: Event -> GameState -> GameState
inputKey (EventKey (Char c) _ _ _) gstate
  = -- If the user presses a character key, show that one
    gstate { infoToShow = ShowAChar c }
inputKey _ gstate = gstate -- Otherwise keep the same