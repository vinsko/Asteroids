-- | This module defines how the state changes
--   in response to time and user input
module Controller where

import Model
import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Game
import System.Random



-- | Handle one iteration of the game
step :: Float -> GameState -> IO GameState
step secs gstate
  | elapsedTime gstate + secs > nO_SECS_BETWEEN_CYCLES
  = -- We show a new random number
    do randomNumber <- randomIO
       let newNumber = abs randomNumber `mod` 10
       return $ GameState (ShowANumber newNumber) 0
  | otherwise
  = -- Just update the elapsed time
    return $ gstate { elapsedTime = elapsedTime gstate + secs }

playerCollision :: GameState -> GameState
playerCollision GameState {wave = w, bullets = b} = 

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