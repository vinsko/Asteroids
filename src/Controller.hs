-- | This module defines how the state changes
--   in response to time and user input
module Controller where

import Model
import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Game
import System.Random



-- | Handle one iteration of the game
step :: Float -> GameState -> IO GameState
step secs gstate@(GameState score_ elapsedTime_ player_ wave_ bullets_ status_) = do case status_ of
                                                                                       Pause -> return gstate
                                                                                       _ -> do return (updatePositions gstate) {elapsedTime = elapsedTime_ + secs}

updatePositions :: GameState -> GameState
updatePositions gstate@(GameState {player = player_, wave = wave_, bullets = bullets_}) = gstate {player = updatePlayerPos player_, bullets = updateBulletPos bullets_}

updateBulletPos :: [Bullet] -> [Bullet] 
updateBulletPos [] = []
updateBulletPos (b@(Bullet (Position (Point x y)) _ _ (Speed vel)):bs) = b {positionB = Position posUpdate} : updateBulletPos bs
  where posUpdate = Point (x + xUpdate) (y + yUpdate)
        xUpdate = xV (directionB b) * vel
        yUpdate = yV (directionB b) * vel

updatePlayerPos :: Player -> Player
updatePlayerPos p@(Player (Position (Point x y)) _ _ (Speed vel)) = p {positionP = Position posUpdate}
  where posUpdate = Point (x + xUpdate) (y + yUpdate)
        xUpdate = xV (directionP p) * vel
        yUpdate = yV (directionP p) * vel

updateWavePos :: Wave -> Wave
updateWavePos = undefined

--to do: check if enemyship collides with player
playerCollision :: GameState -> Bool
playerCollision GameState {player = p@(Player pos _ _ _), wave = w@(Wave _ astlist _), bullets = b} = bulletHit || asteroidHit
  where enemybullets = filter (\x -> not $ isPlayerBullet x) b
        enemybulletposition = map (\(Bullet (Position bulletpoint) _ _ _) -> bulletpoint) enemybullets
        bulletHit = any (<= 3) (map (calcLength (point pos)) enemybulletposition) -- calculates the length between the bullet and the player and then checks whether the radius of the player is bigger than the length between the 2 points
        asteroidHit = any (\(x,xs) -> x + 3 > xs) [ (size, round (calcLength (point pos) astpoint)) | (size,astpoint) <- asteroidInfoPair] --calculates length between 2 positions, then check whether the distance is smaller than both radiuses
        asteroidInfoPair = map (\(Asteroid pos _ size _) -> (size,point pos)) astlist --maps the asteroid list into a pair of size and position


calcLength :: Model.Point -> Model.Point -> Float
calcLength (Point x1 y1) (Point x2 y2) = sqrt (xDiff + yDiff)
  where
    xDiff = square (x1 - x2)
    yDiff = square (y1 - y2)
    square z = z * z

asteroidCollision :: GameState -> GameState
asteroidCollision gstate@GameState {wave = w@(Wave _ astlist _), bullets = b@(Bullet pos _ friendly _)} = gstate {wave = w{asteroids = astlist}}
astlist = map asteroidDestroy AsteroidsHit
  where AsteroidsHit = filter (\x -> calcLength pos (position x) <= size x) astlist
        UpdatedWave = asteroidDestroy astlist AsteroidsHit

asteroidDestroy :: Wave -> [Asteroid] -> Wave 
asteroidDestroy wave [] = wave
asteroidDestroy wave [x:xs] = (asteroidDestroy (filter (\a -> a != x) (asteroids wave)) xs) ++ splitAsteroids
  where splitAsteroids = case sizeA x of
                           1 -> []
                           _ -> asteroidSplit x

asteroidSplit :: Asteroid -> [Asteroid]
asteroidSplit asteroid@(Asteroid pos@(Position point) _ _ size) = map (\(Asteroid _ dir _) -> Asteroid pos dir (size - 1)) asteroidList
  where asteroidList = createAsteroids 2 (x point * y point)

-- increases the wave level by one
-- has the elapsedTime as generator in order to create some sort of randomness.

-- toevoegen: level / 3 = number of enemies in createEnemies
updateWave :: Wave -> GameState -> Wave 
updateWave (Wave level asteroids enemies) gstate = Wave (level + 1) (createAsteroids (3 + level) (round (elapsedTime gstate))) []

-- creates a list of asteroids with a random position and direction with the array length being the given integer in the argument.
createAsteroids :: Int -> Int -> [Asteroid]
createAsteroids 0 _ = []
createAsteroids count gen = asteroid : createAsteroids (count - 1) (gen + 200)
  where asteroid = Asteroid (Position (Point xPos yPos)) (Vector (xDir/dirLength) (yDir/dirLength)) size (Speed velocity)
        xPos = fromIntegral (fst $ uniformR (0 :: Int, 1280 :: Int) (mkStdGen gen))
        yPos = fromIntegral (fst $ uniformR (0 :: Int, 720 :: Int) (mkStdGen (gen + 100)))
        xDir = fst $ uniformR (-1 :: Float, 1 :: Float) (mkStdGen gen)
        yDir = fst $ uniformR (-1 :: Float, 1 :: Float) (mkStdGen (gen + 100))
        dirLength = calcLength (Point xDir yDir) (Point 0 0)
        velocity = fst $ uniformR (0 :: Float, 3 :: Float) (mkStdGen gen)
        size = fst $ uniformR (0 :: Int, 6 :: Int) (mkStdGen gen)
        
createEnemies :: Int -> [EnemyShip]
createEnemies = undefined

-- | Handle user input
input :: Event -> GameState -> IO GameState
input e gstate = return (inputKey e gstate)

inputKey :: Event -> GameState -> GameState
inputKey (EventKey (Char c) Down _ _) gstate = case c of
                                              'w' -> moveForward gstate (player gstate)
                                              's' -> moveBackwards gstate (player gstate)
                                              'a' -> moveLeft gstate (player gstate)
                                              'd' -> moveRight gstate (player gstate)
                                              'p' -> pauseGame gstate
                                              _  -> gstate
inputKey (EventKey (SpecialKey KeyLeft) _ _ _) gstate = moveLeft gstate (player gstate)
inputKey (EventKey (SpecialKey KeyRight) _ _ _) gstate = moveRight gstate (player gstate)
inputKey (EventKey (SpecialKey KeyUp) _ _ _) gstate = moveForward gstate (player gstate)
inputKey (EventKey (SpecialKey KeyDown) _ _ _) gstate = moveBackwards gstate (player gstate)
inputKey (EventKey (SpecialKey KeySpace ) Down _ _) gstate = shootBullet gstate
inputKey _ gstate = gstate

--pause the game
pauseGame :: GameState -> GameState
pauseGame gstate@(GameState {status = status}) | status == Play = gstate {status = Pause}
                                               | status == Pause = gstate {status = Play}
                                               | otherwise = gstate

shootBullet :: GameState -> GameState
shootBullet gstate@(GameState {player = p@(Player pos dir _ _), bullets = bulletlist}) = gstate {bullets = (Bullet pos dir True (Speed 20)) : bulletlist}

--increase velocity
moveForward :: GameState -> Player -> GameState
moveForward gstate (Player a b c (Speed v)) = gstate {player = Player a b c (Speed (v+1))}

--decrease velocity
moveBackwards :: GameState -> Player -> GameState
moveBackwards gstate (Player a b c (Speed v)) | v >= 1 = gstate {player = Player a b c (Speed (v-1))}
                                              | otherwise = gstate {player = Player a b c (Speed v)}

moveLeft :: GameState -> Player -> GameState
moveLeft gstate (Player a dir b c) = gstate {player = Player a (rotateVector dir 10) b c}

moveRight :: GameState -> Player -> GameState
moveRight gstate (Player a dir b c) = gstate {player = Player a (rotateVector dir (-10)) b c}

--counterclockwise rotation by the given amount of degrees
rotateVector :: Direction -> Float -> Direction
rotateVector (Vector x y) degrees = (Vector xR yR)
  where xR = x * (cos(radians)) - y * (sin(radians))
        yR = x * (sin(radians)) + y * (cos(radians))
        radians = (pi / 180) * degrees