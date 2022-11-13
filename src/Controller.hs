-- | This module defines how the state changes
--   in response to time and user input
module Controller where

import Model
import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Game
import System.Random
import System.IO


-- | Handle one iteration of the game
step :: Float -> GameState -> IO GameState
step secs gstate@(GameState score_ elapsedTime_ player_ wave_ bullets_ status_) =
  do case status_ of
       Pause -> return gstate
       GameOver -> return gstate
       HighScores -> return gstate
       _ -> do seed <- randomRIO (0 :: Int, 2^32 :: Int)
               let gstate' = updateWave wave_ seed gstate
                   gstate'' = asteroidCollision gstate'
                   playerCol = playerCollision gstate''
                   gstate''' = playerDeath playerCol gstate''

               gstate'''' <- writeFileScore (status gstate''' == GameOver) gstate'''
               let gstate''''' = updatePositions gstate''''
                   --visual = asteroidDestroy (Wave 2 [(Asteroid (Position (Point 0 0)) (Vector 0 1) 2 (Speed 0))] []) [(Asteroid (Position (Point 0 0)) (Vector 0 1) 2 (Speed 0))]
               --print (length (asteroids visual))
               
                 
               return gstate''''' {elapsedTime = elapsedTime_ + secs}

--write score to file if game ends
writeFileScore :: Bool -> GameState -> IO GameState
writeFileScore bool gstate = do case bool of 
                                  False -> return gstate
                                  True -> do writeScore (score gstate) "../Asteroids/Scores.txt"
                                             return gstate

--write score to file
writeScore :: Int -> FilePath -> IO ()
writeScore newScore path = do handle <- openFile path ReadMode
                              file <- readFile path
                              scores <- return (map (\x -> read x :: Int) (words file))
                              hClose handle
                              handle2 <- openFile path WriteMode
                              updatedScores <- return (updateScore newScore scores)
                              writeFile path (convertToString updatedScores)
                              hClose handle2

--convert list of ints to string
convertToString :: [Int] -> String 
convertToString [] = ""
convertToString (x:xs) = show x ++ addSpace ++ convertToString xs
  where addSpace = case xs of
                     [] -> ""
                     _ -> " "
--insert the new score into the existing highscores
updateScore :: Int -> [Int] -> [Int]
updateScore newScore [] = [newScore]
updateScore newScore (x:xs) | newScore > x = newScore : x : xs 
                            | otherwise = x : updateScore newScore xs 


--Removes a life and puts the player back in the middle
playerDeath :: Bool -> GameState -> GameState 
playerDeath True gstate@(GameState {player = p@(Player _ _ (Lives n) _)}) | n > 1 = gstate {player = Player (Position (Point 0 0)) (Vector 0 1) (Lives (n-1)) (Speed 0)}
                                                                          | otherwise = gstate {status = GameOver, player = p {livesP = (Lives 0)}}
playerDeath False gstate = gstate

updatePositions :: GameState -> GameState
updatePositions gstate@(GameState {player = player_, wave = wave_, bullets = bullets_}) = gstate {player = updatePlayerPos player_, bullets = updateBulletPos bullets_, wave = updateWavePos wave_}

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
updateWavePos (Wave a asteroids enemies) = Wave a (updateAsteroidsPos asteroids) (updateEnemyPos enemies)

updateAsteroidsPos :: [Asteroid] -> [Asteroid]
updateAsteroidsPos [] = []
updateAsteroidsPos (a:as) = a {positionA = Position posUpdate} : updateAsteroidsPos as
  where posUpdate = Point (x + xUpdate) (y + yUpdate)
        x = xP (point (positionA a))
        y = yP (point (positionA a))
        xUpdate = xV (directionA a) * vel (velocityA a)
        yUpdate = yV (directionA a) * vel (velocityA a)

updateEnemyPos :: [EnemyShip] -> [EnemyShip]
updateEnemyPos enemies = enemies

--to do: check if enemyship collides with player
playerCollision :: GameState -> Bool
playerCollision GameState {player = p@(Player pos _ _ _), wave = w@(Wave _ astlist _), bullets = b} = bulletHit || asteroidHit
  where enemybullets = filter (\x -> not $ isPlayerBullet x) b
        enemybulletposition = map (\(Bullet (Position bulletpoint) _ _ _) -> bulletpoint) enemybullets
        bulletHit = any (<= 3) (map (calcLength (point pos)) enemybulletposition) -- calculates the length between the bullet and the player and then checks whether the radius of the player is bigger than the length between the 2 points
        asteroidHit = any (\(x,xs) -> (x * 15) + 8 > xs) [ (size, round (calcLength (point pos) astpoint)) | (size,astpoint) <- asteroidInfoPair] --calculates length between 2 positions, then check whether the distance is smaller than both radiuses
        asteroidInfoPair = map (\(Asteroid pos _ size _) -> (size,point pos)) astlist --maps the asteroid list into a pair of size and position


calcLength :: Model.Point -> Model.Point -> Float
calcLength (Point x1 y1) (Point x2 y2) = sqrt (xDiff + yDiff)
  where
    xDiff = square (x1 - x2)
    yDiff = square (y1 - y2)
    square z = z * z

asteroidCollision :: GameState -> GameState
asteroidCollision gstate@GameState {score = score_, wave = w@(Wave _ astlist _), bullets = b} = gstate {wave = snd updatedAsteroids, bullets = removedBullets, score = (fst updatedAsteroids) + score_}
  where asteroidsHitData = asteroidHitList b astlist
        removedBullets = bulletDestroy b (map fst asteroidsHitData)
        updatedAsteroids = asteroidDestroy w (map snd asteroidsHitData) 0

--creates a list that contains of the asteroids that have been hit along with the bullet that hit the asteroid
asteroidHitList :: [Bullet] -> [Asteroid] -> [(Bullet,Asteroid)]
asteroidHitList _ [] = []
asteroidHitList [] _ = []
asteroidHitList bullets (x:xs) | checkHit = bulletBoolPair ++ asteroidHitList bullets xs
                               | otherwise = asteroidHitList bullets xs
  where checkHit = any (==True) (map fst bulletBoolPairList)
        bulletBoolPair = map (\(_,b) -> (b,x)) (filter (\(a,b) -> a == True) bulletBoolPairList)
        bulletBoolPairList = map checkHitFunction bullets
        checkHitFunction = (\b@(Bullet pos _ friendly _) -> ((calcLength (point pos) (point (positionA x)) <= fromIntegral (sizeA x * 15)), b))


bulletDestroy :: [Bullet] -> [Bullet] -> [Bullet]
bulletDestroy bullets [] = bullets
bulletDestroy bullets (x:xs) = bulletDestroy updatedBullets xs
  where updatedBullets = filter (/= x) bullets

asteroidDestroy :: Wave -> [Asteroid] -> Int -> (Int,Wave)
asteroidDestroy wave [] score = (score,wave)
asteroidDestroy (Wave l asteroids_ e) (x:xs) score = asteroidDestroy updatedWave xs updatedScore
  where removedastlist = filter (/= x) asteroids_
        updatedScore = score + ((sizeA x) * 50)
        updatedWave = Wave l (removedastlist ++ splitAsteroids) e
        splitAsteroids = case sizeA x of
                           1 -> []
                           _ -> asteroidSplit x
-- 
--split an asteroid into 2 smaller ones of size = size-1
asteroidSplit :: Asteroid -> [Asteroid]
asteroidSplit asteroid@(Asteroid pos@(Position point) _ size vel) = map (\(Asteroid _ dir _ vel) -> Asteroid pos dir (size - 1) vel) asteroidList
  where asteroidList = createAsteroids 2 (round (xP point * yP point))

-- increases the wave level by one

-- toevoegen: level / 3 = number of enemies in createEnemies
updateWave :: Wave -> Int -> GameState -> GameState
updateWave (Wave level [] enemies) seed gstate = gstate {wave = newWave}
  where newWave = Wave (level + 1) (createAsteroids (3 + level) seed) []
updateWave _ _ gstate = gstate
  

-- creates a list of asteroids with a random position and direction with the array length being the given integer in the argument.
createAsteroids :: Int -> Int -> [Asteroid]
createAsteroids 0 _ = []
createAsteroids count gen = asteroid : createAsteroids (count - 1) (gen + 200)
  where asteroid = Asteroid (Position (Point xPos yPos)) (Vector (xDir/dirLength) (yDir/dirLength)) size (Speed velocity)
        xPos = fromIntegral (fst $ uniformR (-640 :: Int, 640 :: Int) (mkStdGen gen))
        yPos = fromIntegral (fst $ uniformR (-360 :: Int, 360 :: Int) (mkStdGen (gen + 100)))
        xDir = fst $ uniformR (-1 :: Float, 1 :: Float) (mkStdGen gen)
        yDir = fst $ uniformR (-1 :: Float, 1 :: Float) (mkStdGen (gen + 100))
        dirLength = calcLength (Point xDir yDir) (Point 0 0)
        velocity = fst $ uniformR (0 :: Float, 6 :: Float) (mkStdGen gen)
        size = fst $ uniformR (1 :: Int, 4 :: Int) (mkStdGen gen)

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
                                                'r' -> resetGame gstate
                                                'h' -> showHighScores gstate
                                                _  -> gstate
inputKey (EventKey (SpecialKey KeyLeft) _ _ _) gstate = moveLeft gstate (player gstate)
inputKey (EventKey (SpecialKey KeyRight) _ _ _) gstate = moveRight gstate (player gstate)
inputKey (EventKey (SpecialKey KeyUp) _ _ _) gstate = moveForward gstate (player gstate)
inputKey (EventKey (SpecialKey KeyDown) _ _ _) gstate = moveBackwards gstate (player gstate)
inputKey (EventKey (SpecialKey KeySpace ) Down _ _) gstate = shootBullet gstate
inputKey _ gstate = gstate


showHighScores :: GameState -> GameState
showHighScores gstate@(GameState {status = status}) | status == HighScores = gstate {status = GameOver}
                                                    | status == GameOver = gstate {status = HighScores}
                                                    | otherwise = gstate

--pause the game
pauseGame :: GameState -> GameState
pauseGame gstate@(GameState {status = status}) | status == Play = gstate {status = Pause}
                                               | status == Pause = gstate {status = Play}
                                               | otherwise = gstate

--resets the game
resetGame :: GameState -> GameState
resetGame gstate@(GameState {status = status}) | status == GameOver = initialState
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