-- | This module defines how the state changes
--   in response to time and user input
module Controller where

import Model
import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Game
import System.Random
import System.IO
import Data.List (elemIndex)


-- | Handle one iteration of the game
step :: Float -> GameState -> IO GameState
step secs gstate@(GameState score_ elapsedTime_ player_ wave_ bullets_ status_) =
  do case status_ of
       Pause -> return gstate
       GameOver -> return gstate
       HighScores -> return gstate
       _ -> do seed1 <- randomRIO (0 :: Int, 2^32 :: Int)
               seed2 <- randomRIO (0 :: Int, 30 :: Int)
               -- checks if wave needs to be updated and if there are any collisions
               let gstate' = updateWave wave_ seed1 gstate
                   gstatefirst'' = asteroidCollision gstate'
                   gstatesecond'' = enemyCollision gstatefirst''
                   playerCol = playerCollision gstatesecond''
                   gstate''' = playerDeath playerCol gstatesecond''
               -- write score to file if status == gameover
               gstate'''' <- writeFileScore (status gstate''' == GameOver) gstate'''
               -- 1 in 30 chance that the enemy performs some intelligent movements
               let gstate''''' = case seed2 of
                                   0 -> enemyIntelligence gstate'''' seed1
                                   _ -> gstate''''
               -- update positions of all data types that have a position along with a direction and a velocity
                   gstatefinal = updatePositions gstate'''''
               return gstatefinal {elapsedTime = elapsedTime_ + secs}
  

-- write score to file if game ends
writeFileScore :: Bool -> GameState -> IO GameState
writeFileScore bool gstate = do case bool of 
                                  False -> return gstate
                                  True -> do writeScore (score gstate) "../Asteroids/Scores.txt"
                                             return gstate

-- write score to file
writeScore :: Int -> FilePath -> IO ()
writeScore newScore path = do file <- readFileStrict path
                              scores <- return (map (\x -> read x :: Int) (words file))
                              updatedScores <- return (updateScore newScore scores)
                              writeFile path (convertToString updatedScores)

-- forces the readfile to be evaluated immediately, in order to prevent the error message: "resource busy (file is locked)"
readFileStrict :: FilePath -> IO String
readFileStrict name = do handle <- openFile name ReadMode
                         x <- hGetContentsStrict handle
                         return x

hGetContentsStrict :: Handle -> IO String
hGetContentsStrict h = do contents <- hGetContents h
                          length contents `seq` return contents

-- convert list of ints to string
convertToString :: [Int] -> String 
convertToString [] = ""
convertToString (x:xs) = show x ++ addSpace ++ convertToString xs
  where addSpace = case xs of
                     [] -> ""
                     _ -> " "

-- insert the new score into the existing highscores
updateScore :: Int -> [Int] -> [Int]
updateScore newScore [] = [newScore]
updateScore newScore (x:xs) | newScore > x = newScore : x : xs 
                            | otherwise = x : updateScore newScore xs 


-- removes a life and puts the player back in the middle
playerDeath :: Bool -> GameState -> GameState 
playerDeath True gstate@(GameState {player = p@(Player _ _ (Lives n) _)}) | n > 1 = gstate {player = Player (Position (Point 0 0)) (Vector 0 1) (Lives (n-1)) (Speed 0)}
                                                                          | otherwise = gstate {status = GameOver, player = p {livesP = (Lives 0)}}
playerDeath False gstate = gstate

-- updates the positions of the player, the asteroids, the enemies and the bullets
updatePositions :: GameState -> GameState
updatePositions gstate@(GameState {player = player_, wave = wave_, bullets = bullets_}) = gstate {player = updatePlayerPos player_, bullets = updateBulletPos bullets_, wave = updateWavePos wave_}

-- update bullet position
updateBulletPos :: [Bullet] -> [Bullet]
updateBulletPos [] = []
updateBulletPos (b@(Bullet (Position (Point x y)) _ _ (Speed vel)):bs) = b {positionB = Position posUpdate} : updateBulletPos bs
  where posUpdate = Point (x + xUpdate) (y + yUpdate)
        xUpdate = xV (directionB b) * vel
        yUpdate = yV (directionB b) * vel

-- update player position
updatePlayerPos :: Player -> Player
updatePlayerPos p@(Player (Position (Point x y)) _ _ (Speed vel)) = p {positionP = Position posUpdate}
  where posUpdate = Point updatedX updatedY
        updatedX = offScreenX (x + xUpdate) 8
        updatedY = offScreenY (y + yUpdate) 8
        xUpdate = xV (directionP p) * vel
        yUpdate = yV (directionP p) * vel

-- update positions of the data types in the wave 
updateWavePos :: Wave -> Wave
updateWavePos (Wave a asteroids enemies) = Wave a (updateAsteroidsPos asteroids) (updateEnemiesPos enemies)

-- update asteroid position
updateAsteroidsPos :: [Asteroid] -> [Asteroid]
updateAsteroidsPos [] = []
updateAsteroidsPos (a:as) = a {positionA = Position posUpdate} : updateAsteroidsPos as
  where posUpdate = Point updatedX updatedY
        updatedX = offScreenX (x + xUpdate) (fromIntegral $ sizeA a * 15)
        updatedY = offScreenY (y + yUpdate) (fromIntegral $ sizeA a * 15)
        x = xP (point (positionA a))
        y = yP (point (positionA a))
        xUpdate = xV (directionA a) * vel (velocityA a)
        yUpdate = yV (directionA a) * vel (velocityA a)

-- 2 functions that put a position to the other side of the screen if the position goes off the screen
offScreenX :: Float -> Float -> Float 
offScreenX x sizeObj | x > 640 + sizeObj = -640 - sizeObj
                     | x < -640 - sizeObj = 640 + sizeObj
                     | otherwise = x

offScreenY :: Float -> Float -> Float 
offScreenY y sizeObj | y > 360 + sizeObj = -360 - sizeObj
                     | y < -360 - sizeObj = 360 + sizeObj
                     | otherwise = y

-- update enemy position
updateEnemiesPos :: [EnemyShip] -> [EnemyShip]
updateEnemiesPos [] = []
updateEnemiesPos (e:es) = e {positionE = Position posUpdate} : updateEnemiesPos es
  where posUpdate = Point updatedX updatedY
        updatedX = offScreenX (x + xUpdate) (fromIntegral $ sizeE e)
        updatedY = offScreenY (y + yUpdate) (fromIntegral $ sizeE e)
        x = xP (point (positionE e))
        y = yP (point (positionE e))
        xUpdate = xV (directionE e) * vel (velocityE e)
        yUpdate = yV (directionE e) * vel (velocityE e)

-- the intelligence of the enemy, 1 / 30 chance it changes direction and shoots a bullet at the player
enemyIntelligence :: GameState -> Int -> GameState 
enemyIntelligence gstate@(GameState {wave = w@(Wave level _ e), player = Player posP _ _ _, bullets = b}) seed = gstate {wave = w {enemies = map snd enemiesIntel}, bullets = b ++ (map fst enemiesIntel)} 
  where enemiesIntel = enemyIntelligence' e seed posP

-- helper function of intelligence of the enemy
enemyIntelligence' :: [EnemyShip] -> Int -> Position -> [(Bullet,EnemyShip)]
enemyIntelligence' [] seed playerPos = []
enemyIntelligence' (x@(EnemyShip pos _ vel size):xs) seed (Position playerPoint) = (enemybullet,updatedEnemy) : enemyIntelligence' xs (seed + 200) (Position playerPoint)
  where enemybullet = Bullet pos (Vector (xDirB/dirLengthB) (yDirB/dirLengthB)) False (Speed 15)
        updatedEnemy = EnemyShip pos (Vector (xDirE/dirLengthE) (yDirE/dirLengthE)) vel size
        xDirE = fst $ uniformR (-1 :: Float, 1 :: Float) (mkStdGen seed)
        yDirE = fst $ uniformR (-1 :: Float, 1 :: Float) (mkStdGen (seed + 100))
        dirLengthE = calcLength (Point xDirE yDirE) (Point 0 0)
        xDirB = (xP playerPoint) - (xP (point pos))
        yDirB = (yP playerPoint) - (yP (point pos))
        dirLengthB = calcLength (Point (xP playerPoint) (yP playerPoint)) (Point (xP (point pos)) (yP (point pos)))

-- checks whether the player is hit by an enemy bullet, if it collides with an asteroid or if it collides with an enemy
playerCollision :: GameState -> Bool
playerCollision GameState {player = p@(Player posP _ _ _), wave = w@(Wave _ astlist enemies), bullets = b} = bulletHit || asteroidHit || enemyHit
  where enemybullets = filter (\x -> not $ isPlayerBullet x) b
        enemybulletposition = map (\(Bullet (Position bulletpoint) _ _ _) -> bulletpoint) enemybullets
        bulletHit = any (<= 8) (map (calcLength (point posP)) enemybulletposition) -- calculates the length between the bullet and the player and then checks whether the radius of the player is bigger than the length between the 2 points
        asteroidHit = any (\(x,xs) -> (x * 15) + 8 > xs) [(size, round (calcLength (point posP) astpoint)) | (size,astpoint) <- asteroidInfoPair] -- calculates length between 2 positions, then check whether the distance is smaller than both radiuses (Player radius is 8)
        asteroidInfoPair = map (\(Asteroid posA _ size _) -> (size,point posA)) astlist -- maps the asteroid list into a pair of size and position
        enemiesPos = map (\(EnemyShip posE _ _ _) -> point posE) enemies
        enemyHit  = any (\x -> calcLength x (point posP) <= 18) enemiesPos -- calculates if the distance between the player and any enemyship is smaller than the radius of the enemyship and the player (8 + 10)

-- function to calculate the length between 2 points
calcLength :: Model.Point -> Model.Point -> Float
calcLength (Point x1 y1) (Point x2 y2) = sqrt (xDiff + yDiff)
  where
    xDiff = square (x1 - x2)
    yDiff = square (y1 - y2)
    square z = z * z

-- updates the gamestate if enemies have collided with a bullet from the player
enemyCollision :: GameState -> GameState
enemyCollision gstate@GameState {score = score_, wave = w@(Wave _ _ enemieslist), bullets = b} = gstate {wave = snd updatedenemies, bullets = removedBullets, score = (fst updatedenemies) + score_}
  where enemybullets = filter isPlayerBullet b
        enemiesHitData = enemyHitList enemybullets enemieslist
        removedBullets = bulletDestroy b (map fst enemiesHitData)
        updatedenemies = enemyDestroy w (map snd enemiesHitData) 0

-- creates a list that contains the enemies that have been hit along with the bullet that hit the enemy
enemyHitList :: [Bullet] -> [EnemyShip] -> [(Bullet,EnemyShip)]
enemyHitList _ [] = []
enemyHitList [] _ = []
enemyHitList bullets (x:xs) | checkHit = bulletBoolPair ++ enemyHitList bullets xs
                            | otherwise = enemyHitList bullets xs
  where checkHit = any (==True) (map fst bulletBoolPairList)
        bulletBoolPair = map (\(_,b) -> (b,x)) (filter (\(a,b) -> a == True) bulletBoolPairList)
        bulletBoolPairList = map checkHitFunction bullets
        checkHitFunction = (\b@(Bullet pos _ _ _) -> ((calcLength (point pos) (point (positionE x)) <= 10), b))

-- removes the enemy from the enemy list in wave
enemyDestroy :: Wave -> [EnemyShip] -> Int -> (Int,Wave)
enemyDestroy wave [] score = (score,wave)
enemyDestroy (Wave l a enemies_) (x:xs) score = enemyDestroy updatedWave xs updatedScore
  where removedenemylist = filter (/= x) enemies_
        updatedScore = score + 2000
        updatedWave = Wave l a removedenemylist

asteroidCollision :: GameState -> GameState
asteroidCollision gstate@GameState {score = score_, wave = w@(Wave _ astlist _), bullets = b} = gstate {wave = snd updatedAsteroids, bullets = removedBullets, score = (fst updatedAsteroids) + score_}
  where enemybullets = filter isPlayerBullet b
        asteroidsHitData = asteroidHitList enemybullets astlist
        removedBullets = bulletDestroy b (map fst asteroidsHitData)
        updatedAsteroids = asteroidDestroy w (map snd asteroidsHitData) 0

-- creates a list that contains the asteroids that have been hit along with the bullet that hit the asteroid
asteroidHitList :: [Bullet] -> [Asteroid] -> [(Bullet,Asteroid)]
asteroidHitList _ [] = []
asteroidHitList [] _ = []
asteroidHitList bullets (x:xs) | checkHit = bulletBoolPair ++ asteroidHitList bullets xs
                               | otherwise = asteroidHitList bullets xs
  where checkHit = any (==True) (map fst bulletBoolPairList)
        bulletBoolPair = map (\(_,b) -> (b,x)) (filter (\(a,b) -> a == True) bulletBoolPairList)
        bulletBoolPairList = map checkHitFunction bullets
        checkHitFunction = (\b@(Bullet pos _ _ _) -> ((calcLength (point pos) (point (positionA x)) <= fromIntegral (sizeA x * 15)), b))

-- returns a list of bullets that consist of all but the ones that have hit an asteroid or enemy
bulletDestroy :: [Bullet] -> [Bullet] -> [Bullet]
bulletDestroy bullets [] = bullets
bulletDestroy bullets (x:xs) = bulletDestroy updatedBullets xs
  where updatedBullets = filter (/= x) bullets

-- removes the asteroid from the asteroid list in wave
asteroidDestroy :: Wave -> [Asteroid] -> Int -> (Int,Wave)
asteroidDestroy wave [] score = (score,wave)
asteroidDestroy (Wave l asteroids_ e) (x:xs) score = asteroidDestroy updatedWave xs updatedScore
  where removedastlist = filter (/= x) asteroids_
        updatedScore = score + ((sizeA x) * 50)
        updatedWave = Wave l (removedastlist ++ splitAsteroids) e
        splitAsteroids = case sizeA x of
                           1 -> []
                           _ -> asteroidSplit x

-- split an asteroid into 2 smaller ones of size = size-1
asteroidSplit :: Asteroid -> [Asteroid]
asteroidSplit asteroid@(Asteroid pos@(Position point) _ size vel) = map (\(Asteroid _ dir _ vel) -> Asteroid pos dir (size - 1) vel) asteroidList
  where asteroidList = createAsteroids 2 (round (xP point * yP point))

-- increases the wave level by one and creates the asteroids and enemies that are within that level
updateWave :: Wave -> Int -> GameState -> GameState
updateWave (Wave level [] enemies) seed gstate = gstate {wave = newWave}
  where newWave = Wave (level + 1) (createAsteroids (4 + level * 2) seed) (createEnemies (enemyCount level) (seed + 1))
updateWave _ _ gstate = gstate

-- integer that takes care of spawning enemies every 2 waves where amount of enemies = level / 2
enemyCount :: Int -> Int 
enemyCount n | n `mod` 2 == 0 = n `div` 2
             | otherwise = 0

-- creates a list of asteroids with a random position, direction, size and velocity with the array length being the given integer in the argument.
-- +100/+200 is done in order to change the seed
createAsteroids :: Int -> Int -> [Asteroid]
createAsteroids 0 _ = []
createAsteroids count gen = asteroid : createAsteroids (count - 1) (gen + 200)
  where asteroid = Asteroid (Position (Point xPosFinal yPosFinal)) (Vector (xDir/dirLength) (yDir/dirLength)) size (Speed velocity)
        xPos1 = fst $ uniformR (-640 :: Int, -160 :: Int) (mkStdGen gen)
        xPos2 = fst $ uniformR (160 :: Int, 640 :: Int) (mkStdGen gen)
        xPosFinal = case fst $ uniformR (0 :: Int, 1 :: Int) (mkStdGen gen) of
                      0 -> fromIntegral xPos1
                      1 -> fromIntegral xPos2
                      _ -> 0
        yPos1 = fst $ uniformR (-360 :: Int, -90 :: Int) (mkStdGen gen)
        yPos2 = fst $ uniformR (90 :: Int, 360 :: Int) (mkStdGen gen)
        yPosFinal = case fst $ uniformR (0 :: Int, 1 :: Int) (mkStdGen (gen + 100)) of
                      0 -> fromIntegral yPos1
                      1 -> fromIntegral yPos2
                      _ -> 0
        xDir = fst $ uniformR (-1 :: Float, 1 :: Float) (mkStdGen gen)
        yDir = fst $ uniformR (-1 :: Float, 1 :: Float) (mkStdGen (gen + 100))
        dirLength = calcLength (Point xDir yDir) (Point 0 0)
        velocity = fst $ uniformR (5 :: Float, 10 :: Float) (mkStdGen gen)
        size = fst $ uniformR (1 :: Int, 4 :: Int) (mkStdGen gen)

-- creates a list of enemies with a random position and direction with the array length being the given integer in the argument.
-- +100/+200 is done in order to change the seed
createEnemies :: Int -> Int -> [EnemyShip]
createEnemies 0 _ = []
createEnemies count gen = enemy : createEnemies (count - 1) (gen + 200)
  where enemy = EnemyShip (Position (Point xPosFinal yPosFinal)) (Vector (xDir / dirLength) (yDir / dirLength) ) (Speed velocity) 10
        xPos1 = fst $ uniformR (-640 :: Int, -480 :: Int) (mkStdGen gen)
        xPos2 = fst $ uniformR (480 :: Int, 640 :: Int) (mkStdGen gen)
        xPosFinal = case fst $ uniformR (0 :: Int, 1 :: Int) (mkStdGen gen) of
                      0 -> fromIntegral xPos1
                      1 -> fromIntegral xPos2
                      _ -> 0
        yPos1 = fst $ uniformR (-360 :: Int, -270 :: Int) (mkStdGen gen)
        yPos2 = fst $ uniformR (270 :: Int, 360 :: Int) (mkStdGen gen)
        yPosFinal = case fst $ uniformR (0 :: Int, 1 :: Int) (mkStdGen (gen + 100)) of
                      0 -> fromIntegral yPos1
                      1 -> fromIntegral yPos2
                      _ -> 0
        xDir = fst $ uniformR (-1 :: Float, 1 :: Float) (mkStdGen gen)
        yDir = fst $ uniformR (-1 :: Float, 1 :: Float) (mkStdGen (gen + 100))
        velocity = 10
        dirLength = calcLength (Point xDir yDir) (Point 0 0)
        size = 10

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

-- show the highscores
showHighScores :: GameState -> GameState
showHighScores gstate@(GameState {status = status}) | status == HighScores = gstate {status = GameOver}
                                                    | status == GameOver = gstate {status = HighScores}
                                                    | otherwise = gstate

-- pause the game
pauseGame :: GameState -> GameState
pauseGame gstate@(GameState {status = status}) | status == Play = gstate {status = Pause}
                                               | status == Pause = gstate {status = Play}
                                               | otherwise = gstate

-- resets the game
resetGame :: GameState -> GameState
resetGame gstate@(GameState {status = status}) | status == GameOver = initialState
                                               | otherwise = gstate

-- shoots a bullet
shootBullet :: GameState -> GameState
shootBullet gstate@(GameState {player = p@(Player pos dir _ _), bullets = bulletlist}) = gstate {bullets = (Bullet pos dir True (Speed 20)) : bulletlist}

-- increase velocity
moveForward :: GameState -> Player -> GameState
moveForward gstate (Player a b c (Speed v)) = gstate {player = Player a b c (Speed (v+1))}

-- decrease velocity
moveBackwards :: GameState -> Player -> GameState
moveBackwards gstate (Player a b c (Speed v)) | v >= 1 = gstate {player = Player a b c (Speed (v-1))}
                                                | otherwise = gstate {player = Player a b c (Speed v)}

-- rotates the player to the left
moveLeft :: GameState -> Player -> GameState
moveLeft gstate (Player a dir b c) = gstate {player = Player a (rotateVector dir 10) b c}

-- rotates the player to the right
moveRight :: GameState -> Player -> GameState
moveRight gstate (Player a dir b c) = gstate {player = Player a (rotateVector dir (-10)) b c}

--counterclockwise rotation by the given amount of degrees
rotateVector :: Direction -> Float -> Direction
rotateVector (Vector x y) degrees = (Vector xR yR)
  where xR = x * (cos(radians)) - y * (sin(radians))
        yR = x * (sin(radians)) + y * (cos(radians))
        radians = (pi / 180) * degrees