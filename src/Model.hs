-- | This module contains the data types
--   which represent the state of the game
module Model where
import qualified Data.Semigroup as Lives

{--
data InfoToShow = ShowNothing
                | ShowANumber Int
                | ShowAChar   Char

nO_SECS_BETWEEN_CYCLES :: Float
nO_SECS_BETWEEN_CYCLES = 5

data GameState = GameState {
                   infoToShow  :: InfoToShow
                 , elapsedTime :: Float
                 }

initialState :: GameState
initialState = GameState ShowNothing 0
--}





data Wave = Wave { level :: Int, 
                   asteroids :: [Asteroid],
                   enemies :: [EnemyShip] }

data Asteroid = Asteroid {positionA :: Position,
                          directionA :: Direction,
                          sizeA :: Int,
                          velocityA :: Velocity}

data EnemyShip = EnemyShip Position

data Position = Position {point :: Point}
data Direction = Vector { xV :: Float, yV :: Float }

data Point = Point { xP :: Float, yP :: Float }


initialState :: GameState
initialState = GameState 0 0 (Player (Position (Point 0 0)) (Vector 0 1) (Lives 3) (Speed 0)) initialWave [] Play

initialWave :: Wave
initialWave = Wave 0 [] []

class Positioned a where
  getPosition :: a -> Point
  move :: a -> Direction -> a

instance Positioned Position where
  getPosition (Position (Point x y)) = Point x y
  move (Position (Point x1 y1)) (Vector x2 y2) = Position (Point (x1 + x2) (y1 + y2))

instance Eq Asteroid where
  Asteroid (Position pos1) dir1 size1 (Speed vel1) == Asteroid (Position pos2) dir2 size2 (Speed vel2) = (pos1 == pos2) && (dir1 == dir2) && (size1 == size2) && (vel1 == vel2)

instance Eq Point where
  Point x1 y1 == Point x2 y2 = x1 == x2 && y1 == y2

instance Eq Direction where
  Vector x1 y1 == Vector x2 y2 = x1 == x2 && y1 == y2

instance Eq Status where
  Play == Play = True 
  Pause == Pause = True
  GameOver == GameOver = True
  HighScores == HighScores = True 
  _ == _ = False

instance Eq Bullet where
  Bullet (Position pos1) b1 c1 (Speed vel1) == Bullet (Position pos2) b2 c2 (Speed vel2) = pos1 == pos2 && b1 == b2 && c1 == c2 && vel1 == vel2


data Player = Player {positionP :: Position,
                      directionP :: Direction,
                      livesP :: Lives,
                      velocityP :: Velocity}

data GameState = GameState {score :: Int,
                            elapsedTime :: Float,
                            player :: Player,
                            wave :: Wave,
                            bullets :: [Bullet],
                            status :: Status}


data Bullet = Bullet {positionB :: Position,
                      directionB :: Direction,
                      isPlayerBullet :: Bool,
                      velocityB :: Velocity}

data PowerUp = SpeedBoost Position | TripleShot Position | Pierce Position | Shield Position

newtype Lives = Lives {count :: Int}

newtype Velocity = Speed {vel :: Float}

data Status = Play | Pause | GameOver | HighScores

data FileScoreStatus = NotDead | DeadNotUpdated | DeadUpdated