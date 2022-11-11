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
data Direction = Vector Float Float

data Point = Point { x :: Float, y :: Float }


initialState :: GameState
initialState = GameState 32410 0 (Player (Position (Point 0 0)) (Vector 0 1) (Lives 3) (Speed 0)) initialWave []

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



data Player = Player {positionP :: Position,
                      directionP :: Direction,
                      livesP :: Lives,
                      velocityP :: Velocity}

data GameState = GameState {score :: Int,
                            elapsedTime :: Float,
                            player :: Player,
                            wave :: Wave,
                            bullets :: [Bullet]}

data Bullet = Bullet Position Direction Bool Velocity

data PowerUp = SpeedBoost Position | TripleShot Position | Pierce Position | Shield Position

newtype Lives = Lives Int

newtype Velocity = Speed Float

