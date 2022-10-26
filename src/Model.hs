-- | This module contains the data types
--   which represent the state of the game
module Model where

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

data Asteroid = Asteroid {position :: Position,
                          direction :: Direction,
                          size :: Int,
                          velocity :: Velocity}

data EnemyShip = EnemyShip Position

data Position = Position {point :: Point}
data Direction = Vector Float Float

data Point = Point { x :: Int, y :: Int }


initialState :: GameState
initialState = GameState 0 0 (Player (Position (Point 0 0)) (Vector 0 1) (Lives 3) (Speed 0)) initialWave []

initialWave :: Wave
initialWave = Wave 0 [] []

class Positioned a where
  getPosition :: a -> Point
  move :: a -> Direction -> a

instance Positioned Position where
  getPosition (Position (Point x y)) = Point x y
  move (Position (Point x1 y1)) (Vector x2 y2) = Position (Point (x1 + round x2) (y1 + round y2))

data Player = Player Position Direction Lives Velocity

data GameState = GameState {score :: Int,
                            elapsedTime :: Float,
                            player :: Player,
                            wave :: Wave,
                            bullets :: [Bullet]}

data Bullet = Bullet Position Direction Bool Velocity

data PowerUp = SpeedBoost Position | TripleShot Position | Pierce Position | Shield Position

newtype Lives = Lives Int

newtype Velocity = Speed Float

