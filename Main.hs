module Main where

main :: IO ()
main = undefined

class Positioned a where
  getPosition :: a -> Point
  move :: a -> Direction -> a

instance Positioned Position where
  getPosition (Position (Point x y)) = Point x y
  move (Position (Point x1 y1)) (Vector (Point x2 y2)) = Position (Point (x1 + x2) (y1 + y2))




data Position = Position Point
data Direction = Vector Point

data Point = Point Float Float
data World = World Player Wave ScoreBoard

data Player = Player Position Direction Lives

data Asteroid = Asteroid Position

data EnemyShip = EnemyShip Position

data Wave = Wave [Asteroid] [EnemyShip]

data GameState = GameState ElapsedTime

data Bullet = Bullet Position Direction

data PowerUp = SpeedBoost Position | TripleShot Position | Pierce Position | Shield Position

data ScoreBoard = ScoreBoard Score Lives ElapsedTime

newtype Score = Score Int
newtype Lives = Lives Int
newtype ElapsedTime = Time Float