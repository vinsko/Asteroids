module Main where

main :: IO ()
main = undefined

data Position = Point Float Float
data Direction = Vector Float Float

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