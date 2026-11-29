module Asteroids.Types where

import Audio.WebAudio.Types (AudioBuffer, AudioContext, GainNode, OscillatorNode)
import Data.Maybe (Maybe)

data Phase = GameOver | Playing Ship | Crashing Ship Int | Respawning Int

type Moveable m =
  { x :: Number
  , y :: Number
  , dx :: Number
  , dy :: Number
  , r :: Number
  | m
  }

type Ship = Moveable (dir :: Number)

type Asteroid = Moveable (path :: Array Number, spin :: Number, dir :: Number)

type Missile = Moveable (fuse :: Int)

type Controls =
  { thrust :: Number
  , left :: Boolean
  , right :: Boolean
  }

type Sounds =
  { context :: AudioContext
  , beepOscillator :: OscillatorNode
  , beepGain :: GainNode
  , shootBuffer :: Maybe AudioBuffer
  , explosionBuffer :: Maybe AudioBuffer
  , masterGain :: GainNode
  }

type State =
  { w :: Number
  , h :: Number
  , phase :: Phase
  , nships :: Int
  , score :: Int
  , asteroids :: Array Asteroid
  , missiles :: Array Missile
  , controls :: Controls
  , sounds :: Sounds
  }
