module Asteroids.Sounds
  ( makeSounds
  , resumeSounds
  , startSounds
  , playBufferedSound
  ) where

import Prelude

import Asteroids.Types (Phase(..), Sounds, State)
import Audio.WebAudio.AudioBufferSourceNode (defaultStartOptions, setBuffer, startBufferSource)
import Audio.WebAudio.AudioParam (getValue, setValue, setValueAtTime)
import Audio.WebAudio.BaseAudioContext (createBufferSource, createGain, createOscillator, currentTime, decodeAudioData, destination, newAudioContext, resume)
import Audio.WebAudio.GainNode (gain)
import Audio.WebAudio.Oscillator (OscillatorType(..), frequency, setOscillatorType, startOscillator)
import Audio.WebAudio.Types (AudioBuffer, AudioContext, connect)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.HTTP.Method (Method(..))
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Timer (setTimeout)
import Web.Event.EventTarget (addEventListener, eventListener)
import Web.XHR.EventTypes (load)
import Web.XHR.ResponseType (arrayBuffer)
import Web.XHR.XMLHttpRequest as XHR

makeSounds :: Effect Sounds
makeSounds = do
  context <- newAudioContext

  beepOscillator <- createOscillator context
  setOscillatorType Square beepOscillator
  startOscillator 0.0 beepOscillator

  beepGain <- createGain context
  setValue 0.0 =<< gain beepGain

  masterGain <- createGain context
  setValue 0.5 =<< gain masterGain

  connect beepOscillator beepGain
  connect beepGain masterGain

  connect masterGain =<< destination context

  pure
    { context
    , beepOscillator
    , beepGain
    , shootBuffer: Nothing
    , explosionBuffer: Nothing
    , masterGain
    }

-- | Browsers keep audio suspended until the user interacts with the page, so
-- | call this from an input handler. Calling it again does no harm.
resumeSounds :: Sounds -> Effect Unit
resumeSounds sounds = resume sounds.context

-- | Sounds the heartbeat once a second while a ship is in play.
playBeep :: Ref State -> Effect Unit
playBeep ref = do
  state <- Ref.read ref
  let s = state.sounds

  pitch <- frequency s.beepOscillator
  f <- getValue pitch
  setValue (if f == 55.0 then 53.0 else 55.0) pitch

  case state.phase of
    Playing _ -> do
      t <- currentTime s.context
      volume <- gain s.beepGain
      _ <- setValueAtTime 1.0 t volume
      _ <- setValueAtTime 0.0 (t + 0.2) volume
      pure unit
    _ -> pure unit

  void $ setTimeout 1000 (playBeep ref)

-- | Loads the sound effects and starts the heartbeat.
startSounds :: Ref State -> Effect Unit
startSounds ref = do
  { sounds } <- Ref.read ref

  loadAudioBuffer "shoot.wav" sounds.context \buffer ->
    Ref.modify_ (_ { sounds { shootBuffer = Just buffer } }) ref

  loadAudioBuffer "explosion.wav" sounds.context \buffer ->
    Ref.modify_ (_ { sounds { explosionBuffer = Just buffer } }) ref

  playBeep ref

-- | Fetches and decodes a sound file. If that fails, we never call `cont`, and
-- | the game carries on without the sound.
loadAudioBuffer :: String -> AudioContext -> (AudioBuffer -> Effect Unit) -> Effect Unit
loadAudioBuffer url context cont = do
  request <- XHR.xmlHttpRequest arrayBuffer
  listener <- eventListener \_ -> do
    status <- XHR.status request
    when (status == 200) do
      body <- XHR.response request
      for_ body \bytes -> decodeAudioData context bytes cont \_ -> pure unit
  addEventListener load listener false (XHR.toEventTarget request)
  XHR.open (Left GET) url request
  XHR.send request

playBufferedSound :: Sounds -> Maybe AudioBuffer -> Effect Unit
playBufferedSound sounds buffer =
  for_ buffer \b -> do
    node <- createBufferSource sounds.context
    connect node sounds.masterGain
    setBuffer b node
    startBufferSource defaultStartOptions node
