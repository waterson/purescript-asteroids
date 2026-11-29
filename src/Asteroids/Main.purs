module Asteroids.Main (main) where

import Prelude

import Asteroids.Sounds (makeSounds, playBufferedSound, resumeSounds, startSounds)
import Asteroids.Types (Asteroid, Missile, Moveable, Phase(..), Ship, State)
import Control.Alternative (guard)
import Data.Array (any, filter, head, last, length, null, range, zip, (:))
import Data.Foldable (for_, sum)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Number (cos, pi, sin, sqrt, (%))
import Data.String (toLower)
import Data.Tuple (Tuple(..))
import Data.Unfoldable (replicateA)
import Effect (Effect, forE)
import Effect.Random (random, randomRange)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Timer (setInterval)
import Graphics.Canvas (CanvasElement, Context2D, arc, beginPath, fillPath, fillText, getCanvasElementById, getContext2D, lineTo, measureText, moveTo, rect, restore, rotate, save, setCanvasHeight, setCanvasWidth, setFillStyle, setFont, setLineWidth, setStrokeStyle, stroke, translate)
import Web.Event.Event (EventType(..))
import Web.Event.EventTarget (addEventListener, eventListener)
import Web.HTML (window)
import Web.HTML.Window (innerHeight, innerWidth, toEventTarget)
import Web.UIEvent.KeyboardEvent (KeyboardEvent, altKey, ctrlKey, key, metaKey)
import Web.UIEvent.KeyboardEvent as KeyboardEvent
import Web.UIEvent.KeyboardEvent.EventTypes (keydown, keyup)

main :: Effect Unit
main = do
  { w, h } <- viewportSize
  asteroids <- randomAsteroids w h
  sounds <- makeSounds
  ref <- Ref.new
    { w
    , h
    , phase: GameOver
    , nships: 3
    , score: 0
    , asteroids
    , missiles: []
    , controls: { thrust: 0.0, left: false, right: false }
    , sounds
    }

  resize ref
  listen (EventType "resize") \_ -> resize ref
  listen keydown \event ->
    for_ (KeyboardEvent.fromEvent event) (onKeyDown ref)
  listen keyup \event ->
    for_ (KeyboardEvent.fromEvent event) (onKeyUp ref)

  _ <- setInterval 33 (tick ref)
  startSounds ref
  where
  listen eventType handler = do
    listener <- eventListener handler
    target <- toEventTarget <$> window
    addEventListener eventType listener false target

-- | Returns a new ship in the middle of the canvas.
defaultShip :: Number -> Number -> Ship
defaultShip w h = { x: w / 2.0, y: h / 2.0, dir: 0.0, dx: 0.0, dy: 0.0, r: 10.0 }

-- | The maximum speed we'll allow for a ship.
maxSpeed :: Number
maxSpeed = 6.0

twoPi :: Number
twoPi = 2.0 * pi

-- | Creates a randomly located asteroid somewhere on the canvas.
randomAsteroid :: Number -> Number -> Effect Asteroid
randomAsteroid w h = do
  x <- randomRange 0.0 w
  y <- randomRange 0.0 h
  dx <- (*) <$> randomRange 1.0 2.0 <*> randomSign
  dy <- (*) <$> randomRange 1.0 2.0 <*> randomSign
  path <- replicateA 12 (randomRange 0.7 1.1)
  spin' <- randomRange (-0.1) 0.1
  pure { x, y, dx, dy, r: 50.0, path, spin: spin', dir: 0.0 }
  where
  randomSign = (\n -> if n < 0.5 then -1.0 else 1.0) <$> random

-- | Creates a new wave of asteroids.
randomAsteroids :: Number -> Number -> Effect (Array Asteroid)
randomAsteroids w h = replicateA 10 (randomAsteroid w h)

viewportSize :: Effect { w :: Number, h :: Number }
viewportSize = do
  win <- window
  w <- toNumber <$> innerWidth win
  h <- toNumber <$> innerHeight win
  pure { w, h }

withCanvas :: (CanvasElement -> Effect Unit) -> Effect Unit
withCanvas action = getCanvasElementById "canvas" >>= \canvas -> for_ canvas action

-- | Handles window resizing by stretching the canvas to fit the
-- | viewport and updating our notion of how large the canvas is.
resize :: Ref State -> Effect Unit
resize ref = do
  { w, h } <- viewportSize
  withCanvas \canvas -> do
    setCanvasWidth canvas w
    setCanvasHeight canvas h
  Ref.modify_ (_ { w = w, h = h }) ref

-- | Handles key presses: held controls, firing and starting a game. The
-- | keyboard's auto-repeat events count, so holding the fire key keeps firing.
onKeyDown :: Ref State -> KeyboardEvent -> Effect Unit
onKeyDown ref event = do
  Ref.read ref >>= \{ sounds } -> resumeSounds sounds

  let pressed = toLower (key event)
      shortcut = ctrlKey event || altKey event || metaKey event

  Ref.modify_
    ( \s -> case pressed of
        "a" -> s { controls { left = true } }
        "s" -> s { controls { right = true } }
        "k" -> s { controls { thrust = 0.5 } }
        _ -> s
    )
    ref

  unless shortcut do
    state <- Ref.read ref
    case state.phase of
      Playing ship | pressed == "l" -> fire ref ship
      GameOver | pressed == " " -> startGame ref
      _ -> pure unit

-- | Handles key releases for keys that can be held down.
onKeyUp :: Ref State -> KeyboardEvent -> Effect Unit
onKeyUp ref event =
  Ref.modify_
    ( \s -> case toLower (key event) of
        "a" -> s { controls { left = false } }
        "s" -> s { controls { right = false } }
        "k" -> s { controls { thrust = 0.0 } }
        _ -> s
    )
    ref

fire :: Ref State -> Ship -> Effect Unit
fire ref ship = do
  state <- Ref.read ref
  let missile =
        { x: ship.x
        , y: ship.y
        , dx: ship.dx + 8.0 * cos (ship.dir - pi / 2.0)
        , dy: ship.dy + 8.0 * sin (ship.dir - pi / 2.0)
        , r: 1.0
        , fuse: 50
        }
  Ref.write (state { missiles = missile : state.missiles }) ref
  playBufferedSound state.sounds state.sounds.shootBuffer

startGame :: Ref State -> Effect Unit
startGame ref = do
  state <- Ref.read ref
  asteroids <- randomAsteroids state.w state.h
  Ref.write
    (state { phase = Respawning 11, nships = 3, score = 0, asteroids = asteroids })
    ref

-- | Handles a single animation frame.
tick :: Ref State -> Effect Unit
tick ref = do
  state <- Ref.read ref
  state' <- update state
  Ref.write state' ref
  render state

-- | Updates the world state.
update :: State -> Effect State
update state = do
  let -- These asteroids haven't been hit.
      unhit = do
        a <- state.asteroids
        guard $ not (any (\m -> hittest m a) state.missiles)
        pure $ move state.w state.h $ spin a

      -- These asteroids have been hit: split 'em.
      fragments = do
        a <- state.asteroids
        case head (filter (\m -> hittest m a) state.missiles) of
          Just m | a.r >= 20.0 ->
            let dx = m.dx / 10.0
                dy = m.dy / 10.0
            in
              [ a { dx = dx + 1.5 * a.dy, dy = dy + 1.5 * a.dx, r = a.r / 2.0 }
              , a { dx = dx - 1.5 * a.dy, dy = dy - 1.5 * a.dx, r = a.r / 2.0 }
              ]
          _ -> []

      asteroids = unhit <> fragments

      -- Remove any missiles that hit something.
      missiles = do
        m <- state.missiles
        guard $ not (any (hittest m) state.asteroids)
        let m' = burn m
        guard $ m'.fuse > 0
        pure $ move state.w state.h m'

  case state.phase of
    -- We check the field as it was at the start of the frame. So the hit that
    -- clears it still scores and explodes here, and the next frame starts a
    -- new wave.
    Playing ship | not (null state.asteroids) -> do
      let c = state.controls

          -- Update the ship based on any controls.
          dir = ship.dir
            + (if c.right then pi / 16.0 else 0.0)
            + (if c.left then -pi / 16.0 else 0.0)
          dx = clamp (-maxSpeed) maxSpeed (ship.dx + c.thrust * cos (dir - pi / 2.0))
          dy = clamp (-maxSpeed) maxSpeed (ship.dy + c.thrust * sin (dir - pi / 2.0))
          x = (state.w + ship.x + ship.dx) % state.w
          y = (state.h + ship.y + ship.dy) % state.h
          ship' = ship { x = x, y = y, dx = dx, dy = dy, dir = dir }

          -- Accumulate points for any hit asteroids.
          points = sum do
            a <- state.asteroids
            guard $ any (\m -> hittest m a) state.missiles
            pure $ if a.r >= 50.0 then 20 else if a.r >= 25.0 then 50 else 100

          -- Did the ship crash?
          crash = any (hittest ship') unhit

      when (crash || points > 0) $
        playBufferedSound state.sounds state.sounds.explosionBuffer

      pure $ state
        { phase = if crash then Crashing ship' 0 else Playing ship'
        , nships = if crash then state.nships - 1 else state.nships
        , missiles = missiles
        , asteroids = asteroids
        , score = state.score + points
        }

    Playing _ -> do
      wave <- randomAsteroids state.w state.h
      pure $ state { phase = Respawning 33, asteroids = wave, missiles = [] }

    Crashing ship step -> do
      let ship' = ship
            { x = (state.w + ship.x + ship.dx) % state.w
            , y = (state.h + ship.y + ship.dy) % state.h
            }
          phase
            | step <= 33 = Crashing ship' (step + 1)
            | state.nships > 0 = Respawning 33
            | otherwise = GameOver

      pure $ state { phase = phase, missiles = missiles, asteroids = asteroids }

    Respawning n | n > 0 ->
      pure $ state
        { phase = Respawning (n - 1), missiles = missiles, asteroids = asteroids }

    Respawning n -> do
      let center = (defaultShip state.w state.h) { r = 40.0 }
          phase =
            if any (hittest center) state.asteroids then Respawning n
            else Playing (defaultShip state.w state.h)

      pure $ state { phase = phase, missiles = missiles, asteroids = asteroids }

    GameOver ->
      pure $ state { missiles = missiles, asteroids = asteroids }

-- | Ticks down the fuse on a missile.
burn :: Missile -> Missile
burn missile = missile { fuse = missile.fuse - 1 }

-- | Checks to see if two Moveables have collided.
hittest :: forall m n. Moveable m -> Moveable n -> Boolean
hittest a b =
  let dx = a.x - b.x
      dy = a.y - b.y
  in sqrt (dx * dx + dy * dy) <= a.r + b.r

spin :: Asteroid -> Asteroid
spin a =
  let angle = a.dir + a.spin
  in a { dir = if angle > twoPi then angle - twoPi else angle }

-- | Moves a Moveable by updating its `x` and `y` coordinates by `dx`
-- | and `dy`, respectively.
move :: forall m. Number -> Number -> Moveable m -> Moveable m
move w h obj = obj
  { x = (w + obj.x + obj.dx) % w
  , y = (h + obj.y + obj.dy) % h
  }

-- | Renders the current state.
render :: State -> Effect Unit
render state = withCanvas \canvas -> do
  ctx <- getContext2D canvas
  setFillStyle ctx "#000000"
  fillPath ctx $ rect ctx { x: 0.0, y: 0.0, width: state.w, height: state.h }

  -- Draw the score
  save ctx
  setFillStyle ctx "#ffffff"
  setFont ctx "16px Hyperspace"
  fillText ctx (show state.score) 10.0 20.0
  restore ctx

  -- Draw the remaining ships
  forE 1 state.nships \i -> do
    let icon = (defaultShip 0.0 0.0) { x = 20.0 * toNumber i, y = 40.0 }
    renderShip ctx icon "#ffffff" false

  case state.phase of
    Playing ship -> renderShip ctx ship "#ffffff" (state.controls.thrust /= 0.0)
    Respawning _ -> renderShip ctx (defaultShip state.w state.h) "#555555" false
    Crashing ship step -> renderCrash ctx ship (toNumber step)
    GameOver -> renderGameOver ctx state.w state.h

  for_ state.asteroids (renderAsteroid ctx)
  for_ state.missiles (renderMissile ctx)

-- | Renders a ship.
renderShip :: Context2D -> Ship -> String -> Boolean -> Effect Unit
renderShip ctx ship color engines = do
  save ctx
  translate ctx { translateX: ship.x, translateY: ship.y }
  rotate ctx ship.dir
  setLineWidth ctx 1.0
  setStrokeStyle ctx color
  beginPath ctx
  moveTo ctx 0.0 (-10.0)
  lineTo ctx (-7.0) 10.0
  lineTo ctx 0.0 8.0
  lineTo ctx 7.0 10.0
  lineTo ctx 0.0 (-10.0)
  stroke ctx

  when engines do
    moveTo ctx (-4.0) 11.0
    lineTo ctx 0.0 15.0
    lineTo ctx 4.0 11.0
    stroke ctx

  restore ctx

-- | Renders an exploding ship, `i` frames into the crash.
renderCrash :: Context2D -> Ship -> Number -> Effect Unit
renderCrash ctx ship i = do
  save ctx
  translate ctx { translateX: ship.x, translateY: ship.y }
  rotate ctx ship.dir
  setLineWidth ctx 1.0
  setStrokeStyle ctx "#ffffff"

  piece (-i) (-i) (i * pi / 60.0) 0.0 (-10.0) (-7.0) 10.0
  piece i (-i) (-i * pi / 30.0) 0.0 (-10.0) 7.0 10.0
  piece (-i) i (-i * pi / 20.0) (-7.0) 10.0 0.0 8.0
  piece i i (i * pi / 15.0) 0.0 8.0 7.0 10.0

  restore ctx
  where
  -- One line of the ship, drifted by (tx, ty) and rotated.
  piece tx ty angle x0 y0 x1 y1 = do
    save ctx
    translate ctx { translateX: tx, translateY: ty }
    rotate ctx angle
    beginPath ctx
    moveTo ctx x0 y0
    lineTo ctx x1 y1
    stroke ctx
    restore ctx

-- | Renders an asteroid.
renderAsteroid :: Context2D -> Asteroid -> Effect Unit
renderAsteroid ctx asteroid = do
  save ctx

  setLineWidth ctx 1.0
  translate ctx { translateX: asteroid.x, translateY: asteroid.y }
  rotate ctx asteroid.dir

  setStrokeStyle ctx "#ffffff"
  beginPath ctx

  let n = length asteroid.path
      vertex (Tuple off i) =
        let theta = toNumber i * twoPi / toNumber n
        in { x: asteroid.r * off * cos theta, y: asteroid.r * off * sin theta }
      vertices = map vertex (zip asteroid.path (range 1 n))

  -- Start at the last vertex, so the outline closes.
  for_ (last vertices) \v -> moveTo ctx v.x v.y
  for_ vertices \v -> lineTo ctx v.x v.y

  stroke ctx

  restore ctx

-- | Renders a missile.
renderMissile :: Context2D -> Missile -> Effect Unit
renderMissile ctx missile = do
  save ctx
  setFillStyle ctx "#ffffff"
  fillPath ctx $ arc ctx
    { x: missile.x
    , y: missile.y
    , radius: 2.0
    , start: 0.0
    , end: twoPi
    , useCounterClockwise: false
    }
  restore ctx

-- | Renders the GAME OVER screen.
renderGameOver :: Context2D -> Number -> Number -> Effect Unit
renderGameOver ctx w h = do
  save ctx
  setFillStyle ctx "#ffffff"

  centerText "Game Over" 64 (-40.0)
  centerText "Controls" 20 0.0
  centerText "A = Rotate Left, S = Rotate Right" 14 20.0
  centerText "K = Thrust, L = Fire" 14 40.0
  centerText "Press the space bar to start" 16 120.0

  restore ctx
  where
  centerText :: String -> Int -> Number -> Effect Unit
  centerText text pixels y = do
    setFont ctx (show pixels <> "px Hyperspace")
    metrics <- measureText ctx text
    fillText ctx text (w / 2.0 - metrics.width / 2.0) (y + h / 2.0)
