# Proposal

## Why

The game was written in 2014 against a compiler, build tools and libraries that
the project has not tracked since. We want it to build with current PureScript
and run in a current browser, so that we can work on it again.

## What Changes

- **BREAKING** (for developers): replace Bower and Grunt with Spago and esbuild,
  with pinned tool and package versions.
- **BREAKING** (for developers): port the source to PureScript 0.15 (`Effect`,
  `Ref`, `Int` versus `Number`, ES modules).
- Replace the 2014
  [simple-dom fork](https://github.com/waterson/purescript-simple-dom) with the
  `web-*` packages and `js-timers`.
- Replace the old webaudio fork with its descendant,
  [newlandsvalley/purescript-webaudio](https://github.com/newlandsvalley/purescript-webaudio).
- Update the HTML page to load the new bundle.
- Adapt to modern browsers: sound starts on the first key press, and keyboard
  handling no longer uses the deprecated `keypress` event.
- Fix the last hit of a wave. Destroying the last asteroid scores no points and
  makes no explosion sound, and it should do both.
- Fix the ship's starting position. It uses half the window *width* as its
  vertical coordinate, and it should use half the height.
- Make the heartbeat fully silent between beats and outside play.
- Stop the space bar from scrolling the page by a few pixels.
- Replace the broken GitHub ribbon image with one drawn in CSS.
- Update the README with build and run instructions.

This is a faithful port. Apart from the changes listed above, the game behaves
as it did, including its quirks. A redesign is out of scope.

## Capabilities

There are no existing specs, so these record the game's current behavior.

### New Capabilities

- `game-session`: starting a game, lives, crashing, respawning, waves and game
  over.
- `ship-controls`: spawning, rotating, thrusting, drifting and firing.
- `asteroid-field`: asteroids, collisions, splitting and scoring.
- `game-display`: the full-window canvas and everything drawn on it.
- `game-audio`: the heartbeat, shot and explosion sounds.

### Modified Capabilities

None.

## Impact

- **Source:** all three modules under `src/Asteroids/`.
- **Page:** `html/asteroids.html`. The sounds and font are unchanged.
- **Build:** `bower.json` and `Gruntfile.js` go away. We add `spago.yaml` and
  its lockfile, and rewrite `package.json`.
- **Dependencies:** the webaudio library is not in the package set, so we pin it
  to a git commit. It compiles with `purs` 0.15.17.
- **Deployment:** publishing the game to a website is out of scope.
