# Tasks

## 1. Toolchain spike

- [x] 1.1 Rewrite `package.json` with exact versions of `purescript`, `spago`
  and `esbuild`, plus `http-server`. Verify that `npm install` succeeds and
  `npx purs --version` prints the pinned version.
- [x] 1.2 Add `spago.yaml` with a current package set and the pinned webaudio
  commit. Verify with a small throwaway module that imports the audio calls the
  game needs, and check that `npx spago build` succeeds. If the library fails,
  record that and take the FFI fallback in `design.md`.
- [x] 1.3 Add Spago's output directories to `.gitignore`. Verify that
  `git status` shows no generated files.

## 2. Silent, playable port

- [x] 2.1 Port `Types.purs`, making counts `Int`. Verify that the module
  compiles without warnings.
- [x] 2.2 Port the game state and update logic in `Main.purs`, including the
  `h / 2` spawn fix and the last-hit fix, with sound calls stubbed in `Sounds.purs`. Compare each
  branch with the `game-session`, `ship-controls` and `asteroid-field` specs,
  and verify that the build succeeds.
- [x] 2.3 Port rendering and window resizing. Verify that the build has no
  warnings in project sources.
- [x] 2.4 Port keyboard handling to `keydown` and `keyup` as `design.md`
  describes. Verify that the build succeeds. Task 2.6 checks the keys in a
  browser.
- [x] 2.5 Add `npm` scripts to build and serve, and update `asteroids.html` to
  load the bundle with `defer`. Verify that the page loads with no console
  errors from the game.
- [x] 2.6 Playtest against the `game-session`, `ship-controls`,
  `asteroid-field` and `game-display` specs, including a resize and a cleared
  wave whose last hit adds 100 points. Verify that every scenario passes and the ribbon image loads.

## 3. Sound

- [x] 3.1 Port sound setup and the heartbeat, and resume the audio context on
  `keydown`. Verify in a freshly loaded page that the heartbeat starts in play
  and is silent otherwise.
- [x] 3.2 Port sound-file loading and the shot and explosion effects. Verify
  that both play and that the game still runs with a sound file made
  unavailable.
- [x] 3.3 Check every `game-audio` scenario in a current browser, including the
  explosion for the last hit of a wave. Verify that
  each passes with no audio errors in the console.

## 4. Cleanup and integration

- [x] 4.1 Delete `bower.json` and `Gruntfile.js` and any spike module. Verify
  that nothing refers to them.
- [x] 4.2 Add install, build and run instructions to `README.md`. Verify that
  they work as written from a fresh clone.
- [x] 4.3 Play full games from that fresh build, including a restart after game
  over. Verify that no state or sound carries over wrongly.
