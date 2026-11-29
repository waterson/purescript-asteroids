# Design

## Context

See `proposal.md` for motivation. The game is three modules: `Main`, `Sounds`
and `Types`. We wrote this design before compiling anything, and updated it after
the port with what we found.

- There are no tests, and `bower.json` mostly asks for `*` versions. We do not
  expect to be able to rebuild the old game for comparison.
- So the specs, written from the old source, are our reference.
- Node 26 is installed. No PureScript tools are installed globally.

## Goals / Non-Goals

**Goals:**

- A fresh clone builds and runs with `npm` commands alone.
- The module layout and the shape of the game logic stay recognizable.

**Non-Goals:**

- Redesign: a pure `update`, `requestAnimationFrame`, or a UI or game library.
- Fixing old quirks, such as rendering one frame behind the state, beyond the
  fixes in `proposal.md`.
- A test suite, CI or deployment.

## Decisions

### Local, pinned tools

`purs`, `spago` and `esbuild` are dev dependencies with exact versions, and we
commit `package-lock.json` and `spago.lock`. We start from `purs` 0.15.17 and
Spago 1.0.6, with a current package set. `http-server` stays, because the page
loads its sounds with XHR and that does not work from `file://`. Global installs
would leave versions unrecorded.

### One bundle at the same path

`spago bundle` writes `html/asteroids.js`, which calls `main` itself. The page
loads it with `defer`, so the canvas exists when it runs. This replaces
`PS.Asteroids_Main.main`. Loading unbundled ES modules would also work, but it
complicates serving the page.

### Official packages replace simple-dom

We use `web-html`, `web-events`, `web-uievents`, `web-xhr` and `js-timers`.
Porting the fork would mean maintaining bindings that these already provide.
`Eff` and `STRef` become `Effect` and `Effect.Ref`. `math` becomes `numbers`,
and `integers` handles conversions.

### Pin the descendant webaudio library

We add
[newlandsvalley/purescript-webaudio](https://github.com/newlandsvalley/purescript-webaudio/tree/b2cf7c19314613834762680acadf397173978efd)
as a git extra package at commit `b2cf7c1`. It was upgraded to PureScript 0.15.4,
and its JavaScript files use ES module exports.

- The registry's `webaudio` entry points to a different repository and lists
  only 0.13 compilers, so we do not use it.
- If the pinned commit does not compile or work, we write a small FFI module in
  `src/` for the few calls the game makes. That is less to carry than another
  fork of the whole library.

The pinned commit compiled with `purs` 0.15.17 and package set 85.2.0, so we did
not need the fallback. Its `decodeAudioData` never runs the failure callback.

### Approve only the compiler's install script

npm 12 blocks install scripts by default, and `purescript` needs its script to
download the compiler. We approve `purescript@0.15.17` in `allowScripts`, so a
new compiler version needs a new approval. The other blocked scripts stay
blocked, and the build works without them.

### XHR for sound files

We keep XHR with an `arraybuffer` response, which mirrors the current code.
`fetch` with `Aff` would add an async style the rest of the game does not use.
We decode only a response with status 200, because we cannot rely on the
library's failure callback.

### Start a new wave one frame later

Today `update` starts a new wave as soon as the field *will be* empty, which
skips the points and sound for the last hit. We instead start it when the field
is *already* empty at the start of a frame. So the last hit goes through the
normal play branch, and the new wave follows one frame later. We could instead
repeat the scoring and sound in the new-wave branch, but that duplicates logic.

### Counts become `Int`

Score, lives, missile fuse and the respawn and crash counters become `Int`.
Positions, velocities and angles stay `Number`. This matters for display: `show`
on a `Number` gives `20.0`, and `64.0px` is not a valid CSS font size. Window
dimensions arrive as `Int` and are converted once.

### Resume audio on key press

We call `resume` on the audio context on every `keydown`. Repeating it is
harmless, and it avoids a separate "enable sound" control. The oscillator and
the heartbeat timer still start at load. So Chrome logs one autoplay warning
there, but no error.

### Silence the heartbeat completely

The old code ended each beat by setting the gain to 0.001. That left a faint tone
playing between beats and after play stopped. We set it to zero, as `game-audio`
requires silence outside play.

### Stop the page from scrolling

The canvas was an inline element, which made the page 4 px taller than the
window. Pressing space then scrolled it. We make the canvas a block element.
Cancelling the key's default action would also stop the scroll, but the page
would still be too tall.

### Draw the source link in CSS

The old GitHub ribbon image no longer loads. A CSS ribbon needs no external
file. We could instead point to another hosted image, but it could break too.

### `keydown` replaces `keypress`

One `keydown` listener handles held controls, firing and starting. `keyup`
releases held controls.

- We match on the `key` value, ignoring case. Like the old key codes on common
  Latin layouts, A, S and K work with or without Shift.
- We keep auto-repeat events, so holding L still fires repeatedly.
- `keypress` ignored browser shortcuts. `keydown` does not, so we skip firing and
  starting when Control, Alt or Meta is down.

## Risks / Trade-offs

- [A clean compile can hide behavior changes] → We checked the compiled game
  logic with scripts and the page in headless Chromium. Those scripts are not in
  the repository.
- [Nobody has listened to or played the port by hand, and we tested only
  Chromium] → Play it, and try other browsers if they matter.
- [`webaudio` is a git dependency outside the package set] → It is pinned to a
  commit. A compiler or package upgrade may need the FFI fallback.
- [`npm audit` reports three moderate issues in Spago's dependencies] → We accept
  them for a local build tool. The offered fix downgrades Spago.

## Migration Plan

Nothing is deployed from this change. The old files remain in git history, which
is our rollback.
