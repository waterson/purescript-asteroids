This is a browser-based version of the 1979 Atari arcade classic,
implemented in [PureScript](https://www.purescript.org). Play it
[here](http://maubi.net/asteroids/)!

## Building and running

You need [Node.js](https://nodejs.org) (we use version 26) and Git. `npm` installs
everything else locally, including the PureScript compiler and
[Spago](https://github.com/purescript/spago).

```sh
npm ci
npm run build
npm run serve
```

Then open <http://127.0.0.1:8080/asteroids.html>. The game needs a web server
because it can't load its sounds from a `file://` page. Sound starts with your
first key press.

The first build downloads the packages, so it takes a while.

## Controls

| Key   | Action       |
|-------|--------------|
| Space | Start a game |
| A     | Rotate left  |
| S     | Rotate right |
| K     | Thrust       |
| L     | Fire         |
