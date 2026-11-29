# asteroid-field Specification

## Purpose

Describes how asteroids appear, move, collide with missiles, split apart and
award points to the player.

## Requirements

### Requirement: New asteroids
A new asteroid SHALL have radius 50 and a random position in the window. Each
velocity component has a random sign and a random size from 1 to 2 pixels per
frame. It has a jagged 12-sided outline, with each vertex at 0.7 to 1.1 times
the radius.

#### Scenario: New set
- **WHEN** the game creates a set of asteroids
- **THEN** they differ in position, velocity and outline

### Requirement: Asteroid motion
Asteroids SHALL drift in every game state, wrapping at the window edges, and
each spins at its own random rate of up to 0.1 radians per frame.

#### Scenario: Game over
- **WHEN** the game is over
- **THEN** the asteroids keep drifting and spinning

### Requirement: Collisions
Two objects SHALL collide when the distance between their centers is no more
than the sum of their radii. A missile that hits an asteroid disappears, in
every game state.

#### Scenario: Missile in flight after a crash
- **WHEN** a missile hits an asteroid after the ship has crashed
- **THEN** the missile disappears and the asteroid splits or is destroyed

### Requirement: Splitting
A hit asteroid of radius 20 or more SHALL split into two of half the radius.
Their velocities are (mx/10 + 1.5·ay, my/10 + 1.5·ax) and
(mx/10 - 1.5·ay, my/10 - 1.5·ax), where m is the missile's velocity and a is the
asteroid's. A smaller asteroid is destroyed.

#### Scenario: Large or medium asteroid
- **WHEN** a missile hits an asteroid of radius 50 or 25
- **THEN** two asteroids of half that radius replace it

#### Scenario: Small asteroid
- **WHEN** a missile hits an asteroid of radius 12.5
- **THEN** the asteroid is destroyed

### Requirement: Scoring
While the ship is in play, each asteroid hit SHALL score 20 points at radius 50,
50 points at radius 25 and 100 points at radius 12.5. It counts once even if
several missiles hit it in the same frame. Hits in other states score nothing.

#### Scenario: Large asteroid
- **WHEN** a missile hits a large asteroid while the ship is in play
- **THEN** the score rises by 20

#### Scenario: Last asteroid of a wave
- **WHEN** a missile destroys the only remaining asteroid during play
- **THEN** the score rises by 100

#### Scenario: Hit while respawning
- **WHEN** a missile hits an asteroid while the ship is respawning
- **THEN** the score does not change
