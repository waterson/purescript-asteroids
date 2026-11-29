# game-audio Specification

## Purpose

Describes the game's sounds: a pulsing background heartbeat and effects for
shots and explosions.

## Requirements

### Requirement: Sound after first key press
The game SHALL load without audio errors, and sound SHALL be audible once the
player has pressed a key, with no other setup.

#### Scenario: First game
- **WHEN** the player opens the page and presses space to start
- **THEN** the game's sounds are audible

### Requirement: Heartbeat
While the ship is in play, the game SHALL sound a 0.2 second square-wave beep
once a second, alternating between 55 Hz and 53 Hz. It is silent in all other
states.

#### Scenario: In play
- **WHEN** the ship is in play
- **THEN** a low two-tone pulse repeats each second

#### Scenario: Out of play
- **WHEN** the ship is crashing or respawning, or the game is over
- **THEN** no heartbeat sounds

### Requirement: Shot sound
Each missile fired SHALL play the shot sound.

#### Scenario: Firing
- **WHEN** the player fires a missile
- **THEN** the shot sound plays

### Requirement: Explosion sound
While the ship is in play, a missile hit or a ship crash SHALL play the
explosion sound.

#### Scenario: Last asteroid of a wave
- **WHEN** a missile destroys the only remaining asteroid during play
- **THEN** the explosion sound plays

#### Scenario: Crash
- **WHEN** the ship hits an asteroid
- **THEN** the explosion sound plays

### Requirement: Missing sounds
The game SHALL stay playable while a sound effect is loading or if it fails to
load.

#### Scenario: Sound unavailable
- **WHEN** a sound file is not available at the time it should play
- **THEN** the game continues without that sound
