# game-session Specification

## Purpose

Governs the course of a game: how it starts, how lives are spent, how waves
follow one another and how it ends. A frame is one step of about 33 ms.

## Requirements

### Requirement: Attract state
On page load the game SHALL be in the game-over state, with ten asteroids
drifting behind the game-over screen.

#### Scenario: Page load
- **WHEN** the page loads
- **THEN** the game-over screen appears over ten moving asteroids

### Requirement: Starting a game
Pressing the space bar in the game-over state SHALL start a game with three
lives, a score of zero and ten new asteroids. The ship appears after a respawn
delay of 11 frames. The space bar SHALL have no effect on a game in progress.

#### Scenario: Space after a finished game
- **WHEN** the player presses space on the game-over screen
- **THEN** the score is 0, there are three lives and ten new asteroids
- **AND** the game begins respawning the ship

### Requirement: Safe respawn
While respawning, the game SHALL wait out the delay and then keep waiting until
no asteroid is within reach of a circle of radius 40 at the center of the
window. Then a new ship enters play.

#### Scenario: Center is clear
- **WHEN** the delay has elapsed and no asteroid touches the safety circle
- **THEN** a new ship enters play

#### Scenario: Center is blocked
- **WHEN** the delay has elapsed and an asteroid touches the safety circle
- **THEN** the ship stays out of play until the circle is clear

### Requirement: Crashing and lives
A ship that touches an asteroid SHALL crash and cost one life. The crash lasts
35 frames, during which the ship drifts and cannot be controlled. If lives
remain, the game then respawns the ship after 33 frames. Otherwise the game is
over.

#### Scenario: Crash with lives left
- **WHEN** the ship crashes on the first or second life and the crash ends
- **THEN** the game respawns the ship

#### Scenario: Last life
- **WHEN** the ship crashes on the third life and the crash ends
- **THEN** the game-over screen appears and the final score stays visible

### Requirement: New wave
When no asteroids remain during play, the game SHALL create ten new asteroids,
remove all missiles and respawn the ship after 33 frames. The score and lives
carry over, including the points for the hit that destroyed the last asteroid.

#### Scenario: Field cleared
- **WHEN** the player destroys the last asteroid
- **THEN** the last hit scores its points and plays the explosion sound
- **AND** ten new asteroids appear and the ship respawns
