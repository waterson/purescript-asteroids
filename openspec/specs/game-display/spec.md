# game-display Specification

## Purpose

Describes what the player sees: a full-window vector-style canvas with the game
objects, the score, the remaining ships and the game-over screen.

## Requirements

### Requirement: Full-window canvas
The game SHALL draw white outlines on a black canvas that fills the window, and
SHALL follow changes in the window's size.

#### Scenario: Window resize
- **WHEN** the player resizes the window
- **THEN** the canvas and the wrapping edges match the new size

### Requirement: Score and spare ships
The score SHALL appear at the top left as a whole number in the Hyperspace font.
Below it is one ship icon for each remaining life beyond the current one.

#### Scenario: New game
- **WHEN** a game starts
- **THEN** the score reads "0", not "0.0", above two ship icons

### Requirement: Game objects
The game SHALL draw the ship in play in white, with a flame while thrusting.
It draws a gray ship at the center while respawning, asteroids as spinning
jagged outlines and missiles as small white dots.

#### Scenario: Thrusting
- **WHEN** the player holds K while the ship is in play
- **THEN** a flame appears behind the ship

#### Scenario: Respawning
- **WHEN** the game is respawning the ship
- **THEN** a gray ship marks the center of the window

### Requirement: Crash animation
A crashing ship SHALL break into its four line segments, which spin and fly
apart.

#### Scenario: Crash
- **WHEN** the ship hits an asteroid
- **THEN** its four segments separate and rotate

### Requirement: Game-over screen
In the game-over state the game SHALL show "Game Over", the controls and a
prompt to press the space bar, centered in the Hyperspace font.

#### Scenario: Game over
- **WHEN** the game is over
- **THEN** the title, controls and prompt appear at their intended sizes

### Requirement: Source link
The page SHALL show a link to the project's source repository in its top right
corner.

#### Scenario: Follow the link
- **WHEN** the player clicks the corner ribbon
- **THEN** the browser opens the project's repository
