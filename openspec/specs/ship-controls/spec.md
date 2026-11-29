# ship-controls Specification

## Purpose

Describes how the player's ship appears, moves and fires in response to the
keyboard. Distances are canvas pixels and a frame is one step of about 33 ms.

## Requirements

### Requirement: Spawn position
A new ship SHALL appear at the center of the window, at half its width and half
its height, at rest and pointing up.

#### Scenario: Wide window
- **WHEN** a ship enters play in a 1600 by 900 window
- **THEN** it appears at (800, 450)

### Requirement: Rotation
While in play, holding A SHALL rotate the ship left and holding S SHALL rotate
it right, by π/16 radians per frame.

#### Scenario: Holding a rotation key
- **WHEN** the player holds A
- **THEN** the ship turns left until the key is released

### Requirement: Thrust and drift
While in play, holding K SHALL add 0.5 per frame to the ship's velocity in the
direction it points. The horizontal and vertical velocities are each limited to
the range -6 to 6. There is no friction.

#### Scenario: Release thrust
- **WHEN** the player releases K while moving
- **THEN** the ship keeps drifting at the same velocity

#### Scenario: Speed limit
- **WHEN** the player holds K for a long time in one direction
- **THEN** neither velocity component exceeds 6 in magnitude

### Requirement: Screen wrapping
A ship that leaves one edge of the window SHALL reappear at the opposite edge.

#### Scenario: Leaving the right edge
- **WHEN** the ship moves past the right edge
- **THEN** it reappears at the left edge

### Requirement: Firing
While in play, pressing L, in either case, SHALL fire a missile from the ship.
Its velocity is the ship's velocity plus 8 in the direction the ship points.
Holding L fires again at the keyboard's repeat rate.

#### Scenario: Single shot
- **WHEN** the player presses L once
- **THEN** one missile leaves the ship

#### Scenario: Held fire key
- **WHEN** the player holds L
- **THEN** missiles keep firing as the keyboard repeats the key

#### Scenario: Browser shortcut
- **WHEN** the player presses L together with Control, Alt or Meta
- **THEN** no missile fires

#### Scenario: No ship in play
- **WHEN** the player presses L during a crash, a respawn or game over
- **THEN** no missile fires

### Requirement: Missile lifetime
A missile SHALL travel in a straight line, wrapping at the window edges, and
disappear after 49 frames if it hits nothing.

#### Scenario: Missed shot
- **WHEN** a missile hits nothing for 49 frames
- **THEN** it disappears
