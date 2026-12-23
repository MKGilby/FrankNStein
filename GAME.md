# Frank N Stein (ZX Spectrum, 1984) — Odd-Numbered Levels Ruleset

## Metadata
- **Game:** Frank N Stein
- **Platform:** ZX Spectrum
- **Release Year:** 1984
- **Applicable Stages:** Odd-numbered levels (1, 3, 5, ..., 49)
- **Primary Objective:** Collect all monster body parts in the required sequence and activate the switch on the monster's case.

## Controls
- `Z`: Move Left
- `X`: Move Right
- `SPACE`: Activate (triggers springs, switches, and interactive tiles; no standard free-jump mechanic exists)

## Core Gameplay Rules
1. **Sequential Collection:** Body parts (bones, legs, torso sections, head) must be collected in a strict, predefined assembly order rather than at random.
2. **Rising Charge / Anger Mechanic:** Elapsed time increases the electrical charge meter; taking longer results in a faster, more aggressive monster during the subsequent even-numbered climbing stage.
3. **Stage Completion:** Once all parts appear inside the monster's display case, the player must reach the switch/plunger and press `SPACE` to animate the monster and complete the stage.
4. **Hazard & Enemy Interaction:** Static hazards and preset-path enemies (e.g., spiders, snails, tanks, lobsters, snakes, mice, bats, caterpillars, bumble bees, jack-in-the-boxes, man-eating pumpkins) drain energy or kill the player on contact.

## Block & Tile Types
*Note: The original 1984 documentation intentionally left several tiles undocumented for player discovery.*

| Block / Tile Type | Category | Input Required | Effect |
| :--- | :--- | :--- | :--- |
| Standard Floor / Bricks | Terrain | None | Solid walkable surface; walking off an edge causes a vertical drop. |
| Springs | Mobility | `SPACE` (Activate) | Launches the player upward to reach higher platforms. |
| Ice | Terrain Hazard | None | Causes low-friction sliding across tiles instead of immediate stopping. |
| Slime | Terrain Hazard | None | Reduces player horizontal movement speed. |
| Fireman's Poles | Mobility | None | Allows rapid one-way downward descent between vertical levels. |
| Monster Case & Switch | Objective | `SPACE` (Activate) | Displays collected parts; pressing `SPACE` on the switch ends the stage once all parts are assembled. |
| Exclamation Marks (`!`) | Pickup | None (Touch) | Replenishes player energy upon contact. |
