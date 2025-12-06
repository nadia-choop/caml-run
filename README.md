# Caml Runner

Authors:
 - Arya Datla (avd42)
 - Nadia Choophungart (pc745)
 - Sana Khan (sak368)
 - Shannon Lin (sl3454)
 - Soham Goswami (sbg226)

Goal: Beat the Highest Score Ever

Overview of the Game:
Camel Runner is an endless-runner game written in OCaml using SDL2. The player controls a camel running across a scrolling desert landscape, avoiding the generated obstacles. The game gradually increases speed, rewarding longer survival with higher scores. The experience includes a start screen, a sprite selection interface, core gameplay, and a restartable game-over screen.

Start Screen
 - Displays title and prompt until the player presses Space.
 - Background remains static for clarity.

Sprite Selection
 - Six camel skins (Default, Hacker, Neon, Santa, Skater, Superhero).
 - Navigation with Left/Right arrows, with a cooldown to prevent rapid cycling.
 - Real-time preview of the selected sprite centered on screen.
 - Selection confirmed with Space and preserved across restarts.

Gameplay
 - Jump with Space; duck with Down arrow.
 - Obstacles include multiple cactus types and flying vultures.
 - Obstacle spawn rate and scroll speed scale with elapsed play time.
 - Collision detection ends the run immediately.
 - The score is displayed and increases with survival time and speed.
 - Highest Score Ever is the persistent high score
 - Pause button in the bottom right allows the player to pause, unpause, or return to the homescreen

Game Over
 - Dedicated game-over screen showing an image and the final score.
 - Option to quit the game with a button in the top left
 - Press Space to restart the game with the previously chosen sprite.

## Testing & coverage

- Run the full OUnit suite with `dune runtest` from the repo root.
- Enable Bisect instrumentation to measure coverage via `BISECT_COVERAGE=YES dune runtest`.
- Generate an HTML report with `bisect-ppx-report html` (outputs under `_coverage/`).
- For a quick terminal summary, run `bisect-ppx-report summary` after the instrumented tests.

GenAI Usage:

- Soham Goswami (sbg226): Used ChatGPT to be able to generate most images and assets in the game include the camel sprites, sounds, etc. Also used ChatGPT to help me with debugging and thinking through parts of the code such as the scrolling screen and sounds
- Nadia Choophungart (pc745): Used ChatGPT to assist with some test cases and particularly finding edge cases or what is not yet covered. Additionally, used ChatGPT to help debug and talk through implementing obstacle reactivity when needing to work across several files
- Sana Khan (sak369): Used ChatGPT to help generate test cases, as well as help formulate a plan for implementing the powerup

