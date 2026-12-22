# Abuse for Playdate · v0.4

[Project overview](../README.md) · [Controls](#controls) · [Sector guide](#sector-guide) · [Development](#development)

## Build and run

Use the [Playdate SDK](https://play.date/dev/) with `pdc` on your PATH.
We tested with SDK 3.1.2. From the repository root, run the following commands.
Run all subsequent commands from the `playdate` directory.

```sh
cd playdate
pdc source Abuse.pdx
```

Open the resulting `Abuse.pdx` in Playdate Simulator. On macOS you can use
`open -a "Playdate Simulator" Abuse.pdx`.

For a sideloadable archive, zip the entire bundle, keeping the `Abuse.pdx`
directory at the top level. On macOS or Linux with `zip` installed, run
`zip -r Abuse.pdx.zip Abuse.pdx`. The bundle and ZIP are local build outputs
and are excluded from Git.

## Controls

| Input | Action |
| --- | --- |
| Left / Right | Run and change facing direction. |
| A | Hold to fire. AUTO fires rapidly. RAIL fires more slowly and pierces enemies. |
| B | Jump. After a sector, press B to advance. After death, retry the current sector. After victory, start a new run. |
| Crank | Aim independently of movement. 90° points right. |
| Up / Down with crank docked | Aim diagonally while facing left or right. |
| Up with crank undocked | Swap weapons away from the lift landings. |
| Down at LIFT or POWER | Descend from the upper landing or activate the power switch. |
| Up at the lower landing | Ride back to the upper corridor. |
| System menu | Swap weapon, restart sector or start a new run. |

Checkpoints last for the current session. Restarting a sector resets its
enemies, switches and pickups. Quitting or selecting **New run** clears progress.

## Sector guide

1. **Service lift.** At the locked gate, step left to **LIFT** and press Down.
   Head right along the lower passage. A health kit restores up to two points
   and stays available if you have full health. Press Down at **POWER**, return
   to the lift and press Up. Clear all nine ants across both floors and reach
   the upper exit on the right.
2. **Relay Hall.** You start with RAIL equipped. Jump onto the three raised
   decks and watch for four diving flyers among ten ground enemies. Clear the
   hall and reach the right exit.
3. **The Vault.** The dotted line shows the Warden’s next shot. Jump as a low
   bolt approaches and stay grounded for high bolts. Fire while the shield is
   down. Bolts speed up at half health.

## Development

The SDK builds directly from [source](source). Python is optional. Use
[Pillow](https://pypi.org/project/Pillow/) for conversion and
[Lupa](https://pypi.org/project/lupa/) for headless tests. For example, in
an active Python 3 virtual environment, run the following commands.

```sh
python3 -m pip install Pillow lupa
python3 test.py
```

The [test script](test.py) runs the Lua game with stand-ins for Playdate APIs.
A successful run prints two `SECTOR CLEAR` lines followed by `MISSION CLEAR`.
It checks aiming, the lift and gate, healing, weapon changes, retries, boss
shield timing and a fresh run after victory. It does not validate SDK rendering,
audio or device performance. Rebuild and check those separately in the simulator
and on hardware.

### Regenerate graphics and maps

[convert.py](convert.py) reads [the original game data](../data) using paths
relative to this directory. It **overwrites the generated PNGs and
[source/map.lua](source/map.lua)**. Make artwork and layout changes in the
converter if they need to survive regeneration.

```sh
python3 convert.py
git diff --stat -- source
python3 test.py
pdc source Abuse.pdx
```

The first sector uses zero-based columns 14–80 and rows 85–114 from
`level01.spe`. The lift occupies column 56. The shaft and lower passage
come from the original map. The lift, gate, switch, health kit and enemy
placements were added for this adaptation. The Warden uses five poses from
`art/boss.spe` with a new attack pattern.

### Scope and testing

| Version | Milestone |
| --- | --- |
| 0.1 | First playable corridor with crank aiming, jumping and combat. |
| 0.2 | Relay Hall, flying enemies, railgun and sector checkpoints. |
| 0.3 | Vault arena and Warden boss encounter. |
| 0.4 | Vertical scrolling, lower passage, lift, power gate and health kit. |

Collision uses rectangular tiles. The full campaign, original Lisp scripting,
dynamic lighting and original audio are not included. See [COPYING](../COPYING)
for the repository’s source and asset notices.

The v0.4 scripted route passed in Playdate Simulator. On a device, check
docked and undocked aiming, sprite visibility on the moving lift, input
responsiveness in Relay Hall and the Warden’s shot warnings. Include the
version, sector, device or simulator, crank position and reproduction steps
when reporting issues.
