# Abuse Sector 01

Run these commands from this directory with Playdate SDK 3.1.2 on PATH.

    pdc source Abuse.pdx
    open -a "Playdate Simulator" Abuse.pdx

Move with Left and Right, hold A to fire, press B to jump over steps.
Undock the crank for absolute aim (90 degrees points right). Dock for forward
fire with Up and Down diagonals. Restore power, eliminate nine ants and reach the right exit.
B restarts after death or victory. Restart is also available in the system menu.

Generated images and collision data are included. To regenerate with Python
and Pillow run `python3 convert.py`. To exercise gameplay with mocked SDK
calls and Lupa run `python3 test.py`. The test covers crank angles, death,
restart and a complete run including both jumps.

This Lua prototype uses the original SPEC graphics and a crop of level01
(columns 14–80, rows 85–114, zero based). A lift occupies column 56.
Tile boundaries are simplified to solid rectangles. Enemy placements, logic,
sounds and HUD are new. No Lisp scripts, dynamic lights or campaign loader.
See ../COPYING for the original data credits.

## Version 0.2

Press B after sector 1 to enter Relay Hall, a new layout built from the
original tiles. Jump over three raised decks and watch for four diving
flyers among the ten ground enemies. Retry with B from the start of the
current sector. Checkpoints last until you quit or select New run.

Tap Up with the crank undocked or choose Swap weapon in the system menu.
AUTO fires continuously. RAIL fires more slowly and pierces enemies.
Relay Hall starts with RAIL equipped. The expanded tests cover both
sectors, weapon selection, checkpoint retries and a new run after victory.

## Version 0.3

Press B after clearing Relay Hall to enter the Vault. The Warden uses
five poses from art/boss.spe. The room and attack pattern are new.
The dotted line shows the next shot's path. Jump as a low bolt approaches,
stay on the floor for high bolts and fire while the shield is down.
Bolts speed up at half health. B retries the Vault after a defeat or
starts a new run after victory.

The automated run in test.py includes shield resistance, checkpoint
recovery and a full-health victory with the crank docked.

## Version 0.4

At the locked gate, step left to the LIFT marking and press Down. Follow
the lower corridor to the right. Press Down at POWER, then return left
and press Up on the lift. The upper gate now opens. Clear both floors
and reach the upper exit. The lower health kit restores up to two points
and remains available at full health. Restarting resets the switch and kit.

The shaft and lower passage come from level01. The lift, gate, switch,
pickup and enemy placements are specific to this adaptation.
