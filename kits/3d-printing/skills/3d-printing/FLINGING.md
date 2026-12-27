# Flinging a part off the bed

Jason sometimes asks to have a finished part knocked off the plate: the head
pushes it to the front edge, then the bed throws it onto the floor.  It
worked on 2026-12-27 with a 2×2 Gridfinity bin in PLA.

## Before

- The print is `complete` and the bed is below 30 °C, so the part has let go
  of the textured plate.
- Record it (see Record in SKILL.md), and note the time you fire, to clip
  around.
- `G28` if the motors were turned off after the print.

## Push

Lift to Z 20, move behind the part (higher Y) at its X centre, drop to Z 4 so
the nozzle and heater block bear on its back face, and push toward −Y at
F300–F600.  Push in stages and look at a snapshot after each.  The part's
size gives the picture a scale.

Stop when the part's centre is at the plate's front edge.  For the 2×2 bin
(83.5 mm deep), the head at Y 37 put it there.  Past the steel sheet's edge
something (likely the glass) still supports the part, so it doesn't tip: it
has to slide off.

## Fling

Lift the head clear, ease the bed to the back at low acceleration so the part
doesn't slide early, then launch gently and stop hard.  Klipper applies each
move's acceleration separately, so only the last short move is violent:

```
SET_VELOCITY_LIMIT ACCEL=150
G1 Z50 F1200
G1 Y-2 F900
M400
G4 P2000
SET_VELOCITY_LIMIT VELOCITY=300 ACCEL=800
G1 Y260 F18000
SET_VELOCITY_LIMIT ACCEL=10000
G1 Y277 F18000
M400
SET_VELOCITY_LIMIT VELOCITY=300 ACCEL=1600
```

High acceleration for the whole move fails: the launch shoves the part back
onto the plate, and the stop only returns it to where it was.

Note the time just before sending the launch; the bed moves about 1.5 s
later, so cut the clip from 3 s before the noted time.

Small parts can fail.  A 53 × 7 × 13 mm wedge (2.7 g) standing upright
tipped forward at the stop and stayed on the plate.  Pushed again lying
down, to the head's limit at Y −2, it slid a little further but still
stayed, hanging over the edge.

## After

Restore the acceleration limit (1600) if the macro didn't, `G28 X Y` in case
steps were skipped, and present the bed.  The skirt stays on the plate, so
the bed is not ready until Jason clears it.
