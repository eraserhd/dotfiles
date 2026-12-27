---
name: 3d-printing
description: Jason's 3D printer, slicer, and part-design conventions. Use when designing a part to print (router templates, press fits, OpenSCAD), slicing, or operating the printer (heating, uploading, starting a print).
---

# 3D printing

## Printer

`taz5`: a heavily modified LulzBot TAZ 5 (Jason calls it a "TAZ 5.760417" or
so), running Klipper, Moonraker, and Mainsail.

- **Head**: Dual Extruder v3.1, for 2.85 mm filament.  Nozzle 1 (left) usually holds PLA, nozzle 2
  (right) PETG.  Jason swaps filament only when a print needs it, so pick the
  nozzle by material.  Never ABS or ASA: the fumes give Alex headaches.  Use
  PETG where a part calls for them.
- **X axis**: a custom linear rail.
- **Bed**: glass with a magnetic sheet and a removable steel plate: smooth side
  for PETG, textured side for PLA.
- **Docs**: LulzBot publishes schematics and drawings at https://devel.lulzbot.com,
  though they can take digging to find.
- **Klipper config** and the custom X axis live in `taz5/` of
  `onealexharms/physical_objects`.

Moonraker is at http://192.168.1.84, no auth from the LAN.  The hostname doesn't
resolve; use the IP.

- Query state: `curl -s 'http://192.168.1.84/printer/objects/query?print_stats&heater_bed&extruder&extruder1'`
- Run G-code: `curl -s -X POST 'http://192.168.1.84/printer/gcode/script?script=<url-encoded G-code>'`
- Upload: `curl -s -F 'file=@part.gcode' http://192.168.1.84/server/files/upload`
- Start: `curl -s -X POST 'http://192.168.1.84/printer/print/start?filename=part.gcode'`
- Look: `curl -s -o bed.jpg 'http://192.168.1.84/webcam/?action=snapshot'`, then
  read the image.  The plate's front edge, with the HICTOP logo, runs down
  the left of the picture, and the head sits at the top.  The whole plate is
  in frame only with the bed ejected (Y 277), so check for a clear bed there;
  at low Y the bed slides right and part of the plate leaves the frame,
  though parts mid-plate stay in view.  A lamp's glare washes out the plate's
  middle.
- Record: the webcam's MJPEG stream has no timestamps, so use the wall
  clock, or ffmpeg assumes 25 fps and the video plays at the wrong speed:

  ```sh
  nix shell nixpkgs#ffmpeg -c ffmpeg -y -loglevel error \
    -use_wallclock_as_timestamps 1 -f mjpeg \
    -i 'http://192.168.1.84/webcam/?action=stream' -t 600 \
    -c:v libx264 -pix_fmt yuv420p -preset veryfast -fps_mode vfr \
    -movflags +frag_keyframe+empty_moov out.mp4
  ```

  Run it in the background and stop it with `pkill -INT -f 'ffmpeg.*out.mp4'`;
  the fragmented MP4 stays playable however it ends, but only grows at
  keyframes, so give it 20 s before deciding it isn't recording.  Newer
  ffmpeg rejects `-vsync`; `-fps_mode` replaced it.  To send a clip, note the
  wall-clock time of the event and cut around it with `-ss` (the offset is
  the duration minus the seconds between the event and stopping).  The
  camera's frame rate is low, so fast motion spans a frame or two.

**Axes**: the bed moves in Y, the head in X and Z.  Y 277 brings the bed
toward Jason ("ejected"), with the nozzle over the plate's back edge; low Y
puts the nozzle near the front edge.  So a part pushed toward −Y heads for
the front, and the bed moving toward +Y carries it toward Jason.

To knock a finished part off the bed onto the floor, see
[FLINGING.md](FLINGING.md).

The Pi is reachable as `ssh pi@192.168.1.84`.  Config lives in
`~/printer_data/config`; `printer.cfg` and `crowsnest.conf` are kept in sync
with `taz5/` of `onealexharms/physical_objects`.

## Printer state

Jason often asks for a print over remote control, away from the printer, so
what's loaded and whether the bed is ready live in Moonraker's database,
namespace `3d-printing`.  Read it all with
`curl -s 'http://192.168.1.84/server/database/item?namespace=3d-printing'`;
write a key by POSTing JSON to `/server/database/item`:

```sh
curl -s -X POST -H 'Content-Type: application/json' \
  http://192.168.1.84/server/database/item \
  -d '{"namespace":"3d-printing","key":"bed","value":{"plate_side":"smooth","ready_after_job":"00016D"}}'
```

- **`filament`**: `{"T0": {...}, "T1": {...}}`, each with `preset` (the
  PrusaSlicer filament preset), `color`, and `remaining` (Jason's words, e.g.
  "almost empty 1 kg roll").  Update it whenever Jason mentions a swap or a
  roll running low.  Treat it as a strong hint: if a print needs a material
  that isn't recorded, ask.
- **`bed`**: `plate_side` (`smooth` or `textured`), and `ready_after_job`, the
  newest `job_id` from `/server/history/list?limit=1` at the moment Jason said
  the bed was cleared and wiped.  The bed is ready only while that is still the
  newest job, so any print, from any computer, invalidates it.  Jason wipes the
  plate whenever he removes a print, so "cleared" means ready, unless the last
  print was months ago: the plate gathers dust and needs wiping again.

Which nozzle printed last comes from the last job's `START_PRINT` line
(`print_stats.filename`), not from the database.  The filament runout sensors
are disabled and unreliable; ignore them.

## Starting a print

1. **Heat the bed** as soon as a print is on the way; the glass has a lot of
   thermal mass.  `SET_HEATER_TEMPERATURE HEATER=heater_bed TARGET=<°C>`; PETG
   is 85.
2. Slice and upload.  Compare the G-code's per-extruder filament estimate
   (`; filament used [mm]`) with the roll's `remaining`, and warn when it's
   close.  Jason estimates a nearly empty roll by counting wraps on the core.
3. **Check the prep.**  If the bed is ready, the plate side matches the
   material, and the last job used the same nozzle, skip to step 4.  Otherwise
   hand off to Jason, naming what's needed: clear the last part, flip the plate,
   wipe it with alcohol, and clip hardened curlies off both nozzles.  Curlies
   matter most when this print uses a different nozzle than the last one: the
   idle nozzle's curly can drag the first layer off the bed.  When he says it's
   done, record `bed`.
4. **Start** right away: `START_PRINT` waits for the bed, then heat-soaks the
   glass for `BED_SOAK` seconds (default 180) before heating the nozzle.  Watch
   until the used nozzle starts heating, which comes after the soak.  Take a snapshot once the first layer is down
   and tell Jason how it looks.

## Slicing

PrusaSlicer, with user presets in `~/.config/PrusaSlicer`: printer `Taz5`,
print `Taz5`, and filaments named `Taz5 - <material>`.  The GUI's workspace is
disposable; slicing from the CLI is simplest.

Each nozzle gets a filament preset, and the unused nozzle must get
`Taz5 - NONE`: the Klipper `START_PRINT` macro skips any nozzle whose first-layer
temperature is 0.  The `Taz5` print preset prints everything with extruder 1, so
point perimeters and infill at the loaded nozzle.  For PETG:

```sh
prusa-slicer --export-gcode \
  --printer-profile Taz5 --print-profile Taz5 \
  --material-profile "Taz5 - NONE;Taz5 - Polymaker PolyLite PETg" \
  --perimeter-extruder 2 --infill-extruder 2 --solid-infill-extruder 2 \
  -o part.gcode part.stl
```

Check the result: `grep -E '^(START_PRINT|T[0-9])' part.gcode` should show only
the loaded nozzle in use.

**Solid parts** (`--fill-density 100%`) also need `--fill-pattern rectilinear`;
the preset's pattern refuses 100%.

**Layer height**: use the preset's 0.35 mm first layer and 0.3 mm layers; the
printer's first layer is tuned for 0.35, and the 0.5 mm nozzle sticks poorly at
0.2.  Override only when the part needs it:

- **Tight height tolerances**: printed heights land on layer boundaries.  The
  bin-bottom router templates use 0.2 mm, first layer included, because their
  thickness sets the cut depth.
- **Fine organic detail**: thinner layers above a 0.35 mm first layer.

## Designing parts

OpenSCAD.  Printed holes come out about 0.1–0.2 mm undersize.

- **Router templates** default to 6 mm thick, with a 0.5 mm 45° chamfer on the
  bed-side edges the bushing rides, to absorb elephant's foot.  Use `$fn = 360`
  on curved edges so the bushing doesn't feel facets, and print with 4 perimeters.
  Jason's trim router is a Makita with a 1/4" collet; his smallest guide bushing
  is 5/16" OD (slightly out of round).
- **Press fits**: model the hole at the pin's nominal diameter (the undersize
  gives the interference), with a 0.5 mm lead-in chamfer at both ends.
- **Pockets for tools** (Gridfinity bins, in PLA): 0.6 mm clearance on
  thickness and 1.5 mm on length fit well (`adjustable-parallels` in
  gridfinity-stuff).
- **Overhangs** that print upside-down get a 45° slope instead of supports.
- **Bandsaw throat inserts** (`onealexharms/physical_objects/bandsaw/insert.scad`)
  print in PETG at 100% infill; PLA can shatter if the blade catches it.  The bandsaw runs a Timberwolf 1/4" blade, 3 or 4 TPI.

## Repos

Under `~/src/github.com/`:

- `eraserhd/gridfinity-stuff`: Gridfinity bins, organizers, and router templates.
- `onealexharms/physical_objects`: assorted models, plus the `taz5/` printer
  config above.
- `eraserhd/kb`: Jason's custom Dactyl Manuform keyboard model, and soldering
  iron models.
