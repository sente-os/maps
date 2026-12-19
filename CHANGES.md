# Changes

## 0.3.0 (2026-12-19)

Favorites are files, which Tracker lists and Spotty finds.

### New

- A favorite is a file that says where it is: Tracker lists favorites and opens
  one in Maps, and Spotty finds them.
- The search's corners are round, as the field's in it are.
- The search is wider, so longer names and addresses fit.
- The field to search in is larger, and taller than what it finds, and what is
  typed in it is over the names.

### Fixed

- Where the map could not be reached, it is asked for again by itself: it
  stayed as it was until it was moved.

## 0.2.0 (2026-12-16)

The map opens on every system, and moves smoothly.

### New

- A click on a place on the map opens it, and a place says more of itself.
- A new icon, drawn to Haiku's guidelines: it stands on the same floor as the
  system's own.
- Maps needs no libcurl.

### Fixed

- Maps no longer ends as it draws its first map, as it did on a new air/OS.
- Dragging the map is smooth: the whole picture was read again each time it
  moved.

## 0.1.0 (2026-12-13)

First public release.

### New

- A map of the world, OpenFreeMap's, drawn from OpenStreetMap's data.
- A place searched for by name, with Photon.
