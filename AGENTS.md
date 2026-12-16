# AGENTS.md

Maps is in OCaml: a program for Haiku and air/OS on guitype.

## Commands

```sh
make setup    # once
make test
make lint
```

They run on any system.

## Layout

```
tiles/    a vector tile, and the view of the world it is seen in
style/    how the map looks: its colors, roads and names
places/   a place, and finding one with Photon
bin/      the program
test/     tests
package/  its package's build and icon; sente-os/packages builds it,
          on Linux
```

## Rules

- The map is OpenFreeMap's, and the search Photon's: both are free, public
  and nobody's to lean on. Tiles are kept, at most four come at once, and a
  search waits for a pause in the typing.
- The credit at the map's foot stays in sight: OpenStreetMap's licence asks
  for it.
- The map is drawn once, larger than the window, on a domain of its own, and
  moved and stretched as a picture until it comes to rest.
- GNOME Maps is a model to look at. Its code is LGPL, and none is copied.

## Trying it

From a script, start it with `GUI_TRACE=1`, and drive it with `hey
application/x-vnd.sente-maps`.

## Releasing

A release is made by hand, *Release Maps* in its Actions, at the version
`package/build.sh` names: semantic, `0.2.0`, and new, the About's too.
`CHANGES.md` has an entry for it, which is its notes: a sentence saying what
the release is, then `### New`, `### Fixed` or `### Upgrading`. A change a
user meets adds its line there in the same commit, under `## Unreleased`
until the version is set.
