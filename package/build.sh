#!/bin/bash
NAME=maps VERSION=0.3.4 REVISION=1
SUMMARY="A map viewer"
DESCRIPTION="Maps is a map of the whole world, based on OpenStreetMap. Find \
the street you need, wander through cities you've never been to, and save the \
places you want to visit."
LICENSE="MIT" COPYRIGHT="2026 Sente"
HOMEPAGE="https://github.com/sente-os/maps https://getsente.io"
. "$(dirname "$0")/../lib.sh"

# Run from sente-os/packages, which has lib.sh: this folder is its
# packages/maps, and this repository its src/maps.
ocaml_program bin/maps.exe apps/Maps Maps.rdef Icon.rdef

deskbar_menu Maps
create_package
