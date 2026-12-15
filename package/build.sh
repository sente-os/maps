#!/bin/bash
NAME=maps VERSION=0.1.0 REVISION=1
SUMMARY="Maps, a map of the world"
DESCRIPTION="A map of the world to move over and zoom into, which finds streets, \
towns and places as you type and keeps your favorites. The map and its search \
come over the internet, from OpenFreeMap and Photon."
CATEGORIES="systemandutilities"
LICENSE="MIT" COPYRIGHT="2026 Sente"
HOMEPAGE="https://getsente.io"
. "$(dirname "$0")/../lib.sh"

# Run from sente-os/packages, which has lib.sh: this folder is its
# packages/maps, and this repository its src/maps.
ocaml_program bin/maps.exe apps/Maps Maps.rdef Icon.rdef

deskbar_menu Maps
create_package lib:libgmp
