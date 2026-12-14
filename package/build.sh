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

# Run on Haiku from sente-os/packages, which has lib.sh: this folder is its
# packages/maps, and this repository its src/maps.
ocaml_libraries
opam exec -- dune build --profile release bin/maps.exe > "$WORK/build.log" 2>&1
APP=$STAGE$PREFIX/apps/Maps
mkdir -p "$(dirname "$APP")"
cp _build/default/bin/maps.exe "$APP"
chmod 755 "$APP"
rc -o "$WORK/Maps.rsrc" "$REPO/packages/maps/Maps.rdef" \
	"$REPO/packages/maps/Icon.rdef"
xres -o "$APP" "$WORK/Maps.rsrc"
mimeset -f "$APP"

MENU=$STAGE$PREFIX/data/deskbar/menu/Applications
mkdir -p "$MENU"
ln -s ../../../../apps/Maps "$MENU/Maps"
create_package lib:libcurl
