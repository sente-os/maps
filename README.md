# Maps

**A map viewer for [Haiku](https://www.haiku-os.org).**

Maps shows the whole world, from a continent to a street, drawn from
OpenStreetMap's data. Search finds places and addresses as you type, and a
place shows its address, and its opening hours where they are known. Each
favourite you keep is a file, which Tracker and Spotty can find.

[![ci](https://img.shields.io/github/actions/workflow/status/sente-os/maps/ci.yml?branch=main&label=ci)](https://github.com/sente-os/maps/actions/workflows/ci.yml)
[![release](https://img.shields.io/github/v/release/sente-os/maps?label=release)](https://github.com/sente-os/maps/releases)
[![licence](https://img.shields.io/badge/licence-MIT-blue)](LICENSE)
![For Haiku](https://img.shields.io/badge/for-Haiku-f2cb5c)

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/maps/screenshot-1.png" width="820" alt="London and the Thames in Maps"></p>

## Features

- **The whole world**: from a continent to a street.
- **Search as you type**: places and addresses.
- **A place's details**: its address, and its opening hours where they are known.
- **Favourites**: each place you keep is a file, which Tracker lists and Spotty finds.

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/maps/screenshot-2.png" width="820" alt="Tower of London typed in Maps, and the places found"></p>

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/maps/screenshot-3.png" width="820" alt="The Tower of London in Maps, with its address and website"></p>

## Install

On Haiku, 64-bit Intel or AMD:

```sh
pkgman add-repo https://pkg.getsente.io/haiku/x86_64
pkgman install maps
```

On [air/OS](https://airos.works), 64-bit ARM:

```sh
pkgman add-repo https://pkg.getsente.io/airos/arm64
pkgman install maps
```

## Contributing

See [AGENTS.md](AGENTS.md).

## Credits

The map is [OpenFreeMap](https://openfreemap.org)'s, © OpenMapTiles, drawn from
[OpenStreetMap](https://www.openstreetmap.org/copyright)'s data. What you search
for is sent to [Photon](https://photon.komoot.io).

## Licence

MIT, copyright Sente. See [LICENSE](LICENSE).
