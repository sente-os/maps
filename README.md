# Maps

A map of the world for [Haiku](https://www.haiku-os.org) and [air/OS](https://airos.works).
Type a place, and go there.

[![ci](https://img.shields.io/github/actions/workflow/status/sente-os/maps/ci.yml?branch=main&label=ci)](https://github.com/sente-os/maps/actions/workflows/ci.yml)
[![release](https://img.shields.io/github/v/release/sente-os/maps?label=release)](https://github.com/sente-os/maps/releases)
[![licence](https://img.shields.io/badge/licence-MIT-blue)](LICENSE)
![Haiku and air/OS](https://img.shields.io/badge/for-Haiku%20%C2%B7%20air%2FOS-f2cb5c)

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/maps/screenshot-1.png" width="820" alt="Lisbon and the Tagus in Maps"></p>

## Features

- **The whole world**: from a continent to a street.
- **Search as you type**: places and addresses.
- **A place's details**: its address, and its opening hours where they are known.

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/maps/screenshot-2.png" width="820" alt="A street typed in Maps, and the streets found"></p>

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/maps/screenshot-3.png" width="820" alt="The Torre de Belém in Maps, with its address and hours"></p>

## Install

On Haiku, 64-bit Intel or AMD:

```sh
pkgman add-repo https://pkg.getsente.io/haiku/x86_64
pkgman install maps
```

On air/OS, 64-bit ARM:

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
