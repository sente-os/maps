# Maps

**A map viewer for [Haiku](https://www.haiku-os.org).**

Maps is a map of the whole world, based on
[OpenStreetMap](https://www.openstreetmap.org). Find the street you need, wander
through cities you've never been to, and save the places you want to visit.

[![ci](https://img.shields.io/github/actions/workflow/status/sente-os/maps/ci.yml?branch=main&label=ci)](https://github.com/sente-os/maps/actions/workflows/ci.yml)
[![release](https://img.shields.io/github/v/release/sente-os/maps?label=release)](https://github.com/sente-os/maps/releases)
[![licence](https://img.shields.io/badge/licence-MIT-blue)](LICENSE)
![For Haiku](https://img.shields.io/badge/for-Haiku-f2cb5c)

<p align="center"><img src="https://raw.githubusercontent.com/sente-os/packages/main/registry/maps/screenshot-1.png" width="820" alt="London and the Thames in Maps"></p>

## Features

- **Know before you go**: see when a café opens, whether it has Wi-Fi and whether a wheelchair can get in, where these are known.
- **Your favourite places**: keep the ones you like, and [Spotty](https://github.com/sente-os/spotty) finds them again.
- **There without internet**: the parts of the map you looked at lately open again offline.
- **Ready to pass on**: copy a place's name, address and coordinates at one press, and send them to a friend.

Maps shows where a place is, and gives no directions to it.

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
