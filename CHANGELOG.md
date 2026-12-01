# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

## [0.21.1] - 2026-12-01

### Fixed

- Server systems now handle clients with `Disabled`: their messages are received, and sending to or disconnecting one no longer panics.

## [0.21.0] - 2026-10-31

### Changed

- Update to `bevy` 0.20.
- Update to `bevy_replicon` 0.45.
- Update to `bevy_renet` 6.0.

## [0.20.0] - 2026-09-01

### Changed

- Update to `bevy_replicon` 0.44.

## [0.19.0] - 2026-08-28

### Changed

- Update to `bevy_replicon` 0.43.

## [0.18.0] - 2026-08-08

### Changed

- Update to `bevy_replicon` 0.42.

## [0.17.0] - 2026-06-24

### Changed

- Update to `bevy_replicon` 0.41 and `bevy` 0.19.

## [0.16.0] - 2026-05-17

### Changed

- Update to `bevy_replicon` 0.40.

## [0.15.0] - 2026-02-24

### Changed

- Update to `bevy_replicon` 0.39.

## [0.14.0] - 2026-01-20

### Changed

- Update to `bevy_replicon` 0.38.
- Update to `bevy_renet` 4.0.

## [0.13.0] - 2025-12-03

### Changed

- Update to `bevy_replicon` 0.37.

## [0.12.0] - 2025-10-09

### Changed

- Update to `bevy_replicon` 0.36.
- Update to `bevy_renet` 3.0.

## [0.11.2] - 2025-10-05

### Fixed

- Handle jumping between `ClientState::Connected` states.

## [0.11.1] - 2025-10-04

### Fixed

- Handle transports that immediately jump into the connected state.

## [0.11.0] - 2025-09-26

### Changed

- Update to `bevy_replicon` 0.35.

## [0.10.0] - 2025-08-11

### Changed

- Update to `bevy_replicon` 0.34.
- Update to `bevy_renet` 2.0.0.
- Trigger disconnect when entities with `ConnectedClient` are despawned.

## [0.9.0] - 2025-03-24

### Changed

- Update to `bevy_replicon` 0.32.
- Rename `RenetChannelsExt::get_server_configs` into `RenetChannelsExt::server_configs`.
- Rename `RenetChannelsExt::get_client_configs` into `RenetChannelsExt::client_configs`.

## [0.8.0] - 2025-03-13

### Changed

- Update to `bevy_replicon` 0.31.

## [0.7.0] - 2025-02-04

### Changed

- Update to `bevy_replicon` 0.30.
- `bevy_replicon_renet::client::RepliconRenetClientPlugin` now should be imported as `bevy_replicon_renet::RepliconRenetClientPlugin`.
- `bevy_replicon_renet::server::RepliconRenetServerPlugin` now should be imported as `bevy_replicon_renet::RepliconRenetServerPlugin`.

## [0.6.0] - 2024-12-25

### Changed

- Update to `bevy_replicon` 0.29 and `renet` 1.0.0.

## [0.5.1] - 2024-11-29

### Added

- Extension traits for conversion between Renet's and Replicon's `ClientId`s.

## [0.5.0] - 2024-09-04

### Changed

- Update to `bevy_replicon` 0.28.

## [0.4.0] - 2024-07-21

### Added

- `server` and `client` features to disable unneeded functionality.

### Changed

- Update to `bevy_replicon` 0.27.
- Move to a dedicated repository.
- Move `RepliconRenetServerPlugin` to `server` module.
- Move `RepliconRenetClientPlugin` to `client` module.

## [0.3.0] - 2024-05-26

### Changed

- Update to `bevy_replicon` 0.26.

### Fixed

- Properly set `RepliconClientStatus::Connecting` when `RenetClient` is connecting.

## [0.2.0] - 2024-05-11

### Changed

- Update to `bevy_replicon` 0.25.

## [0.1.0] - 2024-05-06

First release after I/O abstraction.

[unreleased]: https://github.com/simgine/bevy_replicon_renet/compare/v0.21.1...HEAD
[0.21.1]: https://github.com/simgine/bevy_replicon_renet/compare/v0.21.0...v0.21.1
[0.21.0]: https://github.com/simgine/bevy_replicon_renet/compare/v0.20.0...v0.21.0
[0.20.0]: https://github.com/simgine/bevy_replicon_renet/compare/v0.19.0...v0.20.0
[0.19.0]: https://github.com/simgine/bevy_replicon_renet/compare/v0.18.0...v0.19.0
[0.18.0]: https://github.com/simgine/bevy_replicon_renet/compare/v0.17.0...v0.18.0
[0.17.0]: https://github.com/simgine/bevy_replicon_renet/compare/v0.16.0...v0.17.0
[0.16.0]: https://github.com/simgine/bevy_replicon_renet/compare/v0.15.0...v0.16.0
[0.15.0]: https://github.com/simgine/bevy_replicon_renet/compare/v0.14.0...v0.15.0
[0.14.0]: https://github.com/simgine/bevy_replicon_renet/compare/v0.13.0...v0.14.0
[0.13.0]: https://github.com/simgine/bevy_replicon_renet/compare/v0.12.0...v0.13.0
[0.12.0]: https://github.com/simgine/bevy_replicon_renet/compare/v0.11.2...v0.12.0
[0.11.2]: https://github.com/simgine/bevy_replicon_renet/compare/v0.11.1...v0.11.2
[0.11.1]: https://github.com/simgine/bevy_replicon_renet/compare/v0.11.0...v0.11.1
[0.11.0]: https://github.com/simgine/bevy_replicon_renet/compare/v0.10.0...v0.11.0
[0.10.0]: https://github.com/simgine/bevy_replicon_renet/compare/v0.9.0...v0.10.0
[0.9.0]: https://github.com/simgine/bevy_replicon_renet/compare/v0.8.0...v0.9.0
[0.8.0]: https://github.com/simgine/bevy_replicon_renet/compare/v0.7.0...v0.8.0
[0.7.0]: https://github.com/simgine/bevy_replicon_renet/compare/v0.6.0...v0.7.0
[0.6.0]: https://github.com/simgine/bevy_replicon_renet/compare/v0.5.1...v0.6.0
[0.5.1]: https://github.com/simgine/bevy_replicon_renet/compare/v0.5.0...v0.5.1
[0.5.0]: https://github.com/simgine/bevy_replicon_renet/compare/v0.4.0...v0.5.0
[0.4.0]: https://github.com/simgine/bevy_replicon_renet/releases/tag/v0.4.0
[0.3.0]: https://github.com/simgine/bevy_replicon/compare/v0.2.0...v0.3.0
[0.2.0]: https://github.com/simgine/bevy_replicon/compare/v0.1.0...v0.2.0
[0.1.0]: https://github.com/simgine/bevy_replicon/releases/tag/v0.1.0
