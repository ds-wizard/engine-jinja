# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]


## [1.2.0] - 2026-12-13

Adds Python 3.15 builds and drops the Python 3.10 and 3.11 builds. The library
interface is unchanged.

### Added

- Build targets for Python 3.15

### Changed

- Updated Nuitka to 4.4.3 (Python 3.15 needs Nuitka 4.4 or newer)
- The Haskell example is built and tested with Python 3.12, the Python of its
  Ubuntu 24.04 image

### Removed

- Dropped Python 3.10 (end of life) and 3.11 build targets


## [1.1.0] - 2026-09-09

Maintenance release updating the bundled dependencies and the build toolchain.
The library interface is unchanged.

### Changed

- Updated bundled MarkupSafe to 3.0.3
- Updated Nuitka to 4.2.1
- Updated the Haskell example to Stack 3.11.1, Stackage lts-24.58, and the
  `ubuntu:24.04` base image

### Removed

- Dropped `ubuntu-22.04` and `ubuntu-22.04-arm` build targets (GitHub Actions
  runner images deprecated as of 2026-09-17, unsupported from 2027-04-17)


## [1.0.0] - 2025-08-15

Initial version of the library.


[Unreleased]: https://github.com/ds-wizard/engine-jinja/compare/v1.2.0...HEAD
[1.2.0]: https://github.com/ds-wizard/engine-jinja/compare/v1.1.0...v1.2.0
[1.1.0]: https://github.com/ds-wizard/engine-jinja/compare/v1.0.0...v1.1.0
[1.0.0]: https://github.com/ds-wizard/engine-jinja/releases/tag/v1.0.0
