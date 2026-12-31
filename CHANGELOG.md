# Change Log

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](http://keepachangelog.com/)
and this project adheres to [Semantic Versioning](http://semver.org/).

## [Unreleased]

### Fixed

- `sin`, `cos`, `tan` and `sincos` return NaN for NaN and infinity instead of panicking
- `f32x`: `ldexpf` and `pow_u10` for large exponents, `sin_u35_deterministic` and
  `cos_u35_deterministic` for large arguments, `expfrexpf`
- `f64x`: `fmod` and `remainder` without FMA, `atan2_u10` and `expfrexp` for subnormal numbers
- `f32`: `atan2_u35` for zeros and infinities, precision of `erfc_u15`, `lgamma_u10` and `tgamma_u10`
- `f64`: `pow_u10(0, NaN)`, `log10_u10(-infinity)`
- `fmod`, `remainder` and `pow_u10` with the feature `full_fp_rounding`
- Integer overflows in debug builds

## [v0.3.2] - 2024-01-24

- ported some chenges (fixes) from `sleef`

## [v0.3.1] - 2024-01-01

- Update on `nightly-2024-01-01`

## [v0.3.0] - 2022-08-11

- All functions now generic over size of SIMD vectors. Support all sizes

## [v0.2.0] - 2022-08-08

### Changed

- Ported to `core::simd`

## [v0.1.0] - 2022-08-05

[Unreleased]: https://github.com/rust-embedded/svd2rust/compare/v0.3.2...HEAD
[v0.3.2]: https://github.com/rust-embedded/svd2rust/compare/v0.3.1...v0.3.2
[v0.3.1]: https://github.com/rust-embedded/svd2rust/compare/v0.3.0...v0.3.1
[v0.3.0]: https://github.com/rust-embedded/svd2rust/compare/v0.2.0...v0.3.0
[v0.2.0]: https://github.com/rust-embedded/svd2rust/compare/v0.1.0...v0.2.0
