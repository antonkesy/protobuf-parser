# Changelog for `protobuf-parser`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## Unreleased

### Added

- Integer, float, message and list option values, and option names like `(foo).bar`
- Options in services and rpcs, negative enum values
- `import public` and `import weak`
- `extend`, to define custom options
- Empty statements
- Hexadecimal and octal numbers
- Single-quoted strings, escape sequences and adjacent string concatenation

### Changed

- `imports` contains `Import` instead of `ImportPath`
- `Protobuf` has a new field `extends`
- `Service` contains `ServiceField` instead of `RPC`, `RPC` has a list of options
- `EnumNumber` is `Int32` instead of `Word32`
- `MapKey` has a new constructor `BoolKey`
- Reserved numbers are a list of `ReservedRange` instead of all single numbers

### Fixed

- Reject invalid map keys, labels and maps in `oneof`, labels on maps, empty `oneof`,
  `min` in reserved ranges and `syntax` after other definitions
- Parse time no longer grows quadratically with the number of definitions

## 0.1.0.0 - YYYY-MM-DD
