# Changelog

Version history for `cardano-ledger-release-tool`

## 0.6.0.0

* Add a `release` group of subcommands: `check` and `post`
  - `release post` tags each package at the commit CHaP records for it and refuses to proceed
    if an existing tag points elsewhere
* Add the `changelogs check-versions` subcommand

## 0.5.2.1

* Make the list of supported nix systems explicit, and drop `x86_64-darwin`

## 0.5.2.0

* Fix a bug in handling explicit host names in Nix input URLs

## 0.5.1.0

* Handle explicit host names in Nix input URLs
* Add logging in `cleret cabal test`
* Continue if an exe or test fails in `cleret cabal {test,run}`

## 0.5.0.0

* Add the `cabal relativize-plan` subcommand

## 0.4.0.1

* Refactor CI artifact handling and installation

## 0.4.0.0

* Add new `cabal` subcommands: `list-bins`, `run`, `test`
* Output changelog parsing errors without colour
* Sort the output of `cabal targets`
* Add short option variants to `workflow check-test-matrix`
* Support passing directories as well as files on the command line
* Support multiple verbosity levels with `-v`
* Add a `failures` group of subcommands
* Handle private repos in the `nix hashes` subcommand

## 0.3.0.0

* Add a `nix` group of subcommands

## 0.2.0.2

* Fix a bug in the GH action that installs cleret

## 0.2.0.1

* Add a reusable GH action that installs cleret

## 0.2.0.0

* Add a `cabal` group of subcommands
* Add a `workflow` group of subcommands
* Make the `changelogs` subcommand a group
* Rename the executable to `cleret`
* Add `-V` as a short-option form of `--version`

## 0.1.1.0

* Add a `--version` option
* Shorten executable name to `clrt`

### changelogs

* Improve error reporting
  - Catch and report IO exceptions
  - Exit with a failure if exceptions or errors occurred
* Stop appending an extra blank line when writing to stdout

## 0.1.0.0

* Restructure as a single `cardano-ledger-release-tool` app with subcommands

## 0.0.0.0

### changelogs

* Initial release of the `changelogs` app
