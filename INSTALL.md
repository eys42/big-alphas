# Author information

Name/NetID: Ethan Song (eys42)

Operating system: macOS 27.2.1

OCaml version: 5.3.0

OPAM version: 2.5.2

# Tester information

Name/NetID: Stephanie Chen (sc2927)

Operating system: macOS 15.5

OCaml version: 5.3.0

OPAM version: 2.5.2

# Installation instructions

## Setting up the environment

In the project root directory, run `opam switch create big-alphas 5.3.0` to make a new global OPAM switch named `big-alphas` with OCaml base compiler version 5.3.0.

Optionally, run `opam switch` to verify that you are on the fresh `big-alphas` switch.

To install all required dependencies, run `opam install dune batteries ounit2 lwt_ppx yojson`. 

## Running the test suite

All OUnit2 tests are runnable by executing the command `dune test` in the project root directory.

## Building and running the program

Executing `dune build` in the project root directory builds the program.

Afterwards, the program can be run by executing: `_build/default/bin/main.exe --players NUMBER [--difficulty LEVEL] [--host | --join IP]` in the root directory.

Alternatively, the program can also be run by executing: `dune exec bin/main.exe -- --players NUMBER [--difficulty LEVEL] [--host | --join IP]` in the root directory.

## Command-line options for gameplay

`--players NUMBER`: supply `1` for single-player mode (played against a machine strategy) or `2` for two-player mode.

Single-player mode requires the `--difficulty LEVEL` flag: specify one of `easy`, `medium`, or `hard` to set the skill of the machine strategy.

Two-player mode requires one of `--host` and `--join IP`. Use `--host` to host a game on your own machine. Use `--join IP` to join a game hosted at `IP` (an IPv4 or IPv6 address). The host must start the hosted game before a second player tries to join it.

Happy playing!