# Team 9: big ['a]s

## Team members

Ethan Song (eys42)

Stephanie Chen (sc2927)

Carissa Zheng (caz39)

Kanat Schoeberlein (kts59)

Charles Xue (cx272)

# Testing

## Including a test suite

To include your test suite, add your test suite filename in the `names` stanza of `test/dune`:

`(tests (names test_board test_cli_display INSERT_TEST_FILENAME) ...)`

Then, `dune test` will execute all test files in the `test/` directory.

## Testing with coverage

If not already installed, run:

`opam install bisect_ppx` and
`opam install batteries`

Run an individual test suite with the command:

`dune exec --instrument-with bisect_ppx test/INSERT_TEST_FILENAME.exe`

This will generate files that look like `bisect*.coverage`.

You can run multiple test files with the bisect instrumentation to generate coverage files.

Run `bisect-ppx-report html` to generate an HTML report of the coverage of all test suites for which you generated `bisect*.coverage` files.

Run `open _coverage/index.html` to open the HTML report in the browser (macOS only).

# Quick start

## Single-Player Mode

`dune exec big_alphas -- --players 1 --difficulty easy` (`easy`, `medium`, or `hard`)

## Two-Player Mode

(SHOULD CHANGE THIS BASED ON WHAT WE DECIDE TO DO IN GAME.ML AND CLI.ML -Kanat)

One player hosts the game using `--difficulty easy` and waits until the second player joins using any other difficulty.

### Single computer

Open two terminals:
Terminal 1 (host): `dune exec big_alphas -- --players 2 --difficulty easy`
Terminal 2 (joining player): `dune exec big_alphas -- --players 2 --difficulty hard`

### Two computers

Requires that both computers are on the same network. The host finds their own IP (Linux: `hostname -I`, Windows: `ipconfig`) and starts first with `dune exec big_alphas -- --players 2 --difficulty easy`.

The joining player sets the host's IP with `BATTLESHIP_HOST=192.168.1.23 dune exec big_alphas -- --players 2 --difficulty hard`
