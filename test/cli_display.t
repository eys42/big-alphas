
Test that help displays the available arguments:

  $ big_alphas --help | grep -E -- '--players|--difficulty|--host|--join'
  usage: big_alphas --players NUMBER [--difficulty LEVEL] [--host | --join IP]
    --players=NUMBER      number of human players: 1 or 2
    --difficulty=LEVEL    machine difficulty: easy, medium, or hard
    --host                host a two-player network game
    --join=IP             join a two-player game using the host's IP address

Test that an invalid number of players is rejected:

  $ big_alphas --players 3 --difficulty easy 2>&1 | grep -- '--players must be 1 or 2'
  big_alphas: --players must be 1 or 2

Test that multiplayer requires host or join:

  $ big_alphas --players 2 2>&1 | grep -- 'requires --host or --join'
  big_alphas: Two-player mode requires --host or --join IP

Test that host and join cannot be used together:

  $ big_alphas --players 2 --host --join 127.0.0.1 2>&1 | grep -- 'Cannot use --host and --join'
  big_alphas: Cannot use --host and --join together
