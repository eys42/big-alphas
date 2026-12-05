(* Runs the game by calling Game.run. *)

open Big_alphas

let () = Game.run (Cli.parse_args ())
