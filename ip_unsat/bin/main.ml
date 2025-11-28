open Ip_unsat.Interaction
open Ip_unsat.Read

let print_bool b =
  match b with true -> print_endline "true" | false -> print_endline "false"

let main path =
  let phi, n_vars = read_formula path in
  print_bool (run phi n_vars)
;;

main (Array.get Sys.argv 1)
