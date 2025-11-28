open Ip_unsat.Interaction
open Ip_unsat.Read

let main path =
  let phi, n_vars = read_formula path in
  run phi n_vars
;;

main (Array.get Sys.argv 1)
