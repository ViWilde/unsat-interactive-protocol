open Ip_unsat.Interaction
open Ip_unsat.Read
open Filename

let print_bool b =
  match b with true -> print_endline "True" | false -> print_endline "False"

let main path =
  let phi, n_vars = read_formula path and tmp = temp_file (basename path) "" in
  (* tmp = "/home/vivien/d/516/project/ip_unsat/tmp/boop.txt" in *)
  let result, sent, received, vtime, ptime = run phi n_vars tmp in
  print_bool result ;
  print_int (sent + received) ;
  print_endline " B exchanged" ;
  print_float vtime ;
  print_endline "s Verifier runtime" ;
  print_float ptime ;
  print_endline "s Prover runtime"
;;

main (Array.get Sys.argv 1)
