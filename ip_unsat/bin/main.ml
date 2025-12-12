open Ip_unsat.Interaction
open Ip_unsat.Read
open Filename

(* let print_bool b = *)
(*   match b with true -> print_endline "True" | false -> print_endline "False" *)

let main path =
  let phi, n_vars = read_formula path
  and tmp =
    temp_file (basename path) ""
    (* tmp = "/home/vivien/d/516/project/ip_unsat/tmp/boop.txt" in *)
  in
  let result = {(run phi n_vars tmp) with dp_proof_size= (Unix.stat tmp).st_size} in
  print_endline (Yojson.Safe.to_string (yojson_of_profile result));
  FileUtil.rm [tmp]
  
;;

main (Array.get Sys.argv 1)
