open Prover
open Verifier
open List
open Arithmetization
open Read

let make_prover_verifier phi n_vars =
  print_endline("Making prover/verifier");
  let history = Dp.davis_putnam phi n_vars in
  let last, rest = (hd history, tl history) in
  let phi_last = poly_of_formula last 0 (Array.make 0 Z.zero) |> const_term in
  let q = choose_prime phi phi_last in
  let pivots = Dp.pivots n_vars in
  (* Has length == length(rest) *)
  let prov = new prover q rest pivots
  and ver =
    new verifier phi q (Z.( mod ) phi_last q) (length history) n_vars pivots
  in
  (prov, ver, length rest)

let rec loop (pearl : prover) (violet : verifier) (idx : int) =
  if idx <= 0 then (violet#final_step ; violet#is_convinced)
  else (
    violet#get_assignment |> pearl#send |> violet#simulate_macrostep ;
    if violet#is_convinced then loop pearl violet (idx - 1) else false )

let run phi n_vars =
  let pearl, violet, idx_init = make_prover_verifier phi n_vars in
  if violet#check_init then loop pearl violet idx_init else false

let main path =
  let phi, n_vars = read_formula path in
  run phi n_vars
