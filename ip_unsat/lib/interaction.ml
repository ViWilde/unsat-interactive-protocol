open Prover
open Verifier
open List
open Arithmetization

let make_prover_verifier phi n =
  let history = Dp.davis_putnam phi n in
  let last = hd history in
  let phi_last = poly_of_formula last 0 (Array.make 0 Z.zero) |> const_term in
  let q = choose_prime phi phi_last in
  let pivots = Dp.pivots n in
  let prov = new prover q history pivots
  and ver = new verifier phi q (Z.rem phi_last q) (length history) n pivots in
  (prov, ver, length history)

let rec loop (pearl : prover) (violet : verifier) (idx : int) =
  if idx <= 0 then (violet#final_step ; violet#is_convinced)
  else (
    violet#get_assignment |> pearl#send |> violet#simulate_macrostep ;
    if violet#is_convinced then loop pearl violet (idx - 1) else false )

let main phi n_vars =
  let pearl, violet, idx_init = make_prover_verifier phi n_vars in
  loop pearl violet idx_init
