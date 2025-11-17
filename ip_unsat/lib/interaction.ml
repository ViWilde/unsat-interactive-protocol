open Prover
open Verifier
open List
open Arithmetization

let make_prover_verifier phi n =
  let history = Dp.davis_putnam phi n in
  let last = hd history in
  let phi_last = poly_of_formula last 0 (Array.make 0 Z.zero) |> const_term in
  let q = choose_prime phi phi_last in
  let pivots = Pivot.pivots n in
  let prov = new prover q history pivots
  and ver = new verifier q (Z.rem phi_last q) (length history) n pivots in
  (prov, ver, length history)

let rec loop (paul : prover) (victor : verifier) (idx : int) =
  if idx <= 0 then true
  else (
    victor#get_assignment |> paul#send |> victor#simulate_macrostep ;
    if victor#is_convinced then loop paul victor (idx - 1) else false )

let main phi ordering =
  let paul, victor, idx_init = make_prover_verifier phi ordering in
  loop paul victor idx_init
