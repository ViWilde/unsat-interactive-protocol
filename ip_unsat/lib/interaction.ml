open Prover
open Verifier
open Arithmetization
open Read

let make_prover_verifier phi n_vars tmpfile =
  (* let out_channel = Out_channel.open_text tmpfile *)
  let history_size = (n_vars + 1) * n_vars / 2 |> succ in
  let last, lines =
    Out_channel.with_open_text tmpfile (Dp.davis_putnam phi n_vars)
  in
  let phi_last = poly_of_formula last 0 (Array.make 0 Z.zero) |> const_term in
  let q = choose_prime phi phi_last in
  let pivots = Dp.pivots n_vars in
  (* Has length == length(rest) *)
  let prov =
    new prover q pivots (history_size - 1) (In_channel.open_text tmpfile) lines
  and ver =
    new verifier phi q (Z.( mod ) phi_last q) history_size n_vars pivots
  in
  (prov, ver, history_size-1)

let rec loop (pearl : prover) (violet : verifier) (idx : int) =
  if idx <= 0 then (
    violet#final_step ;
    In_channel.close pearl#channel ;
    (violet#is_convinced, violet#bytes_sent, violet#bytes_received) )
  else (
    violet#get_assignment |> pearl#send |> violet#simulate_macrostep ;
    if violet#is_convinced then loop pearl violet (idx - 1)
    else (false, violet#bytes_sent, violet#bytes_received) )

let run phi n_vars tmpfile =
  let pearl, violet, idx_init = make_prover_verifier phi n_vars tmpfile in
  if violet#check_init then loop pearl violet idx_init else (false, 0, 0)

let main path =
  let phi, n_vars = read_formula path in
  run phi n_vars
