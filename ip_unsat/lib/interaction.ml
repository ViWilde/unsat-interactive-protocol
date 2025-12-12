open Prover
open Verifier
open Arithmetization
(* open Read *)
(* #require "ppx_yojson_conv";; *)
open Ppx_yojson_conv_lib.Yojson_conv.Primitives


type profile =
  { bytes_sent: int
  ; bytes_received: int
  ; vtime: float
  ; ptime: float
  ; result: bool
  ; dp_time: float
  ; dp_proof_size: int} [@@deriving yojson][@@@deriving.end]


let make_prover_verifier phi n_vars tmpfile =
  let history_size = (n_vars + 1) * n_vars / 2 |> succ in
  let t = Sys.time () in
  let last, lines =
    Out_channel.with_open_text tmpfile (Dp.davis_putnam phi n_vars)
  in
  let dp_time = Sys.time () -. t in
  let phi_last =
    poly_of_formula (Dp.to_array last) 0 (Array.make 0 Z.zero) |> const_term
  in
  let phi' = Dp.to_array phi in
  let q = choose_prime phi' phi_last in
  let pivots = Dp.pivots n_vars in
  (* Has length == length(rest) *)
  let prov =
    new prover q pivots (history_size - 1) (In_channel.open_text tmpfile) lines
  and ver =
    new verifier phi' q (Z.rem phi_last q) history_size n_vars pivots
  in
  (prov, ver, history_size - 1, dp_time)

let rec loop (pearl : prover) (violet : verifier) (idx : int) : profile =
  let return () =
    { bytes_sent= violet#bytes_sent
    ; bytes_received= violet#bytes_received
    ; vtime= violet#vtime
    ; ptime= pearl#ptime
    ; result= violet#is_convinced
    ; dp_time= 0.0
    ; dp_proof_size= 0 }
  in
  if idx <= 0 then (
    violet#final_step ;
    In_channel.close pearl#channel ;
    return () )
  else (
    violet#get_assignment |> pearl#send |> violet#simulate_macrostep ;
    if violet#is_convinced then loop pearl violet (idx - 1) else return () )

let run phi n_vars tmpfile : profile =
  let pearl, violet, idx_init, dp_time =
    make_prover_verifier phi n_vars tmpfile
  in
  if violet#check_init then {(loop pearl violet idx_init) with dp_time}
  else
    { bytes_sent= 0
    ; bytes_received= 0
    ; vtime= 0.0
    ; ptime= 0.0
    ; result= false
    ; dp_time
    ; dp_proof_size= 0 }

