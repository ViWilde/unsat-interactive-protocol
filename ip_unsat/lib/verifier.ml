open Arithmetization
open List

class verifier (phi : Dp.formula) (q : zint) (w_init : zint) (idx_init : int)
  (n_vars : int) (pivots_init : Dp.step list) =
  object (_)
    val mutable w = w_init

    val mutable idx = idx_init (* Starts at k *)

    val mutable pivots = pivots_init

    (* So. Once both are initialised, the first round is as follows *)
    (* idx = len(hst) = k*)
    (* verifier 'sends' sigma*)
    (* prover sends M_{k-1} *)
    (* verifier simulates the step used to go from phi_{k-1}->phi_k, and checks if this matches the phi_k sent by the prover in the previous 'round' (the initialisation phase)*)
    (* I am reasonably confident this is correct *)
    (* DONE: THere might be a nasty off-by-one error between the history and pivot lists *)

    val mutable sigma = Array.init (n_vars + 1) (fun _ -> Z.random_int q)
    (* sigma[0] is garbage, ignored *)

    val mutable convinced = true

    method get_assignment = sigma

    method is_convinced = convinced

    method check_init =
      if w = Z.zero then (
        convinced <- false ;
        false )
      else true

    method simulate_macrostep poly =
      let pivot, step_type = hd pivots in
      (* DONE mod vs rem *)
      let result =
        match step_type with
        | Resolve ->
            poly_resolve poly
        | Cleanup ->
            poly_cleanup poly
      in
      pivots <- tl pivots ;
      if Z.congruent (poly_eval result sigma.(pivot)) w q then (
        sigma.(pivot) <- Z.random_int q ;
        w <- poly_eval poly sigma.(pivot) ;
        w <- Z.(mod) w q;
        (* Evaluate it on the poly given to us, in prep for the next step *)
        idx <- idx - 1 )
      else convinced <- false

    (* DONE We need the final step of computing B(phi) with the full final assignment *)
    method final_step =
      let pivot = 1 in
      let expected_w =
        poly_of_formula phi pivot sigma
        |> poly_mod q
        |> fun p -> poly_eval p sigma.(pivot)
        (* Probably a better way to do this but this is accurate and uses existing primitives *)
      in
      if not (Z.congruent  w expected_w q) then convinced <- false
  end
