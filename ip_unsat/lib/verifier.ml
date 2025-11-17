open Arithmetization

class verifier (q : zint) (w_init : zint) (idx_init : int) (n_vars : int)
  (pivots : Pivot.step Array.t) =
  object (_)
    val mutable w = w_init

    val mutable idx = idx_init (* Starts at k *)

    (* So. Once both are initialised, the first round is as follows *)
    (* idx = len(hst)-1 = k*)
    (* verifier 'sends' sigma*)
    (* prover sends M_{k-1} *)
    (* verifier simulates the step used to go from phi_{k-1}->phi_k, and checks if this matches the phi_k sent by the prover in the previous 'round' (the initialisation phase)*)
    (* I am reasonably confident this is correct *)

    val mutable sigma = Array.init (n_vars+1) (fun _ -> Z.random_int q)
    (* sigma[0] is garbage, ignored *)

    val mutable convinced = true

    method get_assignment = sigma

    method is_convinced = convinced

    method simulate_macrostep poly =
      let pivot, step_type = pivots.(idx) in
      let result =
        match step_type with
        | Resolve ->
            poly_resolve poly
        | Cleanup ->
            poly_cleanup poly
      in
      if poly_eval result sigma.(pivot) == w then (
        sigma.(pivot) <- Z.random_int q ;
        w <- poly_eval result sigma.(pivot) ;
        idx <- idx - 1 )
      else convinced <- false
  end
