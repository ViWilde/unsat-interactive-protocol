open List
open Arithmetization


class prover (q : zint) (history_init : Dp.formula List.t)
  (pivots: Pivot.step Array.t )  =
  object (_)
    val mutable history = history_init (* Including phi_last, the constant *)

    val mutable idx =
      length history_init (* Starts at k *)

    (* So. The verifier knows the w corresponding to phi_last. So the first thing we send should be M_{k-1} *)

    (* We compute the pivot var _before_ updating idx, because pivot(i) tells us the pivot var in the step phi_{i-1} -> phi_{i}, i.e the step the verifier will simulate  *)

    method send sigma =
      let pivot = fst(pivots.(idx)) in
      idx <- idx - 1 ;
      history <- tl history ;
      poly_of_formula (hd history) pivot sigma |> poly_mod q
    (* result *)
  end
