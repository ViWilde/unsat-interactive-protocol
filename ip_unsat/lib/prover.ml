open List
open Arithmetization

class prover (q : zint) (history_init : Dp.formula list)
  (pivots_init : Dp.step list) =
  object (_)
    val mutable history = history_init (* Including phi_last, the constant *)

    val mutable idx = length history_init (* Starts at k; *)

    val mutable pivots = pivots_init

    (* So. The verifier knows the w corresponding to phi_last. So the first thing we send should be M_{k-1} *)

    (* We compute the pivot var _before_ updating idx, because pivot(i) tells us the pivot var in the step phi_{i-1} -> phi_{i}, i.e the step the verifier will simulate  *)

    method send sigma =
      let pivot = fst (hd pivots) and phi = hd history in
      (*This is the pivot corresponding to the step from state i -> i+1, and the formula phi_i *)
      idx <- idx - 1 ;
      history <- tl history ;
      pivots <- tl pivots ;
      poly_of_formula phi pivot sigma |> poly_mod q
    (* This sends the polynomial corresponding to state i *)
  end
