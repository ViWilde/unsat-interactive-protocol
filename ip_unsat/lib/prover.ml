open List
open Arithmetization
open Dp
open In_channel

exception End_Of_History

class prover (q : zint) (pivots_init : Dp.step list) (idx_init : int)
  (history_channel : in_channel) (lines : int64 list) =
  object (self)
    val mutable history_channel = history_channel

    val mutable idx = idx_init (* Starts at k; *)

    val mutable pivots = pivots_init

    val mutable lines = tl lines
    (* the last entry in lines is the start of the empty formula, ignore that *)

    val mutable time = 0.0

    (* So. The verifier knows the w corresponding to phi_last. So the first thing we send should be M_{k-1} *)

    (* We compute the pivot var _before_ updating idx, because pivot(i) tells us the pivot var in the step phi_{i-1} -> phi_{i}, i.e the step the verifier will simulate  *)

    method channel = history_channel

    method ptime = time

    method get_history_line =
      let line_start = hd lines in
      lines <- tl lines ;
      seek history_channel line_start ;
      match input_line history_channel with
      | Some s ->
          s |> Core.Sexp.of_string |> to_formula
      | None ->
          raise End_Of_History

    method send sigma =
      let t = Sys.time () in
      let pivot = fst (hd pivots) and phi = self#get_history_line in
      (*This is the pivot corresponding to the step from state i -> i+1, and the formula phi_i *)
      idx <- idx - 1 ;
      (* history <- tl history ; *)
      pivots <- tl pivots ;
      let p = poly_of_formula phi pivot sigma |> poly_mod q in
      time <- time +. (Sys.time () -. t) ;
      p
  end
