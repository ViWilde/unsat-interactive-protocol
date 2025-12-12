(* Read a formula from a dimacs format file.  *)
open Dp
open In_channel
open List
open String

let split = split_on_char ' '

let read_lines path : string list =
  with_open_text path input_lines
  |> filter_map (fun line ->
      let x = trim line in
      if String.starts_with ~prefix:"c" line then None else Some x )
(* Remove comments, trim *)

let read_first_line line : int * int =
  line |> split |> fun s -> (int_of_string (nth s 2), int_of_string (nth s 3))
(* num vars * num clauses *)

let read_clause line : (literal list)=
  line |> split |> List.map int_of_string
  |> List.filter_map (fun i ->
      match i with
      | 0 ->
          None
      | z when z > 0 ->
          Some (Pos z)
      | z when z < 0 ->
          Some (Neg (abs z))
      | _ ->
          None )

let read_formula path : formula_list * int =
  let lines = read_lines path in
  let vars, _ = read_first_line (hd lines)
  and formula = List.map read_clause (tl lines) in
  (formula, vars)
