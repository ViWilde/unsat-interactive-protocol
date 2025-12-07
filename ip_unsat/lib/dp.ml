open List

type variable = int

type literal = Pos of variable | Neg of variable

type clause = literal list
(* Should be a set, ideally. Faster *)

type formula = clause list

type history = formula list

(*--------- Serialisation*)
(* open Out_channel *)
module OC = Out_channel
module S = Core.Sexp

let of_formula phi =
  let of_lit lit =
    S.Atom (string_of_int (match lit with Pos x -> x | Neg x -> -x))
  in
  let of_clause c = S.List (List.map of_lit c) in
  S.List (List.map of_clause phi)

exception InvalidSexp

let[@warning "-8"] to_formula (S.List cs) =
  let to_lit (S.Atom lit) =
    match int_of_string lit with
    | z when z > 0 ->
        Pos z
    | z when z < 0 ->
        Neg (abs z)
    | _ ->
        raise InvalidSexp
  in
  let to_clause (S.List lits) = List.map to_lit lits in
  List.map to_clause cs

(* spec: append, return index of the start of this formula *)
let append_formula channel phi =
  let start = OC.pos channel in
  phi |> of_formula |> S.to_string |> output_string channel ;
  OC.output_string channel "\n" ;
  start

(* Logic *)

let var_of_lit l = match l with Pos v -> v | Neg v -> v

let select = filter

let remove f s = filter (fun i -> not (f i)) s

let rec dedup lit clause =
  match clause with
  | h :: t ->
      if h = lit then h :: remove (fun c -> c = lit) t else h :: dedup lit t
  | [] ->
      []

let dedup_var var clause = clause |> dedup (Pos var) |> dedup (Neg var)

(* let union = append *)

let cross (list1, list2) =
  concat (map (fun e -> map (fun e' -> (e, e')) list2) list1)

let contained phi var =
  fold_left
    (fun (pos, neg) clause ->
      match (mem (Pos var) clause, mem (Neg var) clause) with
      | true, true ->
          (clause :: pos, clause :: neg)
      | false, false ->
          (pos, neg)
      | true, false ->
          (clause :: pos, neg)
      | false, true ->
          (pos, clause :: neg) )
    ([], []) phi

(* TODO optimise algorithmically *)
let resolve phi var =
  let resolve_clause (c1, c2) =
    append c1 c2 |> remove (fun v -> var_of_lit v = var)
  in
  let resolve_pairs = map resolve_clause (cross (contained phi var))
  and elimed_var = remove (fun c -> mem (Pos var) c || mem (Neg var) c) phi in
  append elimed_var resolve_pairs

let cleanup phi var =
  phi
  |> remove (fun clause -> mem (Pos var) clause && mem (Neg var) clause)
  |> map (dedup_var var)

let clause_size (c : clause) = length c

let formula_size (phi : formula) =
  fold_left (fun acc c -> acc + clause_size c) 0 phi

let history_size (h : history) =
  fold_left (fun acc f -> acc + formula_size f) 0 h

(*Building the version of Davis-Putnam that provides a history*)
(* Spec: formula is phi_k, and the list is a list of linebreaks in the file *)
let davis_putnam clauses num_vars out_channel : formula * int64 List.t =
  let write = append_formula out_channel in
  let cleanup_loop phi lines vars =
    let clean_and_write phi var =
      let phi' = cleanup phi var in
      (phi', write phi')
    in
    fold_left
      (fun (phi, lines) var ->
        let phi', newline = clean_and_write phi var in
        (phi', newline :: lines) )
      (phi, lines) vars
  in
  let rec resolve_loop phi lines vars =
    let full_step v vs =
      let resolved = resolve phi v in
      let newline = write resolved in
      cleanup_loop resolved (newline :: lines) vs
    in
    match vars with
    | v :: vs ->
        let phi', lines' = full_step v vs in
        resolve_loop phi' lines' vs
    | [] ->
        (phi, lines)
  in
  let _ = append_formula out_channel clauses in
  resolve_loop clauses [0L] (List.init num_vars succ)

type steptype = Resolve | Cleanup

type step = variable * steptype

(* TODO: rewrite iteratively, with file writes *)
let pivots num_vars : step list =
  let rec cleanup_loop steps var =
    if var > num_vars then steps
    else cleanup_loop (cons (var, Cleanup) steps) (var + 1)
  in
  let rec loop steps var =
    if var > num_vars then steps
    else
      let post_clean = cleanup_loop (cons (var, Resolve) steps) (var + 1) in
      loop post_clean (var + 1)
  in
  loop [] 1

(* loop [(0, Resolve)] 1 *)
(* The init value is a dummy/no-op, to make the length match up with history *)

(* loop [clauses] (List.init (num_vars - 1) (fun x -> x + 1)) *)
(*vars=(1,2,3...n)*)
(* Note: For loop indxes idx, we range from 1 to k. For variable indexes we also go by 1...n *)
