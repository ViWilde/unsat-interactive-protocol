open List

type variable = int

type literal = Pos of variable | Neg of variable

type clause = literal list
(* Should be a set, ideally. Faster *)

type formula = clause list

let var_of_lit l = match l with Pos v -> v | Neg v -> v

let dedup lit clause =
  let rec remove c =
    match c with
    | h :: t ->
        if h = lit then remove t else h :: remove t
    | [] ->
        []
  in
  let rec find_first c =
    match c with
    | h :: t ->
        if h = lit then h :: remove t else h :: find_first t
    | [] ->
        []
  in
  find_first clause

let dedup_var var clause = clause |> dedup (Pos var) |> dedup (Neg var)

let union = append

let cross list1 list2 =
  concat (map (fun e -> map (fun e' -> (e, e')) list2) list1)

let contained_positively var clauses = filter (fun c -> mem (Pos var) c) clauses

let contained_negatively var clauses = filter (fun c -> mem (Neg var) c) clauses

let resolve var cnf =
  let resolve_clause c1 c2 =
    union c1 c2 |> filter (fun v -> var_of_lit v = var)
  in
  let paired =
    cross (contained_positively var cnf) (contained_negatively var cnf)
  in
  let resolve_pairs = map (fun (c1, c2) -> resolve_clause c1 c2) paired
  and elimed_clauses =
    filter (fun c -> mem (Pos var) c || mem (Neg var) c) cnf
  in
  append elimed_clauses resolve_pairs

let cleanup var cnf =
  cnf
  |> filter (fun clause -> mem (Pos var) clause && mem (Neg var) clause)
  |> map (dedup_var var)

(*Next step: Building the version of Davis-Putnam that provides a history*)
let davis_putnam clauses num_vars =
  let macrostep cs v rst =
    fold_left (fun cs v -> cleanup v cs) (resolve v cs) rst
  in
  let rec loop hst vars =
    match vars with
    | cur :: rest ->
        let new_cnf = macrostep (hd hst) cur rest in
        loop (cons new_cnf hst) rest
    | [] ->
        hst
  in
  loop [clauses] (List.init num_vars (fun x->(x+1)) ) (*vars=(1,2,3...n)*)
(* Abstractly, a double-fold over the variable list; produces a history of clause-lists   *)
(* TODO: This is not quite right, I haven't got macrosteps right, so we need history within a macrostep (our atomic steps are Rx, Cx) *)

(* TODO: Read in a formula from a file/string *)

(* Note: For loop indxes idx, we range from 1 to k. For variable indexes we also go by 1...n *)



