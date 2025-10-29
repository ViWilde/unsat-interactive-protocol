open List

type variable = int

type literal = Pos of variable | Neg of variable

type clause = literal list
(* type clause_set = clause list *)

(* type clause_id = int (\*abstractly index into a DB/list*\) *)

type variable_meta =
  {contained_positively: clause list; contained_negatively: clause list}
(* Make a hashmap *)

let empty_meta = {contained_positively= []; contained_negatively= []}

type db =
  {clauses: clause list; variables: variable list; metas: variable_meta Array.t}
(* variables gives us an ordering *)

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

let resolve var db =
  let meta = db.metas.(var)
  and _ = db.metas.(var) <- empty_meta
  and resolve_clause c1 c2 =
    union c1 c2 |> filter (fun v -> var_of_lit v = var)
  in
  let paired = cross meta.contained_positively meta.contained_negatively in
  let resolve_pairs = map (fun (c1, c2) -> resolve_clause c1 c2) paired
  and elimed_clauses =
    filter (fun c -> mem (Pos var) c || mem (Neg var) c) db.clauses
  in
  {db with clauses= append elimed_clauses resolve_pairs}
  (* This is incorrect, we need to update the contained. Maybe we should just do it naively? *)
(* Map it over resolved *)

let cleanup var db =
  let new_clauses =
    db.clauses
    |> filter (fun clause -> mem (Pos var) clause && mem (Neg var) clause)
    |> map (dedup_var var)
  and _ =
    let meta = db.metas.(var) in
    let new_pos =
      meta.contained_positively
      |> filter (fun c -> mem (Neg var) c)
      |> map (dedup_var var)
    and new_neg =
      meta.contained_negatively
      |> filter (fun c -> mem (Pos var) c)
      |> map (dedup_var var)
    in
    db.metas.(var) <-
      {contained_positively= new_pos; contained_negatively= new_neg}
  in
  {db with clauses= new_clauses}
(* For c in contained positively, if c in contained negatively, filter. And vice versa *)
(* Note: This is wrong in a subtle way; we need to update the metas to reflect the dedup. Workaround is just use clause ids/indexes.   *)
(* If we do IDs: The clause list becomes a hashmap  *)
(* DONE! No longer subtly wrong, change to hashmap if performance necessitates  *)

(*Next step: Building the version of Davis-Putnam that provides a history*)

let rec davis_putnam db = ()
(* Abstractly, a double-fold over the variable list; the initial db is our acc    *)
