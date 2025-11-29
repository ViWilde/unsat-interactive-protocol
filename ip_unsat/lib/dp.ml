open List

type variable = int

type literal = Pos of variable | Neg of variable

type clause = literal list
(* Should be a set, ideally. Faster *)

type formula = clause list

type history = formula list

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

let select = filter

let remove f s = filter (fun i -> not (f i)) s

let cross list1 list2 =
  concat (map (fun e -> map (fun e' -> (e, e')) list2) list1)

let contained_positively var clauses = select (fun c -> mem (Pos var) c) clauses

let contained_negatively var clauses = select (fun c -> mem (Neg var) c) clauses

(* TODO optimise algorithmically *)
let resolve var cnf =
  let resolve_clause (c1, c2) =
    union c1 c2 |> remove (fun v -> var_of_lit v = var)
  in
  let paired =
    cross (contained_positively var cnf) (contained_negatively var cnf)
  in
  let resolve_pairs = map resolve_clause paired
  and elimed_clauses =
    remove (fun c -> mem (Pos var) c || mem (Neg var) c) cnf
  in
  append elimed_clauses resolve_pairs

let cleanup var cnf =
  cnf
  |> remove (fun clause -> mem (Pos var) clause && mem (Neg var) clause)
  |> map (dedup_var var)

let clause_size (c : clause) = length c

let formula_size (f : formula) =
  fold_left (fun acc c -> acc + clause_size c) 0 f

let history_size (h : history) =
  fold_left (fun acc f -> acc + formula_size f) 0 h

(*Building the version of Davis-Putnam that provides a history*)
let davis_putnam clauses num_vars : history =
  let rec cleanup_loop hst var =
    if var > num_vars then hst
    else
      let cleaned = cleanup var (hd hst) in
      cleanup_loop (cons cleaned hst) (var + 1)
  in
  let rec loop hst var =
    if var > num_vars then hst
    else
      let resolved = resolve var (hd hst) in
      let post_clean = cleanup_loop (cons resolved hst) (var + 1) in
      loop post_clean (var + 1)
  in
  loop [clauses] 1

type steptype = Resolve | Cleanup

type step = variable * steptype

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
(* Abstractly, a double-fold over the variable list; produces a history of clause-lists   *)
(* DONE: This is not quite right, I haven't got macrosteps right, so we need history within a macrostep (our atomic steps are Rx, Cx) *)

(* DONE: Read in a formula from a file/string *)

(* Note: For loop indxes idx, we range from 1 to k. For variable indexes we also go by 1...n *)
