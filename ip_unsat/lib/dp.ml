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
(* Build something that gives both history and pivots, as linked lists *)

(* let davis_putnam clauses n = *)
(*   let pivots = Array.make ((n + 1) * (n / 2) +1) (0, Resolve) and *)
(*   (history: formula list)= [] and *)
(*   step_num = ref 1 in *)
(*   for i = 1 to n do *)
(*     pivots.(!step_num) <- (i, Resolve) ; *)
(*     step_num := !step_num + 1 ; *)
(*     for j = i + 1 to n do *)
(*       pivots.(!step_num) <- (j, Cleanup) ; *)
(*       step_num := !step_num + 1 *)
(*     done *)
(*   done ; *)
(*   pivots *)
let rec fold_range_hist next_fn lim hst =
  fold_left (fun hst i -> cons (next_fn i (hd hst)) hst) hst (init lim succ)
  


let davis_putnam clauses num_vars : history =
  let rec cleanup_loop hst var =
    if var == num_vars then hst
    else
      let cleaned = cleanup var (hd hst) in
      cleanup_loop (cons cleaned hst) (var + 1)
  in
  let rec loop hst var =
    if var == num_vars then hst
    else
      let resolved = resolve var (hd hst) in
      let post_clean = cleanup_loop (cons resolved hst) (var + 1) in
      loop post_clean (var + 1)
  in
  loop [clauses] 1



type steptype = Resolve|Cleanup
type step = variable*steptype

let pivots num_vars : step list =
  let rec cleanup_loop steps var =
    if var == num_vars then steps
    else
      cleanup_loop (cons (var, Cleanup) steps) (var + 1)
  in
  let rec loop steps var =
    if var == num_vars then steps
    else
      let post_clean = cleanup_loop (cons (var, Resolve) steps) (var + 1) in
      loop post_clean (var + 1)
  in
  loop [(0, Resolve)] 1 (* The init value is a dummy/no-op, to make the length match up with history *)



(* loop [clauses] (List.init (num_vars - 1) (fun x -> x + 1)) *)
(*vars=(1,2,3...n)*)
(* Abstractly, a double-fold over the variable list; produces a history of clause-lists   *)
(* DONE: This is not quite right, I haven't got macrosteps right, so we need history within a macrostep (our atomic steps are Rx, Cx) *)

(* TODO: Read in a formula from a file/string *)

(* Note: For loop indxes idx, we range from 1 to k. For variable indexes we also go by 1...n *)
