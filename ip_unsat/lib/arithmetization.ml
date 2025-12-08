(* Translating between logical formulae (lists of clauses) and polynomials *)

(* DONE: Import DavisPutnam properly *)

(* DONE: Port to Zarith *)
(* DONE: Prime-guesser (just use Zarith, use random.int and nextprime) *)
(* DONE (I think): Make everything modulo our prime *)
(* TODO: Polynomial multiplication: Tedium *)
open List
open Dp
open Z
open Parmap

type zint = Z.t

(* Degree 6 at most (7 coeffs, with a_0=a[0], a_6=a[6]) *)
type polynomial = zint * zint * zint * zint * zint * zint * zint

let string_of_poly ((p0, p1, p2, p3, p4, p5, p6) : polynomial) =
  Z.to_string p6 ^ "x^6 + " ^ Z.to_string p5 ^ "x^5 + " ^ Z.to_string p4
  ^ "x^4 + " ^ Z.to_string p3 ^ "x^3 + " ^ Z.to_string p2 ^ "x^2+ "
  ^ Z.to_string p1 ^ "x^1 + " ^ Z.to_string p0

let zero_poly : polynomial = (zero, zero, zero, zero, zero, zero, zero)

let one_poly : polynomial = (one, zero, zero, zero, zero, zero, zero)

let const_term p = match p with v, _, _, _, _, _, _ -> v

let const_poly (value : zint) = (value, zero, zero, zero, zero, zero, zero)

let poly_mod (q : zint) ((p0, p1, p2, p3, p4, p5, p6) : polynomial) =
  (p0 mod q, p1 mod q, p2 mod q, p3 mod q, p4 mod q, p5 mod q, p6 mod q)

let poly_size ((p0, p1, p2, p3, p4, p5, p6) : polynomial) =
  fold_left
    (fun acc x -> Stdlib.( + ) acc (Z.size x))
    0
    [p0; p1; p2; p3; p4; p5; p6]

let rec choose_prime phi phi_k =
  (* Phi is the abstract formula, phi_k is the arithmetization of the final refutation step/conclusion *)
  if phi_k == Z.zero then Z.of_int 2 (* Trivial case *)
  else
    let random_prime (size : int) =
      let c = 1 in
      let const = pow (Z.of_int 2) c in
      let x = pow const size in
      (* nextprime (x + random_int x) *)
      nextprime x
    in
    let guess = random_prime (Dp.formula_size phi) in
    if congruent phi_k zero guess then choose_prime phi phi_k else guess
(* IDEA: Steal a method from the BDD implementation? *)

let poly_add ((p0, p1, p2, p3, p4, p5, p6) : polynomial)
    ((q0, q1, q2, q3, q4, q5, q6) : polynomial) : polynomial =
  (p0 + q0, p1 + q1, p2 + q2, p3 + q3, p4 + q4, p5 + q5, p6 + q6)

let poly_mul (p : polynomial) (q : polynomial) : polynomial =
  let mul_by_const (a0, a1, a2, a3, a4, a5, a6) c =
    (c * a0, c * a1, c * a2, c * a3, c * a4, c * a5, c * a6)
  and is_const_poly p = p == const_poly (const_term p)
  and full_mul ((p0, p1, p2, p3, p4, p5, p6) : polynomial)
      ((q0, q1, q2, q3, q4, q5, q6) : polynomial) : polynomial =
    ( p0 * q0
    , (p1 * q0) + (p0 * q1)
    , (p2 * q0) + (p1 * q1) + (p0 * q2)
    , (p3 * q0) + (p2 * q1) + (p1 * q2) + (p0 * q3)
    , (p4 * q0) + (p3 * q1) + (p2 * q2) + (p1 * q3) + (p0 * q4)
    , (p5 * q0) + (p4 * q1) + (p3 * q2) + (p2 * q3) + (p1 * q4) + (p0 * q5)
    , (p6 * q0) + (p5 * q1) + (p4 * q2) + (p3 * q3) + (p2 * q4) + (p1 * q5)
      + (p0 * q6) )
    (* TODO The algorithm guarantees we never get degrees above 6, but we should maybe have asserts to verify that *)
  in
  match (is_const_poly p, is_const_poly q) with
  | true, true ->
      const_poly (const_term p * const_term q)
  | true, false ->
      mul_by_const q (const_term p)
  | false, true ->
      mul_by_const p (const_term q)
  | false, false ->
      full_mul p q

(* Conceptual: Why does the <=6 guarantee hold? Informally -  *)
let poly_of_formula phi v sigma =
  (*v is the pivot variable, i.e we compute something univariate in v of deg <=6*)
  (* q is the prime we compute modulo *)
  let ncores = Parmap.get_default_ncores () in (* FIXME *)
  let one_minus_x = (one, neg one, zero, zero, zero, zero, zero)
  and x_cubed = (zero, zero, zero, one, zero, zero, zero) in
  let poly_of_clause clause =
    let poly_of_lit lit =
      match lit with
      | Pos var ->
          if var == v then one_minus_x else const_poly (Z.one - sigma.(var))
      | Neg var ->
          if var == v then x_cubed else const_poly (pow sigma.(var) 3)
    in
    Parmap.parmapfold ~ncores:ncores poly_of_lit (L clause) poly_mul one_poly poly_mul
    (* fold (fun acc lit -> poly_mul acc (poly_of_lit lit)) one_poly clause *)
  in
  Parmap.parmapfold ~ncores:ncores poly_of_clause (L phi) poly_add zero_poly poly_add
(* fold_left (fun acc clause -> poly_add acc (poly_of_clause clause)) zero_poly phi *)

(* DONE: On the empty clause (i.e false) this produces one_poly. On the empty DB it produces zero_poly. This is consistent with the arithmetisation. *)
(* DONE: verify whether this intertwining process works (over nonbinary assignments.). Pretty sure it does, by defn of arithmetization *)

exception Undefined

let poly_eval ((p0, p1, p2, p3, p4, p5, p6) : polynomial) (x : zint) =
  p0 + (p1 * x)
  + (p2 * pow x 2)
  + (p3 * pow x 3)
  + (p4 * pow x 4)
  + (p5 * pow x 5)
  + (p6 * pow x 6)

let poly_resolve (poly : polynomial) =
  match poly with
  | a0, a1, a2, a3, a4, a5, a6
    when for_all (fun x -> x = Z.zero) [a2; a4; a5; a6] ->
      const_poly (neg (a3 * a1) + a1 + a0)
  | _ ->
      raise Undefined
(* By the verifier - resolve a univariate polynomial *)

let poly_cleanup (poly : polynomial) =
  match poly with
  | a0, a1, a2, a3, a4, _, a6 ->
      (a0, a2 + a1, zero, a6 + a4 + a3, zero, zero, zero)
(* By the verifier - cleanup a univariate polynomial. *)
