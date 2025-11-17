open Dp

type steptype = Resolve|Cleanup
type step = variable*steptype

let pivots n =
  let a = Array.make ((n + 1) * (n / 2) +1) (0, Resolve) in
  let step_num = ref 1 in
  for i = 1 to n do
    a.(!step_num) <- (i, Resolve) ;
    step_num := !step_num + 1 ;
    for j = i + 1 to n do
      a.(!step_num) <- (j, Cleanup) ;
      step_num := !step_num + 1
    done
  done ;
  a

(* Hack: Basically doing 1-indexing by ignoring a[0] *)


