open Dp

type steptype = Resolve|Cleanup
type step = variable*steptype

let pivots n =
  let a = Array.make ((n + 1) * (n / 2)) (0, Resolve) in
  let step_num = ref 0 in
  for i = 1 to n do
    a.(!step_num) <- (i - 1, Resolve) ;
    step_num := !step_num + 1 ;
    for j = i + 1 to n do
      a.(!step_num) <- (j - 1, Cleanup) ;
      step_num := !step_num + 1
    done
  done ;
  a


