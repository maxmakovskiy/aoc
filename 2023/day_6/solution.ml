type race = { time : int; distance : int; }

(* 
let recordz: race list = [
  { time=7;  distance=9; };
  { time=15; distance=40; };
  { time=30; distance=200; };
] 
 *)

(* 
let recordz: race list = [
  { time=53; distance=313; };
  { time=89; distance=1090; };
  { time=76; distance=1214; };
  { time=98; distance=1201; };
]
 *)

(* 
let recordz: race list = [
  { time=71530;  distance=940200; };
]
 *)


let recordz: race list = [
  { time=53897698; distance=313109012141201; };
]


let curve n ~a = n * (a - n) 

(* 
  Instead of creating big list of points belonging to curve
  we can just simply use binary search.
  Since curve is parabola n * (A - n) where A = 7, 40, 200, ...
  we can run binary search only on the first acsending part of the curve
*)
let rec find_first_win low high ~record ~curve =
  if low >= high then low
  else
    let mid = low + (high - low) / 2 in
    if (curve mid) > record then
      find_first_win low mid ~record ~curve
    else
      find_first_win (mid + 1) high ~record ~curve


(*
  minimal time we hold button for is being found in the straightforward way
  via binary search
  maximal time is simply found by exploiting symmetry of the parabola
  Hence number of ways to win is equal to number of integers between min and max,
  borders are included
*)
let num_ways_to_win (record : race) : int = 
  let mid_time = record.time / 2 in
    let param_curve = curve ~a:record.time in
    let min_win_time = find_first_win 0 mid_time ~record:record.distance ~curve:param_curve in
      let max_win_time = record.time - min_win_time in
        (max_win_time - min_win_time + 1)

let _ = 
  let n_wins = List.map num_ways_to_win recordz in
    let num =  List.fold_left ( * ) 1 n_wins in
      Printf.printf "Number of ways you can beat the record: %d\n" num


