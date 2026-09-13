module type Solution = sig
  val reduce: int list -> int list list
  val predict_history: int list list -> int
end

module type Part = sig
  val invert_order: int list -> int list
  val directed_predict: int list -> int
end

module Solver (P : Part) : Solution = struct
  let adjacent_distances (l : int list) : int list =
    let minuend = List.drop 1 l in
    let subtrahend = List.take (List.length l - 1) l in
      List.map2 ( - ) minuend subtrahend

  let rec reduce (l : int list) : int list list =
    let num_non_zeros = List.length @@ List.filter (fun x -> x <> 0) l in
    if num_non_zeros > 0 then
      let distances = adjacent_distances l in
        (P.invert_order l) :: reduce distances
    else [l] 

  let predict_history (rows: int list list) : int = 
    rows
    |> List.map List.hd
    |> P.directed_predict
end


module Part1 = struct
  let invert_order: int list -> int list = List.rev
  let directed_predict: int list -> int = List.fold_left ( + ) 0
end

module Part2 = struct
  let generate_term idx n =
    let r = idx mod 2 in
    let one = int_of_float @@ ( ** ) (-1.) (float_of_int r) in
      one * n

  let invert_order: int list -> int list = Fun.id

  let directed_predict (l : int list) : int = 
    l
    |> List.mapi generate_term
    |> List.fold_left ( + ) 0 

end

let read_file (filename : string) : string list =
  let lines = ref [] in
    let chan = open_in filename in
      try
        while true; do
          lines := input_line chan :: !lines
        done;
        !lines
      with End_of_file ->
        close_in chan;
        List.rev !lines

let values_of_lines (lines: string list) : int list list =
  List.map (fun line -> 
    line 
    |> String.split_on_char ' ' 
    |> List.map int_of_string
  ) lines

module Part1Solution = Solver (Part1)
module Part2Solution = Solver (Part2)

let solve_file (filename : string) (solve_entry : (int list -> int)) : int =
  filename
  |> read_file
  |> values_of_lines
  |> List.map solve_entry
  |> List.fold_left ( + ) 0

let solve_entry_part_1 (entry: int list) : int =
  let open Part1Solution in
  entry
  |> reduce
  |> predict_history

let solve_entry_part_2 (entry: int list) : int =
  let open Part2Solution in
  entry
  |> reduce
  |> predict_history


let print_results (title : string) (part1 : int) (part2 : int) : unit =
  Printf.printf "\n== %s:\n\n" (String.uppercase_ascii title);
  Printf.printf "(Part 1) Sum: %d\n" part1;
  Printf.printf "(Part 2) Sum: %d\n" part2

let () = 
  let part1_sample = solve_file "sample.txt" solve_entry_part_1 in
  let part2_sample = solve_file "sample.txt" solve_entry_part_2 in
    print_results "sample" part1_sample part2_sample;
  let part1_real = solve_file "values.txt" solve_entry_part_1 in
  let part2_real = solve_file "values.txt" solve_entry_part_2 in
    print_results "real entries" part1_real part2_real;

