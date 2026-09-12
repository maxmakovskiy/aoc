module StringMap = Map.Make(String)

type dir = R | L

let dir_of_char = function
| 'R' -> R
| 'L' -> L
| _ -> failwith "Unknown symbol for 'dir'"

let instrs_of_strings (raw : string list) : dir Seq.t =
  String.concat "" raw
  |> String.to_seq 
  |> Seq.map dir_of_char 
  |> Seq.cycle

(* 
let instructions : dir Seq.t = 
  "RL" |> String.to_seq |> Seq.map dir_of_char |> Seq.cycle
let rec instructions : dir Seq.t = fun () ->
  Seq.Cons (R, fun () ->
    Seq.Cons (L, instructions)) 
*)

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

let node_of_str (raw : string) : (string * (string * string)) =
  let 
    key, left, right = String.sub raw 0 3, String.sub raw 7 3, String.sub raw 12 3  
  in
    (key, (left, right))

let nodes_of_strings (raw : string list) =
  raw
  |> List.map node_of_str
  |> List.to_seq
  |> StringMap.of_seq

let instructions = instrs_of_strings @@ read_file "instructions.txt"
let nodes = nodes_of_strings @@ read_file "nodes.txt"

let starting_point = "AAA"
let finish_point = "ZZZ"

let next_key (left, right) instrs =
  let node = Seq.take 1 instrs () in
    match node with
    | Seq.Cons (R, _) -> right, Seq.drop 1 instrs
    | Seq.Cons (L, _) -> left, Seq.drop 1 instrs
    | Seq.Nil -> failwith "End of instruction sequence"

(* 
let string_of_node (key : string) ((left, right) : (string * string)) : string =
  Printf.sprintf "Key=%s (Left=%s; Right=%s)" key left right 
*)

let rec reach_zzz (n:int) (key: string) (instrs : dir Seq.t) : int =
  if key=finish_point then n 
  else
    let curr_node = StringMap.find key nodes in
    (* Printf.printf "Exploring '%s'\n" (string_of_node key curr_node); *)
    let (key, rest_instr) = next_key curr_node instrs in
      reach_zzz (n + 1) key rest_instr
(* 
let () = 
  let n = reach_zzz 0 starting_point instructions in
    Printf.printf "It took %d to reach ZZZ\n" n *)

let () = 
  let n = reach_zzz 0 starting_point instructions in
    Printf.printf "It took %d to reach ZZZ\n" n





