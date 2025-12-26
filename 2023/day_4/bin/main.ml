let rows = [
  "Card 1: 41 48 83 86 17 | 83 86  6 31 17  9 48 53";
  "Card 2: 13 32 20 16 61 | 61 30 68 82 17 32 24 19";
  "Card 3:  1 21 53 59 44 | 69 82 63 72 16 21 14  1";
  "Card 4: 41 92 73 84 69 | 59 84 76 51 58  5 54 83";
  "Card 5: 87 83 26 28 32 | 88 30 70 12 93 22 82 36";
  "Card 6: 31 18 13 56 72 | 74 77 10 23 35 67 36 11"
]

type card = {
  winning_numbers : int list;
  all_numbers : int list;
}

let int_list_of_string s = s
  |> String.split_on_char ' '
  |> List.filter (fun p -> String.length p > 0)
  |> List.map int_of_string

let parse_row row : card = 
  match String.split_on_char ':' row with
  | [] -> {winning_numbers=[]; all_numbers=[]}
  | _::nums -> 
  let parts = String.split_on_char '|' (String.trim (List.hd nums)) in
  {
    winning_numbers = int_list_of_string (List.nth parts 0);
    all_numbers = int_list_of_string (List.nth parts 1);
  }

let rec determine_collisions winning all =
  match winning with
  | [] -> 0
  | hd::tail -> (if List.mem hd all then 1 else 0) + determine_collisions tail all 

let compute_score collisions_count =
  int_of_float (2.0 ** float_of_int (collisions_count-1))

let () = 
  let ps = List.map parse_row rows in
  let scores = List.map
    (fun item -> compute_score (determine_collisions item.winning_numbers item.all_numbers))
    ps in
  Printf.printf "(sample) scores: %s\n" (String.concat "," (List.map (fun s -> string_of_int s) scores));
  Printf.printf "(sample) Part 1: %d\n" (List.fold_left (+) 0 scores)

let () = 
  let lines = Day_4.File.read_lines "data.txt" in 
  let ps = List.map parse_row lines in
  let scores = List.map 
    (fun item -> compute_score (determine_collisions item.winning_numbers item.all_numbers))
    ps in
  Printf.printf "(real) Part 1: %d\n" (List.fold_left (+) 0 scores)

