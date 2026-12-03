let pos_of_sym = function
| 'r' -> 6
| 'o' -> 1
| 'y' -> 2
| 'g' -> 3
| 'b' -> 4
| 'v' -> 5
|  _  -> failwith "Unknown symbol in the program"

let sym_of_pos = function
| 6 -> 'r'
| 1 -> 'o'
| 2 -> 'y'
| 3 -> 'g'
| 4 -> 'b'
| 5 -> 'v'
|  _  -> failwith "Unknown pos in the program"

let transform_prg prg = prg
|> String.to_seq
|> Seq.map pos_of_sym
|> List.of_seq
|> List.sort (fun x y -> Int.compare y x)
|> List.to_seq
|> Seq.map sym_of_pos
|> String.of_seq


let run () =
    let open Solver in
    let sample_prg_1 = transform_prg "vrvbvg" in
    let sample_prg_2 = transform_prg "rybryb" in
    let sample_prg_3 = transform_prg "groovyyoyo" in
    let sample_prg_4 = transform_prg "roygbvroygbvroygbv" in
    solve_and_print ~prefix:"part 2" sample_prg_1;
    solve_and_print ~prefix:"part 2" sample_prg_2;
    solve_and_print ~prefix:"part 2" sample_prg_3;
    solve_and_print ~prefix:"part 2" sample_prg_4;
    match Utils.read_file "data.txt" with
    | Some s -> 
        let prg = transform_prg s in
        solve_and_print ~prefix:"part 2" prg
    | None -> print_endline "Part 2: failed to compute"







