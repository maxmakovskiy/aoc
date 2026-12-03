let sample_prg_1 = "obbvb"
let sample_prg_2 = "roygbv"
let sample_prg_3 = "vbgyor"
let sample_prg_4 = "vvvvvv"


let run () =
    let open Solver in
    solve_and_print ~prefix:"part 1" sample_prg_1;
    solve_and_print ~prefix:"part 1" sample_prg_2;
    solve_and_print ~prefix:"part 1" sample_prg_3;
    solve_and_print ~prefix:"part 1" sample_prg_4;
    match Utils.read_file "data.txt" with
    | Some s -> solve_and_print ~prefix:"part 1" s
    | None -> print_endline "Part 1: failed to compute"


