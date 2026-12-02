let travel (map : char Seq.t) (program : string) : int = 
    let prg_len = String.length program in
    let rec travel_aux map_curr_idx map_prev_idx program_idx acc =
        if program_idx = prg_len then
            acc
        else
            let p = program.[program_idx] in
            match (Seq.drop map_curr_idx map) () with
            | Seq.Cons (m, _) ->
                let next_map_idx = map_curr_idx + 1 in
                let next_prg_idx = program_idx + 1 in
                if Char.equal m p then
                    let distance = map_curr_idx - map_prev_idx in
                    travel_aux next_map_idx map_curr_idx next_prg_idx (acc + distance)
                else
                    travel_aux next_map_idx map_prev_idx program_idx acc
            | Seq.Nil -> 0
    in travel_aux 1 0 0 0

let map = "roygbv"
    |> String.to_seq 
    |> Seq.cycle

let sample_prg_1 = "obbvb"
let sample_prg_2 = "roygbv"
let sample_prg_3 = "vbgyor"
let sample_prg_4 = "vvvvvv"

let read_file (filename : string) : string option =
    In_channel.with_open_text
      filename
      In_channel.input_line

let solve_and_print prg =
    let r = travel map prg in
    let p = if (String.length prg) > 10 then
        (String.sub prg 0 7) ^ "..."
    else
        prg
    in Printf.printf "Result: %d for the Program: [%s]\n" r p


let () =
    solve_and_print sample_prg_1;
    solve_and_print sample_prg_2;
    solve_and_print sample_prg_3;
    solve_and_print sample_prg_4;
    match read_file "data.txt" with
    | Some s -> solve_and_print s
    | None -> print_endline "Nothing";





