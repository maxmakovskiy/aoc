let read_file (filename : string) : string list  =
  try
    In_channel.with_open_text
      filename
      In_channel.input_lines
  with Sys_error msg ->
    failwith ("Failed to read from file: " ^ msg)

module Int_tbl = Hashtbl.Make(struct
    type t = int
    let equal = Int.equal
    let hash = Hashtbl.hash
end);;

let count tbl symbol =
    match Int_tbl.find_opt tbl symbol with
    | Some n -> Int_tbl.replace tbl symbol (n + 1)
    | None -> Int_tbl.add tbl symbol 0

let solver filename sorter =
    let data = 
        read_file filename
        |> List.map int_of_string
    in
    let tbl = Int_tbl.create (List.length data) in
    List.iter (fun x -> count tbl x) data;
    (* Int_tbl.fold (fun c n l -> (c,n) :: l) tbl [] *)
    List.of_seq @@ Int_tbl.to_seq tbl
    |> List.sort sorter
    |> List.take 3
    |> List.map (fun (k,_) -> k)
    |> List.fold_left ( * ) 1
    
 let () =
     let p1 = solver "data-sample.txt" (fun (_, v1) (_, v2) -> Int.compare v2 v1) in
     let p2 = solver "data-sample.txt" (fun (_, v1) (_, v2) -> Int.compare v1 v2) in
     Printf.printf "(sample) 3-most popular %d\n" p1;
     Printf.printf "(sample) 3-least popular %d\n" p2
    
  let () =
     let p1 = solver "data.txt" (fun (_, v1) (_, v2) -> Int.compare v2 v1) in
     let p2 = solver "data.txt" (fun (_, v1) (_, v2) -> Int.compare v1 v2) in
     Printf.printf "3-most popular %d\n" p1;
     Printf.printf "3-least popular %d\n" p2
    
    

