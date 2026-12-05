let file = "sample.txt"

let parse filename =
    let ic = open_in filename in
    let rec loop matrix =
        try
            let line = input_line ic in
            loop ((String.fold_left (fun acc c -> 
                match c with
                | '#' -> true  :: acc
                | _   -> false :: acc
            (* Could refactor to use dynarray insteads *)
            ) [] line |> List.rev |> Array.of_list) :: matrix)
        with e ->
            close_in_noerr ic;
            List.rev matrix |> Array.of_list
    in loop []

let () =
    let matrix = parse file in
    let indices = 
        Array.fold_left (fun parent row -> (* Over each row *)
            let (_, posl) = Array.fold_left (fun (i, ls) col -> (* Over each col *)
                if col
                then (i+1, i :: ls)
                else (i+1, ls)
            ) (0, []) row in 
            let posl' = List.rev posl in
            posl' :: parent) [] matrix
    in
    

