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
        (Array.fold_left (fun parent row -> (* Over each row *)
            let (_, posl) = Array.fold_left (fun (i, ls) col -> (* Over each col *)
                if col
                then (i+1, i :: ls)
                else (i+1, ls)
            ) (0, []) row in 
            let posl' = List.rev posl in
            posl' :: parent
        ) [] matrix) |> List.rev in
    let rec per_line acc line_num mxt_rst =
        match mxt_rst with
        | [] -> acc
        | row :: rem_row ->
            let doit h t =
                List.fold_left (fun acc i ->
                    let size = i - h in
                    try
                        match 
                            matrix.(line_num).(line_num+size), (* TODO Change to col number *)
                            matrix.(line_num+size).(line_num)
                        with
                        | true, true -> acc + 1
                        | _, _ -> acc
                    with e -> acc
                ) 0 t
            in 
            let rec loop acc ls =
                match ls with
                | [] -> acc
                | h :: t -> let res = doit h t in loop res t
            in let res = loop 0 row (* TODO *)
    in per_line 0 indices
    |> Printf.printf "%d\n"

