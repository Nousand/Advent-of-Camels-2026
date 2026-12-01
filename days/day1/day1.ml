let filename = "input.txt"

let parse file =
    let ic = open_in file in
    let rec readl acc =
        try
            let line = input_line ic in
            readl (line :: acc)
        with e ->
            close_in_noerr ic;
            acc
    in
    readl []

let () =
    let input = parse filename in
    let tbl = Hashtbl.create (List.length input) in
    List.iter (fun id ->
        match Hashtbl.find_opt tbl id with
        | Some(a) -> Hashtbl.replace tbl id (a + 1)
        | None -> Hashtbl.add tbl id 1
    ) input;
    let freq_list = Hashtbl.fold (fun a b acc ->
        (a, b) :: acc
    ) tbl [] in
    let (ra, rb, rc) = match (List.fast_sort 
        (fun x y -> Repr.compare (snd x) (snd y)) freq_list
        |> List.rev) with
        | a :: b :: c :: _ -> (
            int_of_string (fst a),
            int_of_string (fst b),
            int_of_string (fst c)
        )
        | _ -> failwith "List was shorter than 3"
    in ra * rb * rc
        |> Printf.printf "%d\n"
