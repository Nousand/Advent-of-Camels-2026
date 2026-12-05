let file = "input.txt"

let parse filename =
    (* explode_string from: https://batsov.com/articles/2022/10/24/ocaml-tips-converting-a-string-to-a-list-of-characters/*)
    let explode_string s = List.init (String.length s) (String.get s) in

    let parsed = In_channel.with_open_text filename In_channel.input_all
    |> String.split_on_char '\n'
    |> List.map (fun line ->
        explode_string line
        |> List.map (fun c ->
            match c with
            | '#' -> true
            | _   -> false)) in

    let indices = parsed
    |> List.map (fun ls -> ls
        |> List.filter_mapi (fun i v ->
            if v
            then Some(i)
            else None)) in

    let matrix = parsed
    |> List.map (fun ls -> Array.of_list ls)
    |> Array.of_list
    in (matrix, indices)

let () =
    let (matrix, indices) = parse file in
    let rec line_fold acc row_n ls =
        match ls with
        | [] | [_] -> acc
        | h :: t -> 
            let acc' = List.fold_left (fun iacc re ->
                let w = re - h in
                try
                    match matrix.(row_n+w).(h), matrix.(row_n+w).(re) with
                    | true, true -> iacc + 1
                    | _ -> iacc
                with e -> iacc) 0 t in
            line_fold (acc + acc') row_n t in
    let rec loop acc row_n ls =
        match ls with
        | [] | [_] -> acc
        | h :: t -> 
            let acc' = (line_fold 0 row_n h) + acc in
            loop acc' (row_n + 1) t
    in loop 0 0 indices
    |> Printf.printf "%d\n"
