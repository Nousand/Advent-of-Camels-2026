let file = "input.txt"

let parse filename =
    let ic = open_in filename in
    let conv = function
        | 'r' -> 0
        | 'o' -> 1
        | 'y' -> 2
        | 'g' -> 3
        | 'b' -> 4
        | 'v' -> 5
        | _   -> failwith "invalid char" in
    let rec loop acc =
        try
            let dbg = input_char ic in
            let b = conv (dbg) in
            loop(b :: acc)
        with e ->
            close_in_noerr ic;
            List.rev acc
    in loop []

let () =
    let parsed = parse file in
    let sorted = List.fast_sort (fun a b ->
        let a' = if a == 0 then 6 else a in
        let b' = if b == 0 then 6 else b in
        Repr.compare b' a'
    ) parsed in
    let calc pos trg =
        if trg <= pos
        then trg + 6 - pos
        else trg - pos in
    let rec loop ls pos acc =
        match ls with
        | [] -> acc
        | h :: t ->
            let acc' = acc + calc pos h in
            loop t h acc'
    in 
    (* List.iter (fun x -> Printf.printf "%d\n" x) sorted; *)
    loop parsed 0 0
    |> Printf.printf "%d\n";
    loop sorted 0 0
    |> Printf.printf "%d\n"
