let file = "sample.txt"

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
    let calc pos trg =
        if trg <= pos
        then pos + ( 6 - ( pos - trg))
        else trg - pos in
    let rec loop ls pos acc =
        match ls with
        | [] -> acc
        | h :: t ->
            let acc' = acc + calc pos h in
            Printf.printf "Pos %d, Trg %d, Prev Res %d, New Res %d\n" pos h acc acc';
            loop t h acc'
    in loop (parse file) 0 0
    |> Printf.printf "%d\n"
