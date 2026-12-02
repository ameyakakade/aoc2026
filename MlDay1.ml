(* Parsing *)
let rec parse () =
  match read_int_opt () with
  | Some a -> a :: parse ()
  | None -> []
  | exception End_of_file -> []

let ls = parse ()

(* Encode frequencies of elements of sorted list *)
let encode a = List.fold_left
                 (fun ((elem,freq)::ls as acc) x -> if elem == x then (elem, freq+1)::ls else (x, 1)::acc )
                 [(List.hd a, 1)] (List.tl a)

let cmp_freqs cmp (_, a) (_, b) = cmp a b

let sol cmp = List.sort compare ls
              |> encode
              |> List.sort (cmp_freqs cmp)
              |> List.take 3
              |> List.map fst
              |> List.fold_left ( * ) 1

let p1 ls = sol (Fun.flip compare)
let p2 ls = sol compare

let _ = print_int (p1 ls)
