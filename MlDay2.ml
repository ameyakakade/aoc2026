(* Part 1 *)
let wp i = String.sub "roygbv" (i mod 6) 1

let rec get_next start c = if String.equal (wp start) c then start else get_next (start+1) c

let rec sol p = String.fold_left (fun acc x -> get_next (acc+1) (String.make 1 x)) 0 p

let program = read_line () |> sol |> print_int
