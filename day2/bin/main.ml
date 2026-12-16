let text = In_channel.with_open_text "input.txt" In_channel.input_all

let rank = function
  | 'r' -> 0
  | 'v' -> 1
  | 'b' -> 2 
  | 'g' -> 3 
  | 'y' -> 4
  | 'o' -> 5
  | _ -> invalid_arg "unknown char"

let sorted = text 
  |> String.to_seq
  |> List.of_seq
  |> List.stable_sort (fun a b -> Int.compare (rank a) (rank b))
  |> List.to_seq
  |> String.of_seq

let char_to_int = function
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3 
  | 'b' -> 4 
  | 'v' -> 5
  | _ -> invalid_arg "unknown char"

let (sum, p) = String.fold_left (fun (acc, prev) c -> ( acc + 1 + ((char_to_int c - (prev+1) + 6) mod 6), char_to_int c)) (0, 0) sorted
let () = Printf.printf "%d" sum