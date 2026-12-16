let contents = In_channel.with_open_text "input.txt" In_channel.input_lines
let mapped = List.map (fun x -> (x, 1)) contents

module Counts = Map.Make (String)

let count_pairs pairs = List.fold_left (
    fun counts (key, v) -> Counts.update key (fun prev -> Some (v + Option.value prev ~default:0)) counts
) Counts.empty pairs

let result = Counts.bindings (count_pairs mapped) |> List.sort (fun (a, b) (c, d) -> Int.compare b d)
let topthree = List.take 3 result

let () = List.iter (fun (key, _) -> Printf.printf "%s \n" key) topthree