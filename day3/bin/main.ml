let contents = In_channel.with_open_text "input.txt" In_channel.input_lines

let grid = contents |> List.map (fun line -> Array.init (String.length line) (String.get line)) |> Array.of_list


let sum = ref 0

let iswithinbounds (x, y) arr = not (x < 0 || x >= Array.length arr || y < 0 || y >= Array.length arr.(0))
let isPound (x, y) arr = arr.(x).(y) = '#'

(* 1 0, 1 1, 2 1, 1 2ddd *)
let () =
for i = 0 to Array.length grid - 1 do
  for j = 0 to Array.length grid-1 do
    for k = 1 to Array.length grid -1 do
      for l = 0 to Array.length grid.(k) - 1 do

        (* k, l; -l, k; -k, -l; l, -k  *)
        let p1 = (i, j) in
        let p2 = (i + k,  j + l) in
        let p3 = (fst p2 - l, snd p2 + k) in
        let p4 = (fst p3 - k, snd p3 - l) in
        if iswithinbounds p1 grid  && 
          iswithinbounds p2 grid  && 
          iswithinbounds p3 grid  && 
          iswithinbounds p4 grid  && 
          isPound p1 grid &&
          isPound p2 grid &&
          isPound p3 grid &&
          isPound p4 grid 
          then incr sum
      done
    done
  done
done

let () = Printf.printf "%d\n" !sum