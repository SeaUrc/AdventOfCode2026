let contents = In_channel.with_open_text "input.txt" In_channel.input_lines

module IntMap = Map.Make(Int)

type graph = int list IntMap.t

let g = IntMap.empty


let add_neighbor u v =
  IntMap.update u (function 
    | None -> Some[v]
    | Some neighbors -> Some (v :: neighbors)
  )
let add_edge g u v =
  g |> add_neighbor u v |> add_neighbor v u


let parse_line line = 
  match String.split_on_char '-' line with
    | [src; dsts] -> 
      let src = int_of_string src in
      let dsts = String.split_on_char ',' dsts |> List.map int_of_string in
      (src, dsts)
    | _ -> failwith "Invlaid line"
  
let parse_graph input = 
  input 
  |> List.map parse_line
  |> List.fold_left (fun g (src, dsts) -> 
      List.fold_left (fun g dst -> add_edge g src dst) g dsts
    ) IntMap.empty


let g = parse_graph contents
let corners =  IntMap.filter (fun k v -> List.length v = 2) g |> IntMap.bindings |> List.map fst


let bfs g start =
  let q = Queue.create () in 
    Queue.add start q;

  let rec loop distances = 
    if Queue.is_empty q then distances
    else
      let u = Queue.take q in
      let d = IntMap.find u distances in
      let distances = 
        IntMap.find u g
        |> List.fold_left (fun acc v ->
            if IntMap.mem v acc then acc
            else (
              Queue.add v q;
              IntMap.add v (d+1) acc
            )
          ) distances
      in 
      loop distances
          
    in loop (IntMap.singleton start 0)


let find_center g =
  let distance = g |> IntMap.filter (fun _ ns -> List.length ns = 2)
  |> IntMap.bindings |> List.map (fun (corner, _) -> bfs g corner)
in 
  g |> IntMap.filter (fun v _ -> match List.map (IntMap.find v) distance with
    | d :: ds -> List.for_all ((=) d) ds
    | [] -> false
  )
  |> IntMap.choose |> fst


(* let ans = find_center g
let () = Printf.printf "%d\n" ans *)

let find_coordinates g target =
  let da = bfs g 455 in
  let db = bfs g 380 in
  let s = IntMap.find 380 da in

  let position v =
    let a = IntMap.find v da in
    let b = IntMap.find v db in
    let x = (a - b + s) / 2 in
    (x, a - x)
  in

  let x1, y1 = position 1 in
  let x, y = position target in
  (x - x1 + 47, y - y1 + 30)

let ans = find_coordinates g 2026 
let () = let (x, y) = ans in
Printf.printf "%d, %d\n" x y
