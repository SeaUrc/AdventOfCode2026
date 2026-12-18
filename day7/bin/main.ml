(* let contents = In_channel.with_open_text "input.txt" In_channel.input_lines

type location =
  | Point of int * int
  | Delta of int * int * string
  | Between of string * string


let parsepair pair =
  match String.split_on_char ',' pair with
  | [x; y] -> (int_of_string x, int_of_string y)
  | _ -> failwith "Invalid coordinate"

let parseline line =
  match String.split_on_char ' ' line with
  | [id; "is"; "at"; pair] ->
      let x, y = parsepair pair in
      (id, Point (x, y))

  | [id; "is"; "between"; a; "and"; b] ->
      (id, Between (a, b))

  | [id; "is"; pair; "from"; src] ->
      let dx, dy = parsepair pair in
      (id, Delta (dx, dy, src))

  | _ -> failwith "Invalid line"

module StringMap = Map.Make(String)

let lol = List.map parseline contents

let m = StringMap.empty
let m = List.fold_left (fun acc (id, loc) -> StringMap.add id loc acc) m lol


let locs = ref StringMap.empty
let rec resolve id loc = 
  match StringMap.find_opt id !locs with
  | Some ans -> ans
  | None -> 
  let ans = match loc with
    | Point(x, y) -> (x, y)
    | Delta(dx, dy, other) -> 
      let (x, y) = resolve other (StringMap.find other m) in (dx + x, dy + y)
    | Between(o1, o2) -> 
      let (x1, y1) = resolve o1 (StringMap.find o1 m) in
      let (x2, y2) = resolve o2 (StringMap.find o2 m) in
      ((x1+x2)/2, (y1+y2)/2)
    in
  locs := StringMap.add id ans !locs; ans

let _ = List.map (fun (id, loc) -> resolve id loc) lol
let () = let (ansx, ansy) = (StringMap.find "X" !locs) in Printf.printf "%d, %d\n" ansx ansy *)


let contents = In_channel.with_open_text "input.txt" In_channel.input_lines

type location =
  | Point of int * int
  | Delta of int * int * string
  | Between of string * string


let parsepair pair =
  match String.split_on_char ',' pair with
  | [x; y] -> (int_of_string x, int_of_string y)
  | _ -> failwith "Invalid coordinate"

let parseline line =
  match String.split_on_char ' ' line with
  | [id; "is"; "at"; pair] ->
      let x, y = parsepair pair in
      (id, Point (x, y))

  | [id; "is"; "between"; a; "and"; b] ->
      (id, Between (a, b))

  | [id; "is"; pair; "from"; src] ->
      let dx, dy = parsepair pair in
      (id, Delta (dx, dy, src))

  | _ -> failwith "Invalid line"


module StringMap = Map.Make(String)

let instructions = List.map parseline contents

let () = Printf.printf "holy aids\n"

open Z3

let solve axis target =
  let ctx = mk_context [] in
  let solver = Solver.mk_solver ctx None in

  let var = Arithmetic.Real.mk_const_s ctx in
  let num = Arithmetic.Real.mk_numeral_i ctx in
  let add a b = Arithmetic.mk_add ctx [a; b] in
  let mul a b = Arithmetic.mk_mul ctx [a; b] in
  let eq = Boolean.mk_eq ctx in

  let constraint_of (id, loc) =
    match loc with
    | Point (x, y) ->
        eq (var id) (num (axis (x, y)))

    | Delta (dx, dy, other) ->
        eq (var id)
           (add (var other) (num (axis (dx, dy))))

    | Between (a, b) ->
        eq (mul (num 2) (var id))
           (add (var a) (var b))
  in

  Solver.add solver (List.map constraint_of instructions);

  match Solver.check solver [] with
  | Solver.SATISFIABLE ->
      let model = Option.get (Solver.get_model solver) in
      Model.eval model (var target) true
      |> Option.get
      |> Arithmetic.Real.get_ratio
      |> Q.to_int
  | _ -> failwith "No solution found"

let () =
  Printf.printf "%d,%d\n" (solve fst "X") (solve snd "X")