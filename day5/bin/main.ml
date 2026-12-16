(* [*7] [*5] [bksp] [1->9] [0->2] [9] [7] [oct] [/2] *)
(*
type op = Append of int
        | Mult of int
        | Div of int
        | Replace of int * int
        | Oct
        | Bksp

let avalOps = [Mult 5; Mult 7; Bksp; Replace (1, 9); Replace (0, 2); Append 9; Append 7; Oct; Div 2]

let apply op z = match op with
  | Append x -> z*10+x
  | Mult x -> x*z
  | Div x -> z/x
  | Replace (x, y) -> let rec replace x y z = 
                          if z < 10 then 
                            if z=x then y else z
                          else
                            let d = z mod 10 in 10*replace x y (z/10) + (if d=x then y else d)
                      in
                        replace x y z
  | Oct -> let rec oct z = if z < 8 then z else (let d = z mod 8 in 10 * oct (z/8) + d)
                    in oct z
  | Bksp -> z/10

module IntSet = Set.Make(Int)

let s = ref IntSet.empty
let () = s := IntSet.add 0 !s

let () = for i = 1 to 3 do
  let sp = ref IntSet.empty in 
  IntSet.iter (fun x -> List.iter (fun op -> let xp = apply op x in sp := IntSet.add xp !sp) avalOps) !s; 
  s := IntSet.union !s !sp
done

let sum = IntSet.fold (fun x acc -> x + acc) !s 0
let () = Printf.printf "%d\n" sum *)


(* [*7] [*5] [bksp] [1->9] [0->2] [9] [7] [oct] [/2] *)

type op = Append of int
        | Mult of int
        | Div of int
        | Replace of int * int
        | Oct
        | Bksp

let avalOps = [Mult 5; Mult 7; Bksp; Replace (1, 9); Replace (0, 2); Append 9; Append 7; Oct; Div 2]

let checky orig blahhh = if blahhh > 9999 then orig else blahhh

let apply op z = match op with
  | Append x -> checky z (z*10+x)
  | Mult x -> checky z (x*z)
  | Div x -> z/x
  | Replace (x, y) -> let rec replace x y z = 
                          if z < 10 then 
                            if z=x then y else z
                          else
                            let d = z mod 10 in 10*replace x y (z/10) + (if d=x then y else d)
                      in
                        checky z (replace x y z)
  | Oct -> let rec oct z = if z < 8 then z else (let d = z mod 8 in 10 * oct (z/8) + d)
                    in checky z (oct z)
  | Bksp -> z/10

module IntSet = Set.Make(Int)

let s = ref IntSet.empty
let () = s := IntSet.add 0 !s
let cont = ref true

let () = while !cont do
  let sp = ref IntSet.empty in 
  IntSet.iter (fun x -> List.iter (fun op -> let xp = apply op x in sp := IntSet.add xp !sp) avalOps) !s; 
  if IntSet.equal !s !sp then cont := false;
  s := IntSet.union !s !sp
done

let sum = IntSet.fold (fun x acc -> x + acc) !s 0
let () = Printf.printf "%d\n" sum
