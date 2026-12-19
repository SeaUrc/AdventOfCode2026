(* let seed = "kpscdgjf"
let passStart = 1449
let passLength = 16

let revString s =
  let len = String.length s in
  String.init len (fun i -> s.[len - 1 - i])

let rec bruh str i = 
  if String.length str > passStart + passLength then str
  else
    let suff = String.sub str (i-1) i 
  in 
    bruh (str ^ (revString suff)) (i+1)


let totAns = bruh seed 1
(* let () = Printf.printf "%s\n" totAns *)
let ans = String.sub totAns (passStart-1) passLength
let () = Printf.printf "%s\n" ans *)



let seed = "kpscdgjf"
let passStart = 100000000001449
let passLength = 16

let len n =
  String.length seed + n * (n + 1) / 2

let findStep pos =
  let rec upper hi =
    if len hi > pos then hi
    else upper (hi * 2)
  in
  let rec search lo hi =
    if lo = hi then lo
    else
      let mid = lo + (hi - lo) / 2 in
      if len mid > pos then search lo mid
      else search (mid + 1) hi
  in
  search 1 (upper 1)

let rec charAt pos =
  if pos < String.length seed then seed.[pos]
  else
    let n = findStep pos in
    let offset = pos - len (n - 1) in
    charAt (2 * n - 2 - offset)

let ans =
  String.init passLength (fun i ->
    charAt (passStart - 1 + i))

let () = Printf.printf "%s\n" ans
