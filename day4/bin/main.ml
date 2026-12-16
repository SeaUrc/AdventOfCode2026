let contents = In_channel.with_open_text "input.txt" In_channel.input_lines


let canRepeat pref barcode = 
    let b = Bytes.of_string pref in
    let works = ref true in
    String.iteri (fun i c -> 
        let j = i mod Bytes.length b in
        if c <> '?' then
            if Bytes.get b j = '?' then Bytes.set b j c
        else 
            if Bytes.get b j <> c then works := false
(* 
        if Bytes.get b j = '?' then 
            (if c<>'?' then Bytes.set b j c else ()) 
        else if Bytes.get b j = c then () else works := false *)
    ) barcode ; !works

let getmin barcode = 
    let rec aux i = 
        if i > String.length barcode then String.length barcode
        else
            let currWorks = canRepeat (String.sub barcode 0 i) barcode in 
            if currWorks then i else aux (i+1)
        in
    aux 1

(* let ans = List.fold_left (fun sum barcode -> sum + getmin barcode) 0 contents *)

let longbarcode = String.concat "" contents
let ans = getmin longbarcode
let () = Printf.printf "%d\n" ans