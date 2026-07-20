type t = {elts : int array; mutable length : int}

let make n v = {elts=Array.make n v; length = 0}

let father i = if i>0 then
                    (i-1)/2
                else failwith "no father"

let left i = 2*i+1
let right i = 2*i +2
let nth t i = t.elts.(i)
let length t = t.length

let shift_up t i =
    if i=0 then i
    else 
        if t.elts.(i)>t.elts.(father i) then
            let tmp = t.elts.(father i) in
            t.elts.(father i) <- t.elts.(i);
            t.elts.(i) <- tmp ;
            father i
        else i 


let add e t = t.elts.(t.length) <- e ;
    let pos = ref t.length in
    let new_pos = ref (shift_up t !pos) in
    while !new_pos <> !pos && !pos <> 0 do
        pos := !new_pos;
        new_pos := shift_up t (!pos)
    done ;
    t.length <- t.length +1

let max_with_son h i =
    max (max (nth h i) (nth h (left i))) (nth h (right i))

let shift_down h i =
    if (left i) >= length h then
        i
    else if (right i) >= length h then
        if h.elts.(i) < h.elts.(left i) then
            let tmp = h.elts.(left i) in
            h.elts.(left i) <- h.elts.(i);
            h.elts.(i) <- tmp ;
            left i
        else i
    else 
        if h.elts.(i) < max_with_son h i then
            if h.elts.(left i) = max_with_son h i then
                let tmp = h.elts.(left i) in
                h.elts.(left i) <- h.elts.(i);
                h.elts.(i) <- tmp ;
                left i
            else 
                let tmp = h.elts.(right i) in
                h.elts.(right i) <- h.elts.(i);
                h.elts.(i) <- tmp ;
                right i
        else i 
        

let take h = let r = h.elts.(0) in
            h.length <- h.length -1;
            h.elts.(0) <- h.elts.(length h);
            let pos = ref 0 in
            let new_pos = ref (shift_down h !pos) in
            while !new_pos <> !pos do
                pos := !new_pos;
                new_pos := shift_down h (!pos)
            done ; r

let print_heap h = for i=0 to h.length -1 do
                        Printf.printf "%d\n" (take h)
                    done



let h = make 10 0 
let _ = add 5 h
let _ = add 8 h
let _ = add 4 h
let _ = add 9 h
let _ = print_heap h