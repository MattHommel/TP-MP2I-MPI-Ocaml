(* Boyer moore Horsepool *)

let last_occ m =
    let result = Array.make 256 (-1) in
    for i = 0 to (String.length m)-1  do
        result.(int_of_char m.[i]) <- i
    done; result

let bmh m t =
    let n = String.length m in
    let last = last_occ m in
    let i = ref 0 in
    let res = ref (-1) in
    while !i+n <= String.length t do
        let j = ref (n-1) in
        while !j>= 0 && m.[!j]=t.[(!i)+(!j)] do
            j:=!j -1
        done ;
        if !j < 0 then begin
            res:= !i;
            i:=String.length t end
        else begin
            let c = t.[(!i)+(!j)] in
            let o_c = last.(int_of_char c) in
            let s = !j - o_c in
            if s <= 0 then 
                i:=!i +1
            else 
                i:=!i+s  end
    done; !res

(* Rabin Karp *)

let rec pow a n =
  if n = 0 then 1
  else a * pow a (n - 1)

let h m =
  let e = ref 0 in
  let n = String.length m in
  for i = 0 to n - 1 do
    e := !e + (int_of_char m.[i]) * (pow 255 (n - i - 1))
  done;
  !e

let rabin_karp m t p =
  let n = String.length m in
  let lt = String.length t in
  if n > lt then -1
  else begin
    let e = (h m) mod p in
    let current = ref (String.sub t 0 n) in
    let ec = ref ((h !current) mod p) in
    let i = ref 0 in
    let res = ref (-1) in
    let pow255 = pow 255 (n - 1) in

    while !res = -1 && !i + n <= lt do
      if !ec = e && !current = m then
        res := !i
      else begin
        if !i + n < lt then begin
          ec :=
            (((!ec - (int_of_char t.[!i]) * pow255) * 255
              + int_of_char t.[!i + n]) mod p + p) mod p;
          incr i;
          current := String.sub t !i n
        end
        else
          i := lt
      end
    done;
    !res
  end

            

let _ = print_int (rabin_karp  "aaabcc" "aaaaaabccc" 49999)



















