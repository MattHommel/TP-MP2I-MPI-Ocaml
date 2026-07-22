(* Parcours en prof itératif *)
let parcours_prof g s0 =
    let n = Array.length g in
    let vus = Array.make n false in
    let s = Stack.create () in
    Stack.push s0 s ;
    while not (Stack.is_empty s) do
        let u = Stack.pop s in
        if not vus.(u) then begin
            vus.(u) <- true ;
            for k =0 to n-1 do
                if g.(u).(k)<>0 then
                    Stack.push k s 
            done end
    done  

(* Parcours en largeur itératif *)
let parcours_larg g s0 =
    let n = Array.length g in
    let vus = Array.make n false in
    let q = Queue.create () in
    Queue.push s0 q ;
    while not (Queue.is_empty q) do
        let u = Queue.pop q in
        if not vus.(u) then begin
            vus.(u) <- true ;
            for k =0 to n-1 do
                if g.(u).(k)<>0 then
                    Queue.push k q 
            done end
    done  

(* Parcours en profondeur récursif avec date pre et post *) 

let rec visit_neighbors g u vus pre post n i =
    vus.(u) <- true;
    pre.(u) <- !i;
    i:=!i +1;
    for k = 0 to n-1 do             
        if g.(u).(k) <> 0 && (not vus.(k)) then
            visit_neighbors g k vus pre post n i ;
    done; post.(u) <- !i ; Printf.printf "sommet : %d ; de date post : %d \n" u !i; i:=!i +1

let parc_prof_rec g s =
    let n = Array.length g in
    let vus = Array.make n false in
    let pre = Array.make n 0 in 
    let post = Array.make n 0 in
    let i = ref 0 in
    visit_neighbors g s vus pre post n i;
    post 

(* un trie des dates post d'un parcours en prof donne un tri topo *)


