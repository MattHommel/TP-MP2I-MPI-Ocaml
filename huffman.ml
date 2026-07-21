type tree = Char of int | Node of tree* tree


let build_tree occ = 
    let h = PriorityQueue.make 256 (0,Char(0)) in
    for i=0 to 255 do
        if occ.(i) <>0 then
            PriorityQueue.add (Char(i)) (occ.(i)) h
    done;
    while PriorityQueue.length h >1 do
        let (p1,t1) = PriorityQueue.take_full h in 
        let (p2,t2) = PriorityQueue.take_full h in
        PriorityQueue.add (Node(t1,t2)) (p1+p2) h 
    done; (PriorityQueue.take h)

let codes t =
    let code = Array.make 256 [] in
    let rec parcours tree l =
        match tree with 
        | Char(i) -> code.(i)<-List.rev l
        | Node(t1,t2) -> parcours t1 (false::l) ; parcours t2 (true::l)
    in parcours t [] ; code


     