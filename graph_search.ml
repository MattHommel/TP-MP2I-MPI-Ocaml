let parcours_largeur g s =
    let n = Array.length g in
    let vus = Array.make n false in
    let q = Queue.create () in
    let pred = Array.make n (-1) in
    let dist = Array.make n (-1) in
    pred.(s) <- s;
    Queue.add s q;
    while (not (Queue.is_empty q)) do
        let v = Queue.pop q in
        if (not (vus.(v))) then begin
            vus.(v) <- true;
            dist.(v) <- (dist.(pred.(v)) +1);
            List.iter (fun x ->
            Queue.add x q;
            pred.(x) <- v
            ) g.(v) end
    done;(dist,pred)


let pcc g s x =
    let (dist,pred) = parcours_largeur g s in
    if dist.(x) <> (-1) then begin 
        let current = ref x in
        let path =ref [x] in
        while !current <> s do
            current := pred.(!current);
            path := !current::(!path)
        done ;
        !path end
    else 
        failwith "non accesible"

type couleur = Blanc | Gris | Noir

let parcours_prof g vertices =
    let n = List.length vertices in
    let vus = Array.make n Blanc in
    let b = ref false in
    let l = ref [] in
    let l_temp = ref [] in
    let p = ref [] in
    let rec parc u =
        if vus.(u)=Blanc then begin
            vus.(u) <- Gris;
            List.iter (fun v -> if vus.(v)=Blanc then parc v 
                            else if vus.(v)=Gris then b:=true) g.(u);
            vus.(u) <- Noir;l_temp := u::(!l_temp);p:=u::(!p) end 
    in 
    List.iter (fun x -> parc x;l:=!l_temp::(!l); l_temp:=[]) vertices;
    (!b,!l,!p)


let tri_topologique g =
    let (b,_,p)=parcours_prof g (Array.init (Array.length g) (fun x -> x)) in
    if b then 
        failwith " cycle "
    else 
        p 

let composantes_connexes g =
    let (_,l__) = parcours_prof g (Array.init (Array.length g) (fun x -> x)) in
    l 



