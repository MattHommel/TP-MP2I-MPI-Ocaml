type graphe = int list array

let g_ex = [|[1;2];
             [2;3;4];
             [];
             [0;5];
             [1;2];
             [10];
             [1;9];
             [8];
             [6];
             [7;10];
             [11];
             [5];
           |]

let transposer (g:graphe) =
  let n = Array.length g in
  let res = Array.make n [] in
  for i=0 to n-1 do 
    List.iter (fun x -> res.(x)<-i::res.(x)) g.(i)
  done ;
  res
  
let _ = transposer g_ex 

let ordre_fin_traitement (g:graphe) = 
  let n = Array.length g in
  let vus = Array.make n false in 
  let res = ref [] in
  let rec parc_voisins s =
    if not vus.(s) then (
      vus.(s) <- true; 
      List.iter (fun x -> parc_voisins x) g.(s);
      res := s::(!res)
    )
  in 
  for i=1 to n-1 do 
    parc_voisins i 
  done ;
  !res
    
let _ = ordre_fin_traitement g_ex
    
let arbres (g:graphe) (l:int list) = 
  let n = Array.length g in
  let vus = Array.make n false in 
  let res = Array.make n 0 in
  let rec parc_voisins s r =
    if not vus.(s) then (
      vus.(s) <- true; 
      List.iter (fun x -> parc_voisins x r) g.(s);
      res.(s) <- r
    )
  in 
  for i=0 to n-1 do 
    parc_voisins i i
  done ;
  res
  
let _ = arbres g_ex (ordre_fin_traitement (transposer (g_ex)))
    
let kosaraju (g:graphe) =
  arbres g (ordre_fin_traitement (transposer g)) 
  
  
   (* associe à un graphe le nombre de ses composantes fortement connexes et la taille de sa plus grande compo-
     sante fortement connexe *)

let caracteristiques_graphe_quotient (g:graphe) =
  let nb_c = ref 0 in 
  let t_max = ref 0 in
  let n = Array.length g in
  let c = Array.make n 0 in
  let k = kosaraju g in
  for i =0 to n-1 do
    c.(k.(i))<-c.(k.(i))+1
  done;
  for i =0 to n-1 do
    if c.(i)<>0 then(
      nb_c := 1+(!nb_c);
      if c.(i)>(!t_max) then 
        t_max := c.(i)
    )
  done;
  (!nb_c,!t_max)
  
let _ =  caracteristiques_graphe_quotient g_ex
  
  
  
