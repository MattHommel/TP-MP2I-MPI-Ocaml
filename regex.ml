(* Type pour les expressions rationnelles *)
type regex =
  | Vide
  | Epsilon
  | Lettre of char
  | Somme of regex * regex
  | Produit of regex * regex
  | Etoile of regex

(* renvoie true ssi le langage dénoté par e est vide *)
let rec est_vide (e:regex) =
  match e with 
  | Vide -> true 
  | Epsilon -> false
  | Lettre a -> false
  | Somme (e1,e2) -> (est_vide e1)&&(est_vide e2)
  | Produit (e1,e2) -> (est_vide e1)||(est_vide e2)
  | Etoile e1 -> false
    
(* renvoie Some m avec m un mot du langage dénoté par e et None s'il n'en existe pas *)
let rec donner_mot e = 
  match e with 
  | Vide -> None 
  | Epsilon -> Some " "
  | Lettre a ->Some ( String.make 1 a)
  | Somme (e1,e2) when (est_vide e1)&&(est_vide e2) -> None
  | Somme (e1,e2) when (est_vide e1) -> donner_mot e2
  | Somme (e1,e2) -> donner_mot e1
  | Produit (e1,e2) when (est_vide e1)||(est_vide e2) -> None
  | Produit (e1,e2) -> (match (donner_mot e1),(donner_mot e2) with 
      |Some m, Some n -> Some (m^n)
      | _ -> Some " " ) 
  | Etoile e1 -> Some " "
  
exception Est_vide
  
(* comme donner mot mais lève une exception s'il existe pas de mot *)  
let rec donner_mot_exn e = 
  match donner_mot e with 
  | None -> raise Est_vide
  | Some m -> m
  
type taille = Non_borne | Aucun_mot | Entier of int
  
(* renvoie la longueur maximal d'un mot dans le langage dénoté par e *)
let rec longueur_max e=
  let sum_len t1 t2 = 
    match t1,t2 with
    | Non_borne,_ -> Non_borne
    | _, Non_borne -> Non_borne 
    | Aucun_mot,t -> t
    | t,Aucun_mot -> t
    | Entier a, Entier b -> Entier (max a b) in 
  let prod_len t1 t2 =
    match t1,t2 with
    | Aucun_mot,_ -> Aucun_mot 
    | _, Aucun_mot -> Aucun_mot
    | Non_borne,_ -> Non_borne
    | _, Non_borne -> Non_borne
    | Entier a, Entier b -> Entier (a+b) in
  match e with 
  | Vide -> Aucun_mot 
  | Epsilon -> Entier 0
  | Lettre a -> Entier 1
  | Somme (e1,e2) -> sum_len (longueur_max e1) (longueur_max e2)
  | Produit (e1,e2) -> prod_len (longueur_max e1) (longueur_max e2)
  | Etoile e1 when (longueur_max e = Entier 0)||(longueur_max e = Aucun_mot)-> Entier 0
  | _ -> Non_borne
  
(* calcul l'union de deux listes d'élements comparables triées dans l'ordre croissant *)
let rec union l1 l2 =
  match l1,l2 with
  |[],l2 -> l2
  |l1,[] -> l1
  |h1::t1,h2::t2 when h1>h2->h1::(union t1 l2)
  |h1::t1,h2::t2 when h1<h2-> h2::(union l1 t2)
  |h1::t1,h2::t2 -> h1::(union t1 t2) 
                                      
(* renvoie true ssi le langage dénoté par e contient epsilon *)     
let rec contient_epsilon e =
  match e with 
  | Vide -> false  
  | Epsilon -> true
  | Lettre a -> false
  | Somme (e1,e2) -> (contient_epsilon e1)||(contient_epsilon e2)
  | Produit (e1,e2) -> (contient_epsilon e1)&&(contient_epsilon e2)
  | Etoile e1 -> true


(* calcul l'ensemble des premières lettres du langage dénoté par e*)    
let rec calcul_P e = 
  match e with 
  | Vide -> []  
  | Epsilon -> []
  | Lettre a -> [a]
  | Somme (e1,e2) -> union (calcul_P e1) (calcul_P e2)
  | Produit (e1,e2) when contient_epsilon e1 -> union (calcul_P e1) (calcul_P e2)
  | Produit (e1,e2) -> calcul_P e1
  | Etoile e1 -> calcul_P e1
               
(* calcul l'ensemble des dernières lettres du langage dénoté par e*)    
let rec calcul_D e = 
  match e with 
  | Vide -> []  
  | Epsilon -> []
  | Lettre a -> [a]
  | Somme (e1,e2) -> union (calcul_D e1) (calcul_D e2)
  | Produit (e1,e2) when contient_epsilon e2 -> union (calcul_D e1) (calcul_D e2)
  | Produit (e1,e2) -> calcul_D e2
  | Etoile e1 -> calcul_D e1
                   
(* réalise le produit cartésien de 2 listes de caractères ( contenant des mots de tailles 2 )*)
let rec prod_list (l1:char list) (l2:char list) = 
  let l = ref [] in 
  List.iter (fun x -> 
      List.iter (fun y -> 
          l := ((String.make 1 x)^(String.make 1 y))::!l)
        l2) 
    l1 ;
  !l

(* renvoie une liste des facteurs de taille 2 present dans le langage dénoté par e *)
let rec calcul_F e = 
  match e with 
  | Vide -> []  
  | Epsilon -> []
  | Lettre a -> []
  | Somme (e1,e2) -> union (calcul_F e1) (calcul_F e2)
  | Produit (e1,e2) -> union (union (calcul_F e1) (calcul_F e2)) (prod_list (calcul_D e1) (calcul_P e2))
  | Etoile e1 -> union (calcul_F e1) (prod_list (calcul_D e1) (calcul_P e1))
  
(* renvoie une er dénotant l'ensemble des mots sur un alphabet l en entrée *)
let sigma_star l =
  let rec sigma l1 =
    match l1 with 
    |h::t -> Somme(Lettre h, sigma t)
    |[] -> Vide 
  in Etoile (sigma l)
  
(* renvoie une er dénotant l'ensemble des mots sur l'alphabet des premières lettres *)
let expression_P e =
  sigma_star (calcul_P e)
    
(* renvoie une er dénotant l'ensemble des mots sur l'alphabet des dernières lettres *)
let expression_D e =
  sigma_star (calcul_D e) 
    
(* calcul N(L) à partir de e qui dénote L et s l'alphabet *)
let expression_N (e:regex) (s:char list) =
  let s2 = prod_list s s in 
  let f = calcul_F e in
  let result = ref [] in
  List.iter (fun x -> if List.mem x f then () else result := x::!result) s2;
  !result 
  
      
