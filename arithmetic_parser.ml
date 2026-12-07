type token = CONST of int | EOF | LPAR | RPAR | PLUS | TIMES | DIV | MINUS

type operation = Plus | Minus | Times | Div

type ae = Const of int | Bin of operation*ae*ae | Neg of ae

let get_number s i =
  let rec sum j n = 
    if j < String.length s && (int_of_char s.[j]) < 58 && (int_of_char s.[j]) > 47 then
      sum (j + 1) (n * 10 + ((int_of_char s.[j]) - 48))
    else
      n, (j - 1)
  in
  let (n, j) = sum (i + 1) (int_of_char s.[i] - 48) in
  (CONST n, j)

let _ = get_number "48+67=58" 0

exception Lexical_error

let rec first_token s i =
  match s.[i] with
  |c when (int_of_char c)<58 && (int_of_char c)>47 -> get_number s i
  |'(' -> (LPAR,i)
  |')' -> (RPAR,i)
  |'+' -> (PLUS,i)
  |'*' -> (TIMES,i)
  |'-' -> (MINUS,i)
  |'/' -> (DIV, i)
  |' ' -> first_token s (i)
  |_ -> raise Lexical_error


let rec lexer s =
  let i = ref 0 in
  let l = ref [] in
  while !i<(String.length s) do
    let (token,j)=first_token s !i in
    l:=token::!l;
    i:=j+1
  done;
  List.rev (EOF::!l)


let _ = lexer "67+(58-4)" 

exception Syntax_error

let rec parser_E tl =
  match tl with
  |(CONST n)::t-> ((Const n),t)
  |MINUS::t -> let (a,r) = parser_E t in ((Neg a), r)
  |LPAR::t -> let (a,r)= parser_B t in if List.hd r <> RPAR then raise Syntax_error else (a,List.tl r)
  |_ -> raise Syntax_error
                                                                                         
and parser_B tl =
  let (a1,r1) = parser_E tl in
  let (o,r2) = parser_O r1 in
  let (a3,r3)= parser_E r2 in
  (Bin(o,a1,a3),r3)
and parser_O tl =
  match tl with
  |PLUS::t -> (Plus,t)
  |MINUS::t -> (Minus,t)
  |TIMES::t -> (Times,t)
  |DIV::t -> (Div,t)
  |_ -> raise Syntax_error 
          
let parser tl =
  let (e,r) = parser_E tl in
  match r with
  |[EOF] -> e
  |_ -> raise Syntax_error

let rec evaluate s = 
  let ae = parser (lexer s) in
  let rec eval e =
    match e with
    | Const n -> n
    | Bin(o,e1,e2) -> begin match o with 
        | Plus -> (eval e1) + (eval e2)
        | Minus -> (eval e1) - (eval e2)
        | Times -> (eval e1) * (eval e2)
        | Div -> (eval e1) / (eval e2) end
    | Neg e -> -(eval e) in
  eval ae
let _ = lexer "(67+(69-2))"
    
let _ = evaluate "(67+(69/2))"
