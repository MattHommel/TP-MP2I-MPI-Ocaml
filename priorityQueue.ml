type 'a t = (int * 'a) Heap.t

let make n v = Heap.make n v 

let length t = Heap.length t 

let add e p t = Heap.add (p,e) t
exception Empty 
let take_full t = try Heap.take t with Heap.Empty -> raise Empty

let take t = try let (p,e)= Heap.take t in e 
            with Heap.Empty -> raise Empty

let peek t = try Heap.peek t with Heap.Empty -> Empty
