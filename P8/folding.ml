let i_prod l =
  List.fold_left ( * ) 1 l

let f_prod l =
  List.fold_left ( *. ) 1.0 l

let lmin l =
  match l with
  | [] -> raise (Failure "lmin")  
  | h::t -> List.fold_left min h t

let min_max l = 
  let update (min_v, max_v) x = (min min_v x, max max_v x) in
  match l with
  | [] -> raise (Failure "min_max")  
  | h::t -> List.fold_left update (h, h) t
  
let rev l =
  List.fold_left (fun acc x -> x :: acc) [] l

let rev_append l1 l2 =
  List.fold_left (fun acc x -> x :: acc) l2 l1

let rev_map f l =
  List.fold_left (fun acc x -> (f x) :: acc) [] l

let concat sl =
  List.fold_left (^) "" sl
