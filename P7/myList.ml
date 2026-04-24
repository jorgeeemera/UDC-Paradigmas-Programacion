(* EJ 1 *)
let rec mcd a b =
  if b = 0 then a else mcd b (a mod b)

let mcm x y =
  if x = 0 || y = 0 then 0
  else abs (x / (mcd x y)) * y 

let mcm' x y =
  if x <= 0 || y <= 0 then
    raise (Invalid_argument "mcm': argumento inválido o mcm excede max_int")
  else
    let mcd_val = mcd x y in
    let result = abs (x / mcd_val) * y in
    if result < 0 || result > max_int then
      raise (Invalid_argument "mcm': argumento inválido o mcm excede max_int")
    else result

(* EJ 2 *)
let rec rev = function
  | [] -> []
  | h::t -> (rev t) @ [h]

let rev' lst =
  let rec aux acc = function
    | [] -> acc
    | h::t -> aux (h::acc) t
  in aux [] lst

let rev_append l1 l2 =
  let rec aux acc = function
    | [] -> acc
    | h::t -> aux (h::acc) t
  in aux l2 l1

let hd = function
  | [] -> raise (Failure "hd")
  | h::_ -> h

let tl = function
  | [] -> raise (Failure "tl")
  | _::t -> t

let rec last = function
  | [] -> raise (Failure "last")
  | [x] -> x
  | _::t -> last t

let compare_lengths l1 l2 =
  let rec aux l1 l2 =
    match (l1, l2) with
    | ([], []) -> 0
    | ([], _) -> -1
    | (_, []) -> 1
    | (_::t1, _::t2) -> aux t1 t2
  in aux l1 l2

let init n f =
  if n < 0 then raise (Invalid_argument "init")
  else
    let rec aux i acc =
      if i < 0 then acc else aux (i - 1) (f i :: acc)
    in aux (n - 1) []

let rec nth lst n =
  if n < 0 then raise (Invalid_argument "nth")
  else match lst with
    | [] -> raise (Failure "nth")
    | h::t -> if n = 0 then h else nth t (n - 1)

let rev_map f lst =
  let rec aux acc = function
    | [] -> acc
    | h::t -> aux (f h :: acc) t
  in aux [] lst

let rec map2 f l1 l2 =
  match (l1, l2) with
  | ([], []) -> []
  | (h1::t1, h2::t2) -> f h1 h2 :: map2 f t1 t2
  | _ -> raise (Invalid_argument "map2")

let rec combine l1 l2 =
  match (l1, l2) with
  | ([], []) -> []
  | (h1::t1, h2::t2) -> (h1, h2) :: combine t1 t2
  | _ -> raise (Invalid_argument "combine")

let rec split = function
  | [] -> ([], [])
  | (x, y)::t ->
    let (xs, ys) = split t in
    (x::xs, y::ys)

let partition pred lst =
  let rec aux (true_acc, false_acc) = function
    | [] -> (rev true_acc, rev false_acc)
    | h::t -> if pred h then aux (h::true_acc, false_acc) t
              else aux (true_acc, h::false_acc) t
  in aux ([], []) lst

let partition' pred lst =
  let rec aux true_acc false_acc = function
    | [] -> (rev true_acc, rev false_acc)
    | h::t -> if pred h then aux (h::true_acc) false_acc t
              else aux true_acc (h::false_acc) t
  in aux [] [] lst

let rec length = function
  | [] -> 0
  | _::t -> 1 + length t

let length' lst =
  let rec aux acc = function
    | [] -> acc
    | _::t -> aux (acc + 1) t
  in aux 0 lst

let rec append l1 l2 = match l1 with
  | [] -> l2
  | h::t -> h :: append t l2

let map f lst =
  let rec aux acc = function
    | [] -> rev acc
    | h::t -> aux (f h :: acc) t
  in aux [] lst

let rec filter pred = function
  | [] -> []
  | h::t -> if pred h then h :: filter pred t else filter pred t

let filter' pred lst =
  let rec aux acc = function
    | [] -> rev acc
    | h::t -> aux (if pred h then h::acc else acc) t
  in aux [] lst

let rec fold_left f acc = function
  | [] -> acc
  | h::t -> fold_left f (f acc h) t

let fold_right f lst acc =
  let rec aux acc = function
    | [] -> acc
    | h::t -> aux (f h acc) t
  in aux acc (rev lst)

let rec exists pred = function
  | [] -> false
  | h::t -> pred h || exists pred t

let for_all pred lst =
  let rec aux = function
    | [] -> true
    | h::t -> if not (pred h) then false else aux t
  in aux lst

let rec find pred = function
  | [] -> raise Not_found
  | h::t -> if pred h then h else find pred t

let mem x lst =
  let rec aux = function
    | [] -> false
    | h::t -> h = x || aux t
  in aux lst

let rec concat = function
  | [] -> []
  | h::t -> append h (concat t)

let flatten = concat
