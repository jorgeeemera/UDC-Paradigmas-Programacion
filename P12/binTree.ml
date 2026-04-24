type 'a bintree = Empty | BT of 'a bintree * 'a * 'a bintree
type 'a t = 'a bintree

let empty = Empty

let is_empty = function
  | Empty -> true
  | _ -> false

let leaftree x = BT (Empty, x, Empty)

let root = function
  | Empty -> failwith "root"
  | BT (_, x, _) -> x

let left_b = function
  | Empty -> failwith "left_b"
  | BT (l, _, _) -> l

let right_b = function
  | Empty -> failwith "right_b"
  | BT (_, _, r) -> r

let root_replacement t x = match t with
  | Empty -> failwith "root_replacement"
  | BT (l, _, r) -> BT (l, x, r)

let left_replacement t l = match t with
  | Empty -> failwith "left_replacement"
  | BT (_, x, r) -> BT (l, x, r)

let right_replacement t r = match t with
  | Empty -> failwith "right_replacement"
  | BT (l, x, _) -> BT (l, x, r)

let rec size = function
  | Empty -> 0
  | BT (l, _, r) -> 1 + size l + size r

let rec height = function
  | Empty -> 0
  | BT (l, _, r) -> 1 + max (height l) (height r)

let rec preorder = function
  | Empty -> []
  | BT (l, x, r) -> x :: preorder l @ preorder r

let rec inorder = function
  | Empty -> []
  | BT (l, x, r) -> inorder l @ (x :: inorder r)

let rec postorder = function
  | Empty -> []
  | BT (l, x, r) -> postorder l @ postorder r @ [x]

let breadth t =
  let rec aux queue result =
    match queue with
    | [] -> List.rev result
    | Empty :: rest -> aux rest result
    | BT (l, x, r) :: rest -> 
        aux (rest @ [l; r]) (x :: result)
  in 
  aux [t] []

let rec leaves = function
  | Empty -> []
  | BT (Empty, x, Empty) -> [x]
  | BT (l, _, r) -> leaves l @ leaves r

let rec find_in_depth p = function
  | Empty -> raise Not_found
  | BT (l, x, r) -> 
      if p x then x
      else 
        try find_in_depth p l 
        with Not_found -> find_in_depth p r

let find_in_depth_opt p t =
  try Some (find_in_depth p t)
  with Not_found -> None

let rec exists p = function
  | Empty -> false
  | BT (l, x, r) -> p x || exists p l || exists p r

let rec for_all p = function
  | Empty -> true
  | BT (l, x, r) -> p x && for_all p l && for_all p r

let rec map f = function
  | Empty -> Empty
  | BT (l, x, r) -> BT (map f l, f x, map f r)

let rec mirror = function
  | Empty -> Empty
  | BT (l, x, r) -> BT (mirror r, x, mirror l)

let rec replace_when p t r =
  match t with
  | Empty -> Empty
  | BT (l, x, right) -> 
      if p x 
      then r 
      else BT (replace_when p l r, x, replace_when p right r)

let rec cut_above p = function
  | Empty -> Empty
  | BT (l, x, r) -> 
      if p x 
      then Empty 
      else BT (cut_above p l, x, cut_above p r)

let rec cut_below p = function
  | Empty -> Empty
  | BT (l, x, r) -> 
      if p x 
      then BT (Empty, x, Empty)
      else BT (cut_below p l, x, cut_below p r)