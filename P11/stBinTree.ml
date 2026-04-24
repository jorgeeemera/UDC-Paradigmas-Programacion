type 'a st_bintree = Leaf of 'a | SBT of 'a st_bintree * 'a * 'a st_bintree

type 'a t = 'a st_bintree

let leaftree x = Leaf x

let is_leaf = function
  | Leaf _ -> true
  | _ -> false

let comb x l r = SBT (l, x, r)

let root = function
  | Leaf x -> x
  | SBT (_, x, _) -> x

let left_b = function
  | Leaf _ -> failwith "left_b"
  | SBT (l, _, _) -> l

let right_b = function
  | Leaf _ -> failwith "right_b"
  | SBT (_, _, r) -> r

let root_replacement t x = match t with
  | Leaf _ -> Leaf x
  | SBT (l, _, r) -> SBT (l, x, r)

let left_replacement t l = match t with
  | Leaf _ -> failwith "left_replacement"
  | SBT (_, x, r) -> SBT (l, x, r)

let right_replacement t r = match t with
  | Leaf _ -> failwith "right_replacement"
  | SBT (l, x, _) -> SBT (l, x, r)

let rec size = function
  | Leaf _ -> 1
  | SBT (l, _, r) -> size l + 1 + size r

let rec height = function
  | Leaf _ -> 1
  | SBT (l, _, r) -> 1 + max (height l) (height r)

let rec preorder = function
  | Leaf x -> [x]
  | SBT (l, x, r) -> x :: (preorder l @ preorder r)

let rec inorder = function
  | Leaf x -> [x]
  | SBT (l, x, r) -> inorder l @ [x] @ inorder r

let rec postorder = function
  | Leaf x -> [x]
  | SBT (l, x, r) -> postorder l @ postorder r @ [x]

let breadth t =
  let rec aux queue result =
    match queue with
    | [] -> List.rev result
    | (Leaf x) :: rest -> 
        aux rest (x :: result)
    | (SBT (l, x, r)) :: rest -> 
        aux (rest @ [l; r]) (x :: result)
  in 
  aux [t] []

let rec leaves = function
  | Leaf x -> [x]
  | SBT (l, _, r) -> leaves l @ leaves r

let rec find_in_depth p = function
  | Leaf x -> if p x then x else raise Not_found
  | SBT (l, x, r) -> 
      if p x then x
      else 
        try find_in_depth p l 
        with Not_found -> find_in_depth p r

let find_in_depth_opt p t =
  try Some (find_in_depth p t)
  with Not_found -> None

let rec exists p = function
  | Leaf x -> p x
  | SBT (l, x, r) -> p x || exists p l || exists p r

let rec for_all p = function
  | Leaf x -> p x
  | SBT (l, x, r) -> p x && for_all p l && for_all p r

let rec map f = function
  | Leaf x -> Leaf (f x)
  | SBT (l, x, r) -> SBT (map f l, f x, map f r)

let rec mirror = function
  | Leaf x -> Leaf x
  | SBT (l, x, r) -> SBT (mirror r, x, mirror l)

let rec replace_when p t r =
  match t with
  | Leaf x -> if p x then r else t
  | SBT (l, x, right) -> 
      if p x then r 
      else SBT (replace_when p l r, x, replace_when p right r)

let rec cut_below p = function
  | Leaf x as t -> if p x then t else t
  | SBT (l, x, r) -> 
      if p x then Leaf x
      else SBT (cut_below p l, x, cut_below p r)

let rec to_bin = function
  | Leaf x -> BinTree.leaftree x
  | SBT (l, x, r) -> 
      let lt = to_bin l in
      let rt = to_bin r in
      BinTree.left_replacement 
        (BinTree.right_replacement (BinTree.leaftree x) rt)
        lt

let rec from_bin bt =
  if BinTree.is_empty bt then
    failwith "from_bin"
  else
    let left = BinTree.left_b bt in
    let right = BinTree.right_b bt in
    let x = BinTree.root bt in
    if BinTree.is_empty left && BinTree.is_empty right then
      Leaf x
    else if BinTree.is_empty left || BinTree.is_empty right then
      failwith "from_bin"
    else
      SBT (from_bin left, x, from_bin right)