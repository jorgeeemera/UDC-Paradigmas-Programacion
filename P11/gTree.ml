type 'a gtree = GT of 'a * 'a gtree list

type 'a t = 'a gtree

let leaftree x = GT (x, [])

let root (GT (x, _)) = x

let branches (GT (_, bs)) = bs

let rec size (GT (_, bs)) = 
  1 + List.fold_left (fun acc t -> acc + size t) 0 bs

let rec height (GT (_, bs)) =
  match bs with
  | [] -> 1
  | _ -> 1 + List.fold_left (fun acc t -> max acc (height t)) 0 bs

let rec preorder (GT (x, bs)) =
  x :: List.fold_left (fun acc t -> acc @ preorder t) [] bs

let rec postorder (GT (x, bs)) =
  List.fold_left (fun acc t -> acc @ postorder t) [] bs @ [x]

let breadth t =
  let rec aux queue result =
    match queue with
    | [] -> List.rev result
    | GT (x, bs) :: rest -> 
        aux (rest @ bs) (x :: result)
  in 
  aux [t] []

let rec leaves (GT (x, bs)) =
  match bs with
  | [] -> [x]
  | _ -> List.fold_left (fun acc t -> acc @ leaves t) [] bs

let rec find_in_depth p (GT (x, bs)) =
  if p x then x
  else 
    let rec find_in_list = function
      | [] -> raise Not_found
      | t :: rest ->
          try find_in_depth p t
          with Not_found -> find_in_list rest
    in
    find_in_list bs

let find_in_depth_opt p t =
  try Some (find_in_depth p t)
  with Not_found -> None

let breadth_find p t =
  let rec aux queue =
    match queue with
    | [] -> raise Not_found
    | GT (x, bs) :: rest ->
        if p x then x
        else aux (rest @ bs)
  in 
  aux [t]

let breadth_find_opt p t =
  try Some (breadth_find p t)
  with Not_found -> None

let rec exists p (GT (x, bs)) =
  p x || List.exists (exists p) bs

let rec for_all p (GT (x, bs)) =
  p x && List.for_all (for_all p) bs

let rec map f (GT (x, bs)) =
  GT (f x, List.map (map f) bs)

let rec mirror (GT (x, bs)) =
  GT (x, List.rev (List.map mirror bs))

let rec replace_when p t r =
  let GT (x, bs) = t in
  if p x then r
  else GT (x, List.map (fun b -> replace_when p b r) bs)

let rec cut_below p (GT (x, bs)) =
  if p x then GT (x, [])
  else GT (x, List.map (cut_below p) bs)

let rec from_bin bt =
  if BinTree.is_empty bt then
    failwith "from_bin"
  else
    let x = BinTree.root bt in
    let left = BinTree.left_b bt in
    let right = BinTree.right_b bt in
    if BinTree.is_empty left && BinTree.is_empty right then
      GT (x, [])
    else if BinTree.is_empty left then
      GT (x, [from_bin right])
    else if BinTree.is_empty right then
      GT (x, [from_bin left])
    else
      GT (x, [from_bin left; from_bin right])

let rec from_stbin t =
  let x = StBinTree.root t in
  if StBinTree.is_leaf t then
    GT (x, [])
  else
    GT (x, [from_stbin (StBinTree.left_b t); 
            from_stbin (StBinTree.right_b t)])