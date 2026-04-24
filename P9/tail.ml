(* 
La función es ineficiente porque List.append tiene un costo O(n), 
y se invoca repetidamente dentro de la recursión para cada sublista, 
lo que resulta en una complejidad total O(n²) para concatenar las listas.

Para mejorarlo, podemos:
1. Aplanar la lista en orden inverso primero
2. Reconstruir la lista en el orden correcto
De esta manra, conseguimos una complejidad O(n) ya que cada elemento se procesa solo una vez. *)
let concat l =
  let rec flatten_rev acc = function
    | [] -> acc
    | h :: t -> flatten_rev (List.fold_left (fun a x -> x :: a) acc h) t
  in
  List.rev (flatten_rev [] l)

let front = function
  | [] -> raise (Failure "front")
  | [_] -> []
  | l -> 
      let rec aux acc = function
        | [] | [_] -> List.rev acc
        | h :: t -> aux (h :: acc) t
      in
      aux [] l

let compress l =
  let rec aux acc prev = function
    | [] -> List.rev acc
    | h :: t ->
        if prev = h then aux acc h t
        else aux (h :: acc) h t
  in
  match l with
  | [] -> []
  | h :: t -> aux [h] h t

let ofo l =
  let rec aux acc seen = function
    | [] -> List.rev acc
    | h :: t ->
        if List.mem h seen then aux acc seen t
        else aux (h :: acc) (h :: seen) t
  in
  aux [] [] l

let fold_right' f l b =
  List.fold_left (fun acc x -> f x acc) b (List.rev l)

  let sublists l =
  let rec aux acc = function
    | [] -> acc
    | h :: t ->
        let new_sublists = List.map (fun x -> h :: x) acc in
        aux (List.rev_append new_sublists acc) t
  in
  aux [[]] (List.rev l)