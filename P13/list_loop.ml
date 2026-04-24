let length l =
  let n = ref 0 in
  let current = ref l in
  while !current <> [] do
    n := !n + 1;
    current := List.tl !current
  done;
  !n
  
let last l =
  if l = [] then failwith "last"
  else
    let current = ref l in
    while List.tl !current <> [] do
      current := List.tl !current
    done;
    List.hd !current
  
let nth l n =
  if n < 0 then invalid_arg "nth"
  else
    let count = ref 0 in
    let current = ref l in
    while !count < n do
      match !current with
      | [] -> invalid_arg "nth"
      | _::t -> 
          current := t;
          count := !count + 1
    done;
    match !current with
    | [] -> invalid_arg "nth"
    | h::_ -> h

let rev l =
  let result = ref [] in
  let current = ref l in
  while !current <> [] do
    result := List.hd !current :: !result;
    current := List.tl !current
  done;
  !result

let append l1 l2 =
  let result = ref l2 in
  let temp = ref (rev l1) in
  while !temp <> [] do
    result := List.hd !temp :: !result;
    temp := List.tl !temp
  done;
  !result

let concat l =
  let result = ref [] in
  let current = ref l in
  while !current <> [] do
    let sublist = ref (List.hd !current) in
    while !sublist <> [] do
      result := List.hd !sublist :: !result;
      sublist := List.tl !sublist
    done;
    current := List.tl !current
  done;
  rev !result

let for_all p l =
  let result = ref true in
  let current = ref l in
  while !result && !current <> [] do
    result := p (List.hd !current);
    current := List.tl !current
  done;
  !result

let exists p l =
  let found = ref false in
  let current = ref l in
  while not !found && !current <> [] do
    found := p (List.hd !current);
    current := List.tl !current
  done;
  !found

let find_opt p l =
  let result = ref None in
  let current = ref l in
  while !result = None && !current <> [] do
    if p (List.hd !current) then
      result := Some (List.hd !current)
    else
      current := List.tl !current
  done;
  !result

let iter f l =
  let current = ref l in
  while !current <> [] do
    f (List.hd !current);
    current := List.tl !current
  done

let fold_left f acc l =
  let result = ref acc in
  let current = ref l in
  while !current <> [] do
    result := f !result (List.hd !current);
    current := List.tl !current
  done;
  !result