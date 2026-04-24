let append a1 a2 =
    let len1 = Array.length a1 in
    let len2 = Array.length a2 in
    let result = Array.init (len1 + len2) (fun i ->
      if i < len1 then a1.(i) else a2.(i - len1)
    ) in
    result
  
  let sub arr start len =
    if start < 0 || len < 0 || start + len > Array.length arr 
    then invalid_arg "sub"
    else Array.init len (fun i -> arr.(start + i))
  
  let copy arr =
    let len = Array.length arr in
    Array.init len (fun i -> arr.(i))
  
  let fill arr start len value =
    if start < 0 || len < 0 || start + len > Array.length arr 
    then invalid_arg "fill"
    else
      let i = ref start in
      while !i < start + len do
        arr.(!i) <- value;
        i := !i + 1
      done
  
  let blit src src_pos dst dst_pos len =
    if len < 0 || src_pos < 0 || dst_pos < 0 
       || src_pos + len > Array.length src 
       || dst_pos + len > Array.length dst
    then invalid_arg "blit"
    else
      if src != dst || dst_pos <= src_pos then
        let i = ref 0 in
        while !i < len do
          dst.(dst_pos + !i) <- src.(src_pos + !i);
          i := !i + 1
        done
      else
        let i = ref (len - 1) in
        while !i >= 0 do
          dst.(dst_pos + !i) <- src.(src_pos + !i);
          i := !i - 1
        done
  
  let to_list arr =
    let result = ref [] in
    let i = ref (Array.length arr - 1) in
    while !i >= 0 do
      result := arr.(!i) :: !result;
      i := !i - 1
    done;
    !result
  
  let iter f arr =
    let i = ref 0 in
    let len = Array.length arr in
    while !i < len do
      f arr.(!i);
      i := !i + 1
    done
  
  let fold_left f init arr =
    let result = ref init in
    let i = ref 0 in
    let len = Array.length arr in
    while !i < len do
      result := f !result arr.(!i);
      i := !i + 1
    done;
    !result
  
  let for_all p arr =
    let result = ref true in
    let i = ref 0 in
    let len = Array.length arr in
    while !result && !i < len do
      result := p arr.(!i);
      i := !i + 1
    done;
    !result
  
  let exists p arr =
    let found = ref false in
    let i = ref 0 in
    let len = Array.length arr in
    while not !found && !i < len do
      found := p arr.(!i);
      i := !i + 1
    done;
    !found
  
  let find_opt p arr =
    let result = ref None in
    let i = ref 0 in
    let len = Array.length arr in
    while !result = None && !i < len do
      if p arr.(!i) then
        result := Some arr.(!i);
      i := !i + 1
    done;
    !result