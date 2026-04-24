(* Función mcd: Máximo Común Divisor *)
let rec mcd x y =
    if y = 0 then x
    else mcd y (x mod y)
  
  (* Función mcm' redefinida con excepciones *)
  let mcm' x y =
    if x <= 0 || y <= 0 then
      raise (Invalid_argument "mcm': argumento inválido o negativo")
    else
      let mcd_val = mcd x y in
      let result = abs (x / mcd_val) * y in
      if result < 0 || result > max_int then
        raise (Invalid_argument "mcm': argumento inválido o mcm excede max_int")
      else
        result