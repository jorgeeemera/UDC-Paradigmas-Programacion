let factoriza n =
  let abs_n = abs n in
  let rec aux n divisor =
    if n = 1 then ""
    else if divisor * divisor > n then
      string_of_int n  (* Si divisor^2 es mayor que n, n es primo *)
    else if n mod divisor = 0 then
      let factor_string = string_of_int divisor in
      let factor_siguiente = aux (n / divisor) divisor in
      if factor_siguiente = "" then factor_string
      else factor_string ^ " * " ^ factor_siguiente
    else aux n (if divisor = 2 then 3 else divisor + 2) (* Solo prueba impares después de 2 *)
  in
  let factorizacion = aux abs_n 2 in
  if n = min_int then 
    "(-1) * " ^ String.concat " * " (Array.to_list (Array.make 62 "2"))
  else if n < 0 then 
    "-1 * " ^ factorizacion  (* Añade -1 para números negativos *)
  else 
    factorizacion;;