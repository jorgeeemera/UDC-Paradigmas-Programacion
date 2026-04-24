
let factoriza n =
  let abs_n = abs n in  (* Se toma el valor absoluto de n para facilitar la factorización *)

  let rec aux n divisor =  (* Función recursiva auxiliar para realizar la factorización *)
  if n = 1 then ""  (* Caso base: si n es 1, no hay más factores, se retorna una cadena vacía *)
  else if divisor * divisor > n then
    string_of_int n  (* Si el cuadrado del divisor es mayor que n, n es primo y se retorna como string *)
    else if n mod divisor = 0 then  (* Si n es divisible por el divisor *)
      let factor_string = string_of_int divisor in  (* Se convierte el divisor a string *)
      let factor_siguiente = aux (n / divisor) divisor in  (* Llama recursivamente a aux con el cociente y el mismo divisor *)
      if factor_siguiente = "" then factor_string  (* Si no hay más factores, retorna el divisor *)
      else factor_string ^ " * " ^ factor_siguiente  (* De lo contrario, concatena el divisor con los factores siguientes *)
    else aux n (if divisor = 2 then 3 else divisor + 2)  (* Si no es divisible, intenta con el siguiente divisor (solo impares después de 2) *)

  in
  let factorizacion = aux abs_n 2 in  (* Llama a la función auxiliar con el valor absoluto de n y el primer divisor (2) *)
  if n < 0 then "-1 * " ^ factorizacion  (* Si n es negativo, añade -1 a la factorización *)
  else factorizacion  (* Retorna la factorización como string *)
;;
