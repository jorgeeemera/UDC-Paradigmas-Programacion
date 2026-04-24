let pi = 2. *. asin 1.;;

let e = exp 1.;;

let max_int_f = float_of_int max_int;;

let per = function r  -> 2. *. pi *. r;;

let area = function r -> pi *. r ** 2.;;

let next_char = function c -> char_of_int (int_of_char c + 1);;

let absf = function x -> if x > 0. then x else -.x ;;

let odd = function x -> not (x mod 2 = 0);;

let next5mult = function x -> x + 5 - x mod 5;;

let is_letter = function c -> (c >= 'a' && c <= 'z');;

let string_of_bool = function s -> if s then "verdadero" else "falso";;
